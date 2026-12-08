(ns mb.hawk.core
  (:require
   [clojure.java.classpath :as classpath]
   [clojure.java.io :as io]
   [clojure.pprint :as pprint]
   [clojure.set :as set]
   [clojure.string :as str]
   [clojure.test :as t]
   [clojure.tools.namespace.file :as ns.file]
   [clojure.tools.namespace.find :as ns.find]
   [environ.core :as env]
   [mb.eftest.report.pretty]
   [mb.eftest.report.progress]
   [mb.eftest.runner]
   [mb.hawk.assert-exprs]
   [mb.hawk.hooks :as hawk.hooks]
   [mb.hawk.init :as hawk.init]
   [mb.hawk.junit :as hawk.junit]
   [mb.hawk.parallel :as hawk.parallel]
   [mb.hawk.partition :as hawk.partition]
   [mb.hawk.speak :as hawk.speak]
   [mb.hawk.util :as u]))

(set! *warn-on-reflection* true)

(comment mb.hawk.assert-exprs/keep-me)

;;;; Finding tests

(defmulti find-tests
  "Find test vars in `arg`, which can be a string directory or file name, symbol naming a specific namespace or test, or a
  collection of one or more of the above."
  {:arglists '([arg options])}
  (fn [arg _options]
    (type arg)))

;; collection of one of the things below
(defmethod find-tests clojure.lang.Sequential
  [coll options]
  (mapcat #(find-tests % options) coll))

;; directory name
(defmethod find-tests String
  [dir-name options]
  (find-tests (io/file dir-name) options))

(defn- exclude-directory? [dir exclude-directories]
  (when (some (fn [directory]
                (str/starts-with? (str dir) directory))
              exclude-directories)
    (println "Excluding directory" (pr-str (str dir)))
    true))

(defn- include-namespace? [ns-symbol namespace-pattern]
  (if namespace-pattern
    (re-matches (re-pattern namespace-pattern) (name ns-symbol))
    true))

(defn- tag-text
  "The text of `tag` in a source file, e.g. `my-project/e2e-test` for `:my-project/e2e-test`."
  [tag]
  (subs (str tag) 1))

(defn- may-have-only-tags?
  "False when `:only-tags-text-filter` is set and the text of `file` does not contain each tag in `:only-tags`. Then no
  test in `file` can have all of `:only-tags`, and we do not need to load its namespace."
  [file {:keys [only-tags only-tags-text-filter]}]
  (or (not only-tags-text-filter)
      (empty? only-tags)
      (let [text (slurp file)]
        (every? #(str/includes? text (tag-text %)) only-tags))))

(defn- file-namespace
  "The namespace that `file` declares, or nil. Almost exact code from `ns.find/find-namespaces-in-dir`."
  [file]
  (let [[_ nom :as decl] (try (ns.file/read-file-ns-decl file)
                              (catch Exception _ nil))]
    (when (and decl nom (symbol? nom))
      nom)))

;; directory or file
(defmethod find-tests java.io.File
  [^java.io.File file {:keys [namespace-pattern exclude-directories], :as options}]
  (cond
    ;; handle regular files
    (.isFile file)
    (when-let [nom (file-namespace file)]
      (when (may-have-only-tags? file options)
        (find-tests nom options)))

    ;; handle directories
    (.isDirectory file)
    (when (and (not (str/includes? (str file) ".gitlibs/libs"))
               (not (exclude-directory? file exclude-directories)))
      (println "Looking for test namespaces in directory" (str file))
      (->> (ns.find/find-sources-in-dir file)
           (keep (fn [source-file]
                   (when-let [nom (file-namespace source-file)]
                     (when (and (include-namespace? nom namespace-pattern)
                                (may-have-only-tags? source-file options))
                       nom))))
           (mapcat #(find-tests % options))))))

(defn- load-test-namespace [ns-symb]
  (binding [hawk.init/*test-namespace-being-loaded* ns-symb]
    (require ns-symb)))

(defn- find-tests-for-var-symbol
  [symb]
  (load-test-namespace (symbol (namespace symb)))
  [(or (resolve symb)
       (throw (ex-info (format "Unable to resolve test named %s" symb) {:test-symbol symb})))])

(defn- skip-by-tags?
  "Whether we should skip a namespace or test var because it has tags in `:exclude-tags` or is missing tags in
  `:only-tags`. Prints debug message as a side-effect."
  [ns-or-var options]
  (let [tags-set      (fn [ns-or-var]
                        (not-empty (set (keys (meta ns-or-var)))))
        excluded-tag? (when-let [exclude-tags (not-empty (set (:exclude-tags options)))]
                        (when (not-empty (set/intersection exclude-tags (tags-set ns-or-var)))
                          :exclude))
        missing-tag?  (when (var? ns-or-var)
                        (let [varr ns-or-var]
                          (when-let [only-tags (not-empty (set (:only-tags options)))]
                            (when (not-empty (set/difference only-tags
                                                             (tags-set (:ns (meta varr)))
                                                             (tags-set varr)))
                              :only))))]
    (or excluded-tag? missing-tag?)))

(defn- ignored-var?
  [v options]
  (letfn [(var-name [v] (format "%s/%s" (-> v meta :ns ns-name) (-> v meta :name)))]
    (contains? (-> options :ignored :vars) (var-name v))))

(defn- find-tests-for-namespace-symbol
  [ns-symb options]
  (load-test-namespace ns-symb)
  (when-not (skip-by-tags? (find-ns ns-symb) options)
    (remove (some-fn #(skip-by-tags? % options)
                     #(ignored-var? % options))
            (mb.eftest.runner/find-tests-in-namespace ns-symb))))

;; a test namespace or individual test
(defmethod find-tests clojure.lang.Symbol
  [symb options]
  (if (namespace symb)
    ;; a actual test var e.g. `metabase.whatever-test/my-test`
    (find-tests-for-var-symbol symb)
    ;; a namespace e.g. `metabase.whatever-test`
    (find-tests-for-namespace-symbol symb options)))

;; default -- look in all dirs on the classpath
(defmethod find-tests nil
  [_nil options]
  (find-tests (classpath/system-classpath) options))

(defn find-tests-with-options
  "Find tests using the options map as passed to `clojure -X`."
  [{:keys [only], :as options}]
  (println "Running tests with options" (pr-str options))
  (when only
    (println "Running tests in" (pr-str only)))
  (let [start-time-ms (System/currentTimeMillis)
        ;; `find-tests` is lazy: realize it here, so that the time below includes the load of the namespaces
        tests         (-> (vec (find-tests only options))
                          (hawk.partition/partition-tests options))]
    (printf "Finding tests took %s.\n" (u/format-milliseconds (- (System/currentTimeMillis) start-time-ms)))
    (println "Running" (count tests) "tests")
    tests))

;;;; Running tests & reporting the output

(defonce ^:private orig-test-var t/test-var)

(def ^:private ^:dynamic *parallel-test-counter*
  nil)

(defn run-test
  "Run a single test `test-var`. Wraps/replaces [[clojure.test/test-var]]."
  [test-var]
  (binding [hawk.parallel/*parallel?* (hawk.parallel/parallel? test-var)]
    (some-> *parallel-test-counter* (swap! update
                                           (if hawk.parallel/*parallel?*
                                             :parallel
                                             :single-threaded)
                                           (fnil inc 0)))
    (orig-test-var test-var)))

(alter-var-root #'t/test-var (constantly run-test))

(def ^:private ^:dynamic *in-run?*
  "True inside [[run-tests]], so a run that a test starts knows it is nested."
  false)

(defn- reporter
  "Create a new test reporter/event handler, a function with the signature `(handle-event event)` that gets called once
  for every [[clojure.test]] event, including stuff like `:begin-test-run`, `:end-test-var`, and `:fail`.
  A `nested?` run writes no JUnit output."
  [options nested?]
  (let [stdout-reporter (case (:mode options)
                          (:cli/ci :repl) mb.eftest.report.pretty/report
                          :cli/local      mb.eftest.report.progress/report)]
    (fn handle-event [event]
      ;; A nested run's results belong to the test that started it, not to the outer run's JUnit files.
      (when-not nested?
        (hawk.junit/handle-event! event))
      (hawk.speak/handle-event! event)
      (stdout-reporter event))))

(def ^:private env-mode
  (cond
    (env/env :hawk-mode)
    (keyword (env/env :hawk-mode))

    (env/env :ci)
    :cli/ci))

(defn run-tests
  "Run `test-vars` with `options`, which are passed directly to [[mb.eftest.runner/run-tests]].

  To run tests from the REPL, use this function.

    ;; run tests in a single namespace
    (run (find-tests 'metabase.bad-test nil))

    ;; run tests in a directory
    (run (find-tests \"test/hawk/query_processor_test\" nil))"
  ([test-vars]
   (run-tests test-vars nil))

  ([test-vars options]
   (let [options (merge {:mode :repl}
                        options)]
     (when-not (every? var? test-vars)
       (throw (ex-info "Invalid test vars" {:test-vars test-vars, :options options})))
     (let [nested? *in-run?*]
       (binding [*in-run?*               true
                 *parallel-test-counter* (atom {})]
         (merge
          (mb.eftest.runner/run-tests
           test-vars
           (merge
            {:capture-output? false
             :multithread?    :vars
             :report          (reporter options nested?)}
            options))
          @*parallel-test-counter*))))))

(defn- run-tests-n-times
  "[[run-tests]] but repeat `n` times.
  Returns the combined summary of all the individual test runs."
  [test-vars options n]
  (printf "Running tests %d times\n" n)
  (reduce (fn [acc test-result] (merge-with
                                 #(if (number? %2)
                                    (+ %1 %2)
                                    %2)
                                 acc
                                 test-result))
          {}
          (for [i (range 1 (inc n))]
            (do
             (println "----------------------------")
             (printf "Starting test iteration #%d\n" i)
             (run-tests test-vars options)))))

(defn- normalize-options
  "Ensure that ignored vars are a set for quick membership checks."
  [options]
  (cond-> options
    (-> options :ignored :vars seq) (update-in [:ignored :vars] set)))

(defn- find-and-run-tests-with-options
  "Entrypoint for the test runner. `options` are passed directly to `eftest`; see https://github.com/weavejester/eftest
  for full list of options."
  [options]
  ;; Before discovery, so a run that fails or is killed before its first test leaves no summary from an earlier run.
  ;; A run started by a test leaves the outer run's output alone.
  (when-not *in-run?*
    (hawk.junit/clear-output!))
  (let [start-time-ms   (System/currentTimeMillis)
        options         (normalize-options options)
        test-vars       (find-tests-with-options options)
        ;; Hooks run as part of this run, so a run a hook starts is nested too.
        _               (binding [*in-run?* true]
                          (hawk.hooks/before-run options))
        [summary fail?] (try
                          (let [summary (if-let [n (get options :times)]
                                          (run-tests-n-times test-vars options n)
                                          (run-tests test-vars options))
                                fail?   (pos? (+ (:error summary) (:fail summary)))]
                            (pprint/pprint summary)
                            (printf "Ran %d tests in parallel, %d single-threaded.\n"
                                    (:parallel summary 0) (:single-threaded summary 0))
                            (printf "Finding and running tests took %s.\n"
                                    (u/format-milliseconds (- (System/currentTimeMillis) start-time-ms)))
                            (println (if fail? "Tests failed." "All tests passed."))
                            [summary fail?])
                          (finally
                            (binding [*in-run?* true]
                              (hawk.hooks/after-run options))))]
    ;; Only here, once every `:times` pass and the after-run hooks are done: a run that throws before this, or is
    ;; killed, leaves no summary.
    ;; A caller's own `:report` replaces Hawk's, JUnit handler included, so there are no files to vouch for.
    (when-not (or *in-run?* (:report options))
      (hawk.junit/write-summary! summary))
    (case (:mode options)
      (:cli/local :cli/ci) (System/exit (if fail? 1 0))
      :repl                summary)))

(defn find-and-run-tests-repl
  "REPL entrypoint. Find and run tests with options."
  [options]
  (let [options (merge
                 {:mode :repl}
                 (when env-mode
                   {:mode env-mode})
                 options)]
    (find-and-run-tests-with-options options)))

(defn find-and-run-tests-cli
  "`clojure -X` entrypoint. Find and run tests with `options`."
  [options]
  (let [options (merge
                 {:mode :cli/local}
                 (when env-mode
                   {:mode env-mode})
                 options)]
    (find-and-run-tests-with-options options)))
