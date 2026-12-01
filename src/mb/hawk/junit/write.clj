(ns mb.hawk.junit.write
  "Logic related to writing test results for a namespace to a JUnit XML file. See
  https://stackoverflow.com/a/9410271/1198455 for the JUnit output spec."
  (:require
   [clojure.java.io :as io]
   [clojure.pprint :as pprint]
   [clojure.stacktrace :as stacktrace]
   [clojure.string :as str]
   [pjstadig.print :as p])
  (:import
   (java.nio.file AtomicMoveNotSupportedException CopyOption Files StandardCopyOption)
   (java.util.concurrent Executors ThreadFactory ThreadPoolExecutor TimeUnit)
   (javax.xml.stream XMLOutputFactory XMLStreamWriter)
   (org.apache.commons.io FileUtils)))

(set! *warn-on-reflection* true)

;; Dynamic so tests can bind it on their own thread, leaving the enclosing run's background writers alone.
(def ^:dynamic ^String ^:private *output-dir* "target/junit")

;; Set when any file fails to write, so [[wait-for-writes-to-finish]] can refuse to vouch for the run's output.
(defonce ^:private write-failed? (atom false))

(defn- warn! [& args]
  (binding [*out* *err*]
    (apply println "Hawk:" args)))

(declare drain-writers! summary-filename)

(defn delete-summary!
  "Delete the summary file, if there is one."
  []
  (Files/deleteIfExists (.toPath (io/file *output-dir* summary-filename))))

(defn clean-output-dir!
  "Clear any files in the output dir, and forget earlier write failures; create the dir if needed."
  []
  ;; Writers left by a run that never reached `:summary` must not move their files into the cleaned dir.
  (drain-writers!)
  (reset! write-failed? false)
  (let [file (io/file *output-dir*)]
    ;; The summary goes first, so a kill partway through the rest can't leave it vouching for what remains.
    (delete-summary!)
    (when (and (.exists file)
               (.isDirectory file))
      (FileUtils/deleteDirectory file))
    (.mkdirs file)))

(defn- move-into-place! [^java.io.File tmp ^java.io.File target]
  (try
    (Files/move (.toPath tmp)
                (.toPath target)
                (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING StandardCopyOption/ATOMIC_MOVE]))
    (catch AtomicMoveNotSupportedException _
      (Files/move (.toPath tmp) (.toPath target) (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING])))))

;; A run can be killed at any moment, and CI reads whatever files it left. Writing each file under a temporary name
;; and renaming it into place means a reader sees either the whole file or none of it. A failed write is logged rather
;; than thrown: JUnit output must never stop the test run, and the missing file keeps the run from being marked
;; finished.
(defn- write-file!
  "Call `f` with a UTF-8 writer, then move what it wrote to `filename` in the output dir, replacing any earlier file.
  Returns true when the file was written."
  [filename f]
  (let [dir    (io/file *output-dir*)
        target (io/file dir filename)
        tmp    (volatile! nil)]
    (try
      (.mkdirs dir)
      ;; A name of its own, since two writes of one file can overlap (a test that runs its own namespace's tests).
      (vreset! tmp (java.io.File/createTempFile (str filename ".") ".tmp" dir))
      (with-open [w (io/writer @tmp :encoding "UTF-8")]
        (f w))
      (move-into-place! @tmp target)
      true
      (catch Throwable e
        (reset! write-failed? true)
        (some-> ^java.io.File @tmp .delete)
        (warn! "could not write JUnit file" (str target) (str "(" (ex-message e) ")"))
        false))))

(defn- write-xml-file!
  "Call `f` with an `XMLStreamWriter` inside a started document, writing the result to `filename` in the output dir."
  [filename f]
  (write-file! filename (fn [writer]
                          (let [w (.createXMLStreamWriter (XMLOutputFactory/newInstance) ^java.io.Writer writer)]
                            (.writeStartDocument w)
                            (f w)
                            (.writeEndDocument w)
                            (.flush w)))))

;; TODO -- not sure it makes sense to do this INSIDE OF CDATA ELEMENTS!!!
(defn- escape-unprintable-characters
  [s]
  (str/join (for [^char c s]
              (if (and (Character/isISOControl c)
                       (not (Character/isWhitespace c)))
                (format "&#%d;" (int c))
                c))))

(defn- decolorize [s]
  (some-> s (str/replace #"\[[;\d]*m" "")))

(defn- decolorize-and-escape
  "Remove ANSI color escape sequences, then encode things as character entities as needed"
  ^String [s]
  (-> s decolorize escape-unprintable-characters))

(defn- print-result-description [{:keys [file line message testing-contexts], :as _result}]
  (println (format "%s:%d" file line))
  (doseq [s (reverse testing-contexts)]
    (println (str/trim (decolorize-and-escape (str s)))))
  (when message
    (println (decolorize-and-escape message))))

(defn- print-expected [expected actual]
  (p/rprint "expected: ")
  (pprint/pprint expected)
  (p/rprint "  actual: ")
  (pprint/pprint actual)
  (p/clear))

(defn- write-result-output!
  [^XMLStreamWriter w {:keys [expected actual diffs], :as result}]
  (.writeCharacters w "\n")
  (let [s (with-out-str
            (println)
            (print-result-description result)
            ;; this code is adapted from `pjstadig.util`
            (p/with-pretty-writer
              (fn []
                (if (seq diffs)
                  (doseq [[actual [a b]] diffs]
                    (print-expected expected actual)
                    (p/rprint "    diff:")
                    (if a
                      (do (p/rprint " - ")
                          (pprint/pprint a)
                          (p/rprint "          + "))
                      (p/rprint " + "))
                    (when b
                      (pprint/pprint b))
                    (p/clear))
                  (print-expected expected actual)))))]
    (.writeCData w (decolorize-and-escape s))))

(defn- write-attributes! [^XMLStreamWriter w m]
  (doseq [[k v] m]
    (.writeAttribute w (name k) (str v))))

(defn- write-element! [^XMLStreamWriter w ^String element-name attributes write-children!]
  (.writeCharacters w "\n")
  (.writeStartElement w element-name)
  (when (seq attributes)
    (write-attributes! w attributes))
  (write-children!)
  (.writeCharacters w "\n")
  (.writeEndElement w))

(defn- root-cause-message
  "Message of the root cause of `e` (the deepest exception in its cause chain). `clojure.test` reports an uncaught
  exception with the generic message \"Uncaught exception, not in assertion.\", so for `:error` results the
  exception's own message is far more useful as the `message` attribute."
  [^Throwable e]
  (ex-message (last (take-while some? (iterate ex-cause e)))))

(defn- error-element-attributes
  "Attributes for an `<error>` element built from an `:error` result: the exception's class as `type` and its
  root-cause message as `message`. Prefers the exception's own (root cause) message over `clojure.test`'s generic
  \"Uncaught exception...\" message, falling back to the latter when `actual` is not a Throwable or the exception has
  no message."
  [{:keys [actual message]}]
  (let [message (or (when (instance? Throwable actual)
                      (root-cause-message actual))
                    message)]
    (cond-> nil
      (instance? Throwable actual) (assoc :type (.getCanonicalName (class actual)))
      message                      (assoc :message (decolorize-and-escape message)))))

(defmulti ^:private write-assertion-result!*
  {:arglists '([^XMLStreamWriter w result])}
  (fn [_ result] (:type result)))

(defmethod write-assertion-result!* :pass
  [_ _]
  nil)

(defmethod write-assertion-result!* :fail
  [w {:keys [message], :as result}]
  (write-element!
   w "failure"
   (when message
     {:message (decolorize-and-escape message)})
   (fn []
     (write-result-output! w result))))

(defmethod write-assertion-result!* :error
  [w result]
  (write-element!
   w "error"
   (error-element-attributes result)
   (fn []
     (write-result-output! w result))))

(defn- write-assertion-result! [w result]
  (try
    (write-assertion-result!* w result)
    (catch Throwable e
      (throw (ex-info (str "Error writing XML for test assertion result: " (ex-message e))
                      {:result result}
                      e)))))

(defn- write-var-result! [^XMLStreamWriter w result]
  (try
    (.writeCharacters w "\n")
    (write-element!
     w "testcase"
     {:classname  (name (ns-name (:ns result)))
      :name       (name (symbol (:var result)))
      :time       (/ (:duration-ms result) 1000.0)
      :assertions (:assertion-count result)}
     (fn []
       (doseq [result (:results result)]
         (write-assertion-result! w result))))
    (catch Throwable e
      (throw (ex-info (str "Error writing XML for test var result: " (ex-message e))
                      {:result result}
                      e)))))

;; write one output file for each test namespace.

(defn- write-ns-result!*
  ([{test-namespace :ns, :as result}]
   (write-xml-file! (str (munge (ns-name (the-ns test-namespace))) ".xml")
                    #(write-ns-result!* % result)))

  ([w {test-namespace :ns, :as result}]
   (try
     (write-element!
      w "testsuite"
      {:name      (name (ns-name test-namespace))
       :time      (/ (:duration-ms result) 1000.0)
       :timestamp (str (:timestamp result))
       :tests     (:test-count result)
       :errors    (:error-count result)
       :failures  (:failure-count result)}
      (fn []
        (doseq [result (:results result)]
          (write-var-result! w result))))
     (catch Throwable e
       (throw (ex-info (str "Error writing XML for test namespace result: " (ex-message e))
                       {:result result}
                       e))))))

;;;; Var-less errors
;;;;
;;;; Some `:error`s belong to no test var (and sometimes no namespace) -- a `:once`/`:each` fixture-init throw, or a
;;;; namespace load/compile error. `clojure.test`/eftest still counts them toward the run's error total, and
;;;; `mb.hawk.core` derives the process exit code from that total, so an error like this *fails the run*. But the
;;;; namespace->var keyed writer above has nowhere to put an error with no var, so historically these were dropped
;;;; from JUnit entirely: the exit code and the JUnit output disagreed, and any consumer reconstructing the failed
;;;; set from JUnit (e.g. to compute a narrow rerun selector) would silently miss the error.
;;;;
;;;; `mb.hawk.junit` writes a namespace's errors to their own file when the namespace ends, just before its results, so
;;;; a run killed before `:summary` keeps them for every namespace that finished. Errors with no namespace are rare and
;;;; go to one file that is rewritten as each arrives. Each becomes a `<testcase>` with a non-empty `name` but
;;;; deliberately NO `classname` -- see `var-less-error-name`.

(defn- var-less-error-name
  "A non-empty, human-readable `name` for a var-less error's `<testcase>`. Includes the namespace and fixture scope
  when known (purely for readability). It deliberately does NOT encode a resolvable namespace+var: there is no var,
  so a consumer that reconstructs a rerun selector from JUnit must treat this error as unattributable (and rerun
  everything) rather than target a nonexistent var."
  [{:keys [testing-path message]}]
  (let [[test-ns scope] testing-path
        scope-str       (case scope
                          :clojure.test/once-fixtures ":once fixture"
                          :clojure.test/each-fixtures  ":each fixture"
                          nil)
        where           (when test-ns
                          (str test-ns (when scope-str (str " " scope-str))))]
    (str (or (not-empty message) "Uncaught error with no associated test var")
         (when where (format " (%s)" where)))))

(defn- write-var-less-error!* [^XMLStreamWriter w {:keys [actual] :as result}]
  (write-element!
   w "testcase"
   ;; NOTE: intentionally no `classname` -- see `var-less-error-name`.
   {:name (decolorize-and-escape (var-less-error-name result))}
   (fn []
     (write-element!
      w "error"
      (error-element-attributes result)
      (fn []
        (when (instance? Throwable actual)
          (.writeCharacters w "\n")
          (.writeCData w (decolorize-and-escape
                          (with-out-str (stacktrace/print-cause-trace actual))))))))))

(defn var-less-errors-filename
  "The file for the var-less errors of `test-ns`, a namespace symbol, or of no namespace when it is nil."
  [test-ns]
  ;; An error with a namespace but no var comes from one of its fixtures. The prefix keeps these names apart from the
  ;; namespace results files, which are named after namespaces alone.
  (if test-ns
    (str "mb_hawk_fixture_errors." (munge test-ns) ".xml")
    "mb_hawk_errors_outside_tests.xml"))

;; Emitting these keeps JUnit output consistent with the run's error total (and exit code), so downstream consumers
;; don't silently lose them.
(defn write-var-less-errors!
  "Write the var-less `errors` of `test-ns` (a namespace symbol, or nil for none) to [[var-less-errors-filename]],
  replacing an earlier batch.
  Does nothing when `errors` is empty."
  [test-ns errors]
  (when (seq errors)
    (write-xml-file!
     (var-less-errors-filename test-ns)
     (fn [w]
       (write-element!
        w "testsuite"
        {:name     "mb.hawk.var-less-errors"
         :tests    (count errors)
         :errors   (count errors)
         :failures 0}
        (fn []
          (doseq [error errors]
            (write-var-less-error!* w error))))))))

(def summary-filename
  "The file in the output dir that marks a finished run.
  Hawk writes it last, after every other JUnit file of the run, so a run with no such file did not finish."
  "mb_hawk_summary.json")

(defn write-summary!
  "Write the run's `summary` counts to [[summary-filename]] as JSON: `test`, `pass`, `fail` and `error`."
  [{test-count :test, :keys [pass fail error]}]
  (write-file! summary-filename
               ;; `str`, not `format`: `%d` follows the JVM's locale, and some locales don't use ASCII digits.
               #(.write ^java.io.Writer %
                        (str "{\"test\": " (or test-count 0) ", \"pass\": " (or pass 0)
                             ", \"fail\": " (or fail 0) ", \"error\": " (or error 0) "}\n"))))

(defonce ^:private thread-pool (atom nil))

(defn- drain-writers!
  "Shut down the run's writer pool, if there is one, and wait up to 10 seconds for it to finish.
  Writers still running then are interrupted, and count as failed writes."
  []
  (when-let [^ThreadPoolExecutor pool @thread-pool]
    (.shutdown pool)
    (when-not (.awaitTermination pool 10 TimeUnit/SECONDS)
      ;; Interrupt them and wait for them to stop, so they can't move a file into a later `:times` pass.
      (.shutdownNow pool)
      (.awaitTermination pool 1 TimeUnit/MINUTES)
      (reset! write-failed? true)
      (warn! "JUnit writers were still running after 10 seconds; the run is not marked finished."))
    ;; Only this pool: a run that started meanwhile keeps its own.
    (compare-and-set! thread-pool pool nil)))

(defn create-thread-pool!
  "Create a thread pool to write JUnit output with. JUnit output is written in background threads so tests are not
  slowed down by it."
  []
  ;; A pass that never reached `:summary` can leave writers behind; let them finish before new ones start.
  (drain-writers!)
  (reset! thread-pool (Executors/newCachedThreadPool
                       (reify ThreadFactory
                         (newThread [_ r]
                           (doto (Thread. r)
                             (.setName "JUnit XML output writer")
                             (.setDaemon true)))))))

(defn write-ns-result!
  "Submit a background thread task to write the JUnit output for the tests in a namespace when an `:end-test-ns` event
  is encountered."
  [result]
  ;; One read of the atom: [[wait-for-writes-to-finish]] can clear it, or shut the pool down, at any moment.
  (let [^ThreadPoolExecutor pool @thread-pool
        ^Callable thunk          (fn []
                                   (write-ns-result!* result))]
    (try
      (.submit pool thunk)
      ;; A nil pool throws too: the writers are gone, so this file is missing and the run must not look finished.
      (catch Exception _
        (reset! write-failed? true)
        (warn! "could not write JUnit results for" (str (:ns result)) "(the writers had shut down)")))))

(defn wait-for-writes-to-finish
  "Wait up to 10 seconds for the thread pool that writes results to finish.
  Returns true when every file of the run was written, and false when a write failed or was still running."
  []
  (drain-writers!)
  (not @write-failed?))
