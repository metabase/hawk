(ns mb.hawk.junit
  (:require
   [clojure.test :as t]
   [mb.eftest.report :as eftest.report]
   [mb.hawk.junit.write :as write]))

(set! *warn-on-reflection* true)

;; Var-less `:error`s belong to no test var, so they can't be attached to a namespace's `<testcase>` output. Those from
;; a namespace's fixtures are kept by namespace symbol and written when it ends. Those with no namespace are rare, and
;; their file is rewritten as each one arrives. See `mb.hawk.junit.write`.
(defonce ^:private fixture-errors (atom {}))

(defonce ^:private errors-outside-tests (atom []))

(defn- record-var-less-error!
  "Keep `error` with its namespace's fixture errors, or write it at once when it has no namespace."
  [error]
  ;; The path starts with the namespace object, or its symbol.
  (if-let [ns-symbol (some-> error :testing-path first str symbol)]
    (swap! fixture-errors update ns-symbol (fnil conj []) error)
    ;; The lock keeps two writers off the same temporary file, and makes the last file written the most complete.
    (locking errors-outside-tests
      (write/write-var-less-errors! nil (swap! errors-outside-tests conj error)))))

(defn- write-fixture-errors!
  "Write the fixture errors recorded for `ns-symbol`, and forget them."
  [ns-symbol]
  (let [[old] (swap-vals! fixture-errors dissoc ns-symbol)]
    (write/write-var-less-errors! ns-symbol (get old ns-symbol))))

;; How many runs are under way. A test can start a run of its own (`hawk/run-tests` inside a test); that nested run
;; shares the outer run's writers and errors, and only the outermost run sets them up and drains them.
(defonce ^:private run-depth (atom 0))

(defn clear-output!
  "Delete the JUnit output of an earlier run."
  []
  ;; A run that threw before its `:summary` can't leave a later run looking nested.
  (reset! run-depth 0)
  (write/clean-output-dir!))

(defn write-summary!
  "Write the run's `summary` counts to `mb_hawk_summary.json` once every other JUnit file of the run is written, and
  nothing when a file is missing.
  Call it once the whole run, every `:times` pass and the after-run hooks included, has finished."
  [summary]
  (when (write/wait-for-writes-to-finish)
    (write/write-summary! summary)))

(defmulti ^:private handle-event!*
  {:arglists '([event])}
  :type)

(defn handle-event!
  "Write JUnit output for a `clojure.test` event such as success or failure."
  [{test-var :var, :as event}]
  (let [test-var (or test-var
                     (when (seq t/*testing-vars*)
                       (last t/*testing-vars*)))
        event    (merge
                  {:var test-var}
                  event
                  (when test-var
                    {:ns (:ns (meta test-var))}))]
    (try
      (handle-event!* event)
      (catch Throwable e
        (throw (ex-info (str "Error handling event: " (ex-message e))
                        {:event event}
                        e))))))

;; for unknown event types (e.g. `:clojure.test.check.clojure-test/trial`) just ignore them.
(defmethod handle-event!* :default
  [_])

;; The start of one pass. The output dir is cleared once per run, by [[clear-output!]], so a `:times` pass keeps the
;; files and write failures of the passes before it. Any summary goes, though: a `run-tests` call that bypasses
;; [[clear-output!]] writes none of its own, and must not leave an earlier one beside its results.
(defmethod handle-event!* :begin-test-run
  [_]
  (write/delete-summary!)
  (when (= 1 (swap! run-depth inc))
    (reset! fixture-errors {})
    (reset! errors-outside-tests [])
    (write/create-thread-pool!)))

;; The end of one pass. The summary file waits for the whole run; see [[write-summary!]].
(defmethod handle-event!* :summary
  [_]
  (when (zero? (swap! run-depth #(max 0 (dec %))))
    ;; Errors for a namespace that never reported `:end-test-ns`.
    (doseq [ns-symbol (keys @fixture-errors)]
      (write-fixture-errors! ns-symbol))
    (write/wait-for-writes-to-finish)))

(defmethod handle-event!* :begin-test-ns
  [{test-ns :ns}]
  (alter-meta!
   test-ns assoc ::context
   {:start-time-ms   (System/currentTimeMillis)
    :timestamp       (java.time.OffsetDateTime/now)
    :test-count      0
    :error-count     0
    :failure-count   0
    :results         []}))

(defmethod handle-event!* :end-test-ns
  [{test-ns :ns, :as event}]
  ;; Before the results, so a namespace with a results file always has its errors file too.
  (write-fixture-errors! (ns-name test-ns))
  (let [context (::context (meta test-ns))
        result  (merge
                 event
                 context
                 {:duration-ms (- (System/currentTimeMillis) (:start-time-ms context))})]
    (write/write-ns-result! result)))

(defmethod handle-event!* :begin-test-var
  [{test-var :var}]
  (alter-meta!
   test-var assoc ::context
   {:start-time-ms   (System/currentTimeMillis)
    :assertion-count 0
    :results         []}))

(defmethod handle-event!* :end-test-var
  [{test-ns :ns, test-var :var, :as event}]
  (let [context (::context (meta test-var))
        result  (merge
                 event
                 context
                 {:duration-ms (- (System/currentTimeMillis) (:start-time-ms context))})]
    (alter-meta! test-ns update-in [::context :results] conj result)))

(defn- inc-ns-test-counts! [{test-ns :ns, :as _event} & ks]
  (alter-meta! test-ns update ::context (fn [context]
                                          (reduce
                                           (fn [context k]
                                             (update context k inc))
                                           context
                                           ks))))

(defn- record-assertion-result! [{test-var :var, :as event}]
  (let [event (assoc event :testing-contexts (vec t/*testing-contexts*))]
    (alter-meta! test-var update ::context
                 (fn [context]
                   (some-> context
                           (update :assertion-count inc)
                           (update :results conj event))))))

(defmethod handle-event!* :pass
  [event]
  (inc-ns-test-counts! event :test-count)
  (record-assertion-result! event))

(defmethod handle-event!* :fail
  [event]
  (inc-ns-test-counts! event :test-count :failure-count)
  (record-assertion-result! event))

(defmethod handle-event!* :error
  [{test-var :var, :as event}]
  (if test-var
    (do
      (inc-ns-test-counts! event :test-count :error-count)
      (record-assertion-result! event))
    ;; Some `:error` events happen because of fixture-initialization throws (or namespace load/compile errors) and
    ;; have no associated var/namespace. `clojure.test` still counts them toward the run's error total (and thus the
    ;; exit code), so surface them via a separate JUnit file rather than dropping them. `*testing-path*` gives the
    ;; namespace and fixture scope when known, purely for a readable name. See `mb.hawk.junit.write`.
    (record-var-less-error! (assoc event :testing-path eftest.report/*testing-path*))))
