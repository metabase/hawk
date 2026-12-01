(ns mb.hawk.junit
  (:require
   [clojure.test :as t]
   [mb.eftest.report :as eftest.report]
   [mb.hawk.junit.write :as write]))

(set! *warn-on-reflection* true)

;; Var-less `:error`s (fixture-init throws, namespace load/compile errors) belong to no test var, so they can't be
;; attached to a namespace's `<testcase>` output. We collect them here by namespace symbol (nil when there is none).
;; A namespace's errors are written when it ends; those with no namespace are rare, and are rewritten as each one
;; arrives. See `mb.hawk.junit.write`.
(defonce ^:private var-less-errors (atom {}))

(defn- record-var-less-error!
  "Add `error` to the run's var-less errors, writing the batch at once when it belongs to no namespace."
  [error]
  ;; The path starts with the namespace object, or its symbol.
  (let [test-ns (some-> error :testing-path first str symbol)]
    (if test-ns
      (swap! var-less-errors update test-ns (fnil conj []) error)
      ;; The lock keeps two writers off the same temporary file, and makes the last file written the most complete.
      (locking var-less-errors
        (write/write-var-less-errors! nil (get (swap! var-less-errors update nil (fnil conj []) error) nil))))))

(defn- write-ns-var-less-errors!
  "Write the var-less errors recorded for `test-ns`, a namespace symbol, and forget them."
  [test-ns]
  (let [[old] (swap-vals! var-less-errors dissoc test-ns)]
    (write/write-var-less-errors! test-ns (get old test-ns))))

(defn clear-output!
  "Delete the JUnit output of an earlier run."
  []
  (write/clean-output-dir!))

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

(defmethod handle-event!* :begin-test-run
  [_]
  (write/clean-output-dir!)
  (reset! var-less-errors {})
  (write/create-thread-pool!))

(defmethod handle-event!* :summary
  [summary]
  ;; Errors for a namespace that never reported `:end-test-ns`.
  (doseq [test-ns (remove nil? (keys @var-less-errors))]
    (write-ns-var-less-errors! test-ns))
  (when (write/wait-for-writes-to-finish)
    (write/write-summary! summary)))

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
  (write-ns-var-less-errors! (ns-name test-ns))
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
