(ns mb.hawk.junit-test
  (:require
   [clojure.test :refer :all]
   [mb.eftest.report :as eftest.report]
   [mb.hawk.junit :as junit]
   [mb.hawk.junit.write :as write]))

(set! *warn-on-reflection* true)

(defn- report-var-less-error!
  "Report an `:error` with no test var, as eftest does for a fixture that throws at `testing-path`."
  [message testing-path]
  (binding [eftest.report/*testing-path* testing-path]
    (junit/handle-event! {:type :error, :message message, :actual (ex-info message {})})))

(defn- writes
  "Call `f` with fresh var-less error state, returning the writes it made as `[:var-less ns messages]` and
  `[:ns-result ns]`, in order."
  [f]
  (let [calls            (atom [])
        write-var-less!  (fn [ns-symbol errors]
                           (when (seq errors)
                             (swap! calls conj [:var-less ns-symbol (mapv :message errors)])))
        write-ns-result! #(swap! calls conj [:ns-result (ns-name (:ns %))])]
    ;; Fresh state, as inside one run, and captured writers, so this test's events stay out of the enclosing run's
    ;; JUnit output.
    (with-redefs-fn {#'junit/run-depth                 (atom 1)
                     #'junit/fixture-errors            (atom {})
                     #'junit/errors-outside-tests      (atom [])
                     #'write/write-var-less-errors!    write-var-less!
                     #'write/write-ns-result!          write-ns-result!
                     #'write/wait-for-writes-to-finish (constantly true)}
      ;; Inside a test, `handle-event!` attributes an event to the running test var unless none is bound.
      #(binding [*testing-vars* (list)]
         (f)))
    @calls))

(deftest ^:synchronized namespace-less-errors-are-written-as-they-arrive-test
  (testing "each error with no namespace rewrites the whole batch, so a killed run keeps the errors so far"
    (is (= [[:var-less nil ["first load boom"]]
            [:var-less nil ["first load boom" "second load boom"]]]
           (writes #(do (report-var-less-error! "first load boom" nil)
                        (report-var-less-error! "second load boom" nil)))))))

(deftest ^:synchronized namespace-errors-are-written-when-it-ends-test
  (testing "a namespace's errors are written once, when it ends, before its results"
    (let [fake-ns (create-ns 'mb.hawk.junit-test.fake-test)]
      (is (= [[:var-less 'mb.hawk.junit-test.fake-test ["setup boom" "teardown boom"]]
              [:ns-result 'mb.hawk.junit-test.fake-test]]
             (writes #(do (junit/handle-event! {:type :begin-test-ns, :ns fake-ns})
                          (report-var-less-error! "setup boom" [fake-ns :clojure.test/once-fixtures])
                          (report-var-less-error! "teardown boom" [fake-ns :clojure.test/once-fixtures])
                          (junit/handle-event! {:type :end-test-ns, :ns fake-ns}))))))))

(deftest ^:synchronized summary-writes-fixture-errors-of-unfinished-namespaces-test
  (testing ":summary writes the fixture errors of a namespace that never reported :end-test-ns"
    (let [fake-ns (create-ns 'mb.hawk.junit-test.fake-test)]
      (is (= [[:var-less 'mb.hawk.junit-test.fake-test ["setup boom"]]]
             (writes #(do (report-var-less-error! "setup boom" [fake-ns :clojure.test/once-fixtures])
                          (junit/handle-event! {:type :summary, :test 0, :pass 0, :fail 0, :error 0}))))))))

(defn- summaries-written
  "Call [[junit/write-summary!]] with the run's files reporting `all-written?`, and return the counts of each summary
  written."
  [all-written?]
  (let [summaries (atom [])]
    (with-redefs-fn {#'write/wait-for-writes-to-finish (constantly all-written?)
                     #'write/write-summary!            #(swap! summaries conj %)}
      #(junit/write-summary! {:type :summary, :test 3, :pass 5, :fail 1, :error 0}))
    (map #(select-keys % [:test :pass :fail :error]) @summaries)))

(deftest summary-marks-a-finished-run-test
  (testing "the summary is written once every file of the run is written"
    (is (= [{:test 3, :pass 5, :fail 1, :error 0}]
           (summaries-written true))))

  (testing "no summary is written when a file is missing"
    (is (empty? (summaries-written false)))))

(deftest ^:synchronized write-failures-outlast-a-pass-test
  (testing "a later :times pass keeps an earlier pass's write failure, so the run still gets no summary"
    (let [write-failed? (atom true)]
      ;; This test's own failure flag and depth and no new pool, so the enclosing run's are untouched.
      (with-redefs-fn {#'junit/run-depth           (atom 0)
                       #'write/write-failed?       write-failed?
                       #'write/delete-summary!     (constantly nil)
                       #'write/create-thread-pool! (constantly nil)}
        #(junit/handle-event! {:type :begin-test-run}))
      (is (true? @write-failed?)))))

(deftest ^:synchronized nested-run-shares-the-outer-writers-test
  (testing "a run started inside a run neither replaces nor drains the outer run's writers"
    (let [calls (atom [])]
      ;; This test's own depth, and captured pool calls, so the enclosing run's writers are untouched.
      (with-redefs-fn {#'junit/run-depth                 (atom 0)
                       #'write/delete-summary!           (constantly nil)
                       #'write/create-thread-pool!       #(swap! calls conj :create-pool)
                       #'write/wait-for-writes-to-finish #(swap! calls conj :drain)}
        #(doseq [event [:begin-test-run :begin-test-run :summary :summary]]
           (junit/handle-event! {:type event})))
      (is (= [:create-pool :drain] @calls)))))

(deftest ^:synchronized begin-test-run-removes-an-earlier-summary-test
  (testing "a run that bypasses clear-output! still can't leave an earlier summary beside its results"
    (let [deleted (atom 0)]
      (with-redefs-fn {#'junit/run-depth           (atom 1)
                       #'write/delete-summary!     #(swap! deleted inc)
                       #'write/create-thread-pool! (constantly nil)}
        #(junit/handle-event! {:type :begin-test-run}))
      (is (= 1 @deleted)))))
