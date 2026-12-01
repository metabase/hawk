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
  (let [calls (atom [])]
    ;; Fresh state and captured writers, so this test's events stay out of the enclosing run's JUnit output.
    (with-redefs-fn {#'junit/var-less-errors       (atom {})
                     #'write/write-var-less-errors! (fn [ns-symbol errors]
                                                      (when (seq errors)
                                                        (swap! calls conj [:var-less ns-symbol (mapv :message errors)])))
                     #'write/write-ns-result!       #(swap! calls conj [:ns-result (ns-name (:ns %))])}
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

(defn- summaries-written
  "Handle a `:summary` event, with the namespace writers reporting `finished?`, and return the counts of each summary
  written."
  [finished?]
  (let [summaries (atom [])]
    (with-redefs-fn {#'write/wait-for-writes-to-finish (constantly finished?)
                     #'write/write-summary!            #(swap! summaries conj %)}
      #(junit/handle-event! {:type :summary, :test 3, :pass 5, :fail 1, :error 0}))
    (map #(select-keys % [:test :pass :fail :error]) @summaries)))

(deftest ^:synchronized summary-marks-a-finished-run-test
  (testing ":summary writes the marker once the namespace files are written"
    (is (= [{:test 3, :pass 5, :fail 1, :error 0}]
           (summaries-written true))))

  (testing ":summary writes no marker when namespace files were still being written"
    (is (empty? (summaries-written false)))))
