(ns mb.hawk.junit-test
  (:require
   [clojure.test :refer :all]
   [mb.hawk.junit :as junit]
   [mb.hawk.junit.write :as write]))

(set! *warn-on-reflection* true)

(defn- var-less-error [message]
  {:type :error, :message message, :actual (ex-info message {})})

(deftest ^:synchronized var-less-errors-are-written-as-they-arrive-test
  (testing "each var-less error rewrites the whole batch, so a run killed before :summary keeps the errors so far"
    (let [batches (atom [])]
      ;; A fresh error list, so this test's events stay out of the enclosing run's JUnit output.
      (with-redefs-fn {#'junit/var-less-errors       (atom [])
                       #'write/write-var-less-errors! #(swap! batches conj (mapv :message %))}
        (fn []
          ;; Inside a test, `handle-event!` attributes an event to the running test var unless none is bound.
          (binding [*testing-vars* (list)]
            (junit/handle-event! (var-less-error "first fixture boom"))
            (junit/handle-event! (var-less-error "second fixture boom")))))
      (is (= [["first fixture boom"]
              ["first fixture boom" "second fixture boom"]]
             @batches)))))

(deftest ^:synchronized summary-marks-a-finished-run-test
  (testing ":summary writes the marker once the namespace files are written"
    (let [summaries (atom [])]
      (with-redefs-fn {#'write/wait-for-writes-to-finish (constantly true)
                       #'write/write-summary!            #(swap! summaries conj %)}
        #(junit/handle-event! {:type :summary, :test 3, :pass 5, :fail 1, :error 0}))
      (is (= [{:test 3, :pass 5, :fail 1, :error 0}]
             (map #(select-keys % [:test :pass :fail :error]) @summaries)))))

  (testing ":summary writes no marker when namespace files were still being written"
    (let [summaries (atom [])]
      (with-redefs-fn {#'write/wait-for-writes-to-finish (constantly false)
                       #'write/write-summary!            #(swap! summaries conj %)}
        #(junit/handle-event! {:type :summary, :test 3, :pass 5, :fail 1, :error 0}))
      (is (empty? @summaries)))))
