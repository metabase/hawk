(ns ^:exclude-tags-test ^:mic/test mb.hawk.core-test
  (:require
   [clojure.set :as set]
   [clojure.test :refer :all]
   [mb.hawk.core :as hawk]
   [mb.hawk.hooks :as hawk.hooks]
   [mb.hawk.junit :as hawk.junit]))

(deftest simple
  ;; need a test that already exists without moving them or circularity
  (is (= 1 1)))

(deftest ^:exclude-this-test find-tests-test
  (testing "symbol naming"
    (testing "namespace"
      (let [tests (hawk/find-tests 'mb.hawk.assert-exprs-test nil)]
        (is (seq tests))
        (is (every? var? tests))))
    (testing "var"
      (is (= [(resolve 'mb.hawk.assert-exprs-test/partial=-test)]
             (hawk/find-tests 'mb.hawk.assert-exprs-test/partial=-test nil)))))
  (testing "directory"
    (let [tests (hawk/find-tests "test/mb/hawk" nil)]
      (is (seq tests))
      (is (every? var? tests))
      (is (contains? (set tests) (resolve 'mb.hawk.core-test/find-tests-test)))
      (is (contains? (set tests) (resolve 'mb.hawk.assert-exprs-test/partial=-test))))
    (testing "Exclude directories"
      (is (empty? (hawk/find-tests nil {:exclude-directories ["src" "test"]}))))
    (testing "Namespace pattern"
      (is (some? (hawk/find-tests nil {:namespace-pattern "^mb\\.hawk\\.core-test$"})))
      (is (empty? (hawk/find-tests nil {:namespace-pattern "^mb\\.hawk\\.corn-test$"})))))
  (testing "everything"
    (let [tests (hawk/find-tests nil nil)]
      (is (seq tests))
      (is (every? var? tests))
      (is (contains? (set tests) (resolve 'mb.hawk.core-test/find-tests-test)))))
  (testing "ignore var options"
    ;; note this is a set here. but that gets normalized and the cli can pass a sequence
    (let [tests (set (hawk/find-tests nil {:ignored {:vars #{"mb.hawk.core-test/simple"}}}))
          expected (into #{}
                         (comp
                          (keep (fn [[_l v]]
                                  (when (and (-> v meta :test)
                                             (not= (-> v meta :name) 'simple))
                                    (symbol (format "%s/%s"
                                                    (-> v meta :ns ns-name)
                                                    (-> v meta :name))))))
                          (map resolve))
                         (ns-publics 'mb.hawk.core-test))]
      (is (set/subset? expected tests))
      (is (not (contains? tests #'mb.hawk.core-test/simple)))
      (is (contains? tests #'mb.hawk.core-test/find-tests-test))))
  (testing "sequence"
    (let [tests (hawk/find-tests ['mb.hawk.assert-exprs-test
                                  'mb.hawk.assert-exprs-test/partial=-test
                                  "test/mb/hawk"]
                                 nil)]
      (is (seq tests))
      (is (every? var? tests))
      (is (contains? (set tests) (resolve 'mb.hawk.core-test/find-tests-test))))))

(def ^:private this-ns (ns-name *ns*))

(deftest exclude-tags-test
  (are [options] (every? (set (hawk/find-tests this-ns options)) [#'find-tests-test #'exclude-tags-test])
    nil
    {:exclude-tags nil}
    {:exclude-tags []}
    {:exclude-tags #{}}
    {:exclude-tags [:another/tag]})

  (are [options] (not (some (set (hawk/find-tests this-ns options)) [#'find-tests-test #'exclude-tags-test]))
    {:exclude-tags [:exclude-tags-test]}
    {:exclude-tags #{:exclude-tags-test}}
    {:exclude-tags [:exclude-tags-test :another/tag]})

  (are [options] (let [tests (set (hawk/find-tests this-ns options))]
                   (and (not (contains? tests #'find-tests-test))
                        (contains? tests #'exclude-tags-test)))
    {:exclude-tags [:exclude-this-test]}
    {:exclude-tags #{:exclude-this-test}}
    {:exclude-tags [:exclude-this-test :another/tag]}))

(deftest only-tags-test
  (are [options] (= []
                    (hawk/find-tests this-ns options))
    {:only-tags [:another/tag]}
    {:only-tags [:another/tag :exclude-tags-test]}
    {:only-tags [:another/tag :exclude-this-test]})
  (are [options] (= (hawk/find-tests this-ns {})
                    (hawk/find-tests this-ns options))
    {:only-tags [:exclude-tags-test]}
    {:only-tags #{:exclude-tags-test}})
  (are [options] (= [#'find-tests-test]
                    (hawk/find-tests this-ns options))
    {:only-tags [:exclude-this-test]}
    {:only-tags #{:exclude-this-test}}
    {:only-tags [:exclude-this-test :exclude-tags-test]}
    {:only-tags #{:exclude-this-test :exclude-tags-test}})
  (are [options] (= [#'find-tests-test]
                    (hawk/find-tests this-ns options))
    {:only-tags [:exclude-this-test]}
    {:only-tags #{:exclude-this-test}}))

(deftest only-tags-text-filter-test
  (let [loaded     (atom [])
        load-ns    @#'hawk/load-test-namespace
        find-tests (fn [options]
                     (reset! loaded [])
                     (with-redefs [hawk/load-test-namespace (fn [ns-symb]
                                                              (swap! loaded conj ns-symb)
                                                              (load-ns ns-symb))]
                       (doall (hawk/find-tests "test/mb/hawk/text_filter"
                                               (merge {:only-tags [:mb.hawk.text-filter/tag]} options)))))]
    (testing "Without the option, Hawk loads each namespace to read its tags"
      (is (= ['mb.hawk.text-filter.tagged-test/tagged-test]
             (map symbol (find-tests {}))))
      (is (= #{'mb.hawk.text-filter.tagged-test 'mb.hawk.text-filter.untagged-test}
             (set @loaded))))
    (testing "With the option, Hawk does not load a file without the text of the tags, and finds the same tests"
      (is (= ['mb.hawk.text-filter.tagged-test/tagged-test]
             (map symbol (find-tests {:only-tags-text-filter true}))))
      (is (= ['mb.hawk.text-filter.tagged-test]
             @loaded)))
    (testing "The option has no effect without :only-tags"
      (find-tests {:only-tags nil, :only-tags-text-filter true})
      (is (= #{'mb.hawk.text-filter.tagged-test 'mb.hawk.text-filter.untagged-test}
             (set @loaded))))
    (testing "A single file without the text of the tags is not loaded"
      (reset! loaded [])
      (with-redefs [hawk/load-test-namespace (fn [ns-symb] (swap! loaded conj ns-symb) (load-ns ns-symb))]
        (is (empty? (hawk/find-tests "test/mb/hawk/text_filter/untagged_test.clj"
                                     {:only-tags [:mb.hawk.text-filter/tag], :only-tags-text-filter true}))))
      (is (empty? @loaded)))))

(deftest only-test
  (testing "Can find tests when supplied a namespace"
    (is (some #{#'only-test}
              (hawk/find-tests 'mb.hawk.core-test nil))))
  (testing "Can find tests when supplied a dir"
    (is (some #{#'only-test}
              (hawk/find-tests "test/mb/hawk" nil))))
  (testing "Can find tests when supplied a file path"
    (is (some #{#'only-test}
              (hawk/find-tests "test/mb/hawk/core_test.clj" nil)))))

(defn- summaries-written
  "Run the tests `options` select, as the CLI does but returning instead of exiting, and return the counts of each
  JUnit summary written."
  [options]
  (let [summaries (atom [])]
    ;; JUnit output stubbed out, so this run leaves the enclosing run's output alone.
    (with-redefs-fn {#'hawk.junit/handle-event!  (constantly nil)
                     #'hawk.junit/clear-output!  (constantly nil)
                     #'hawk.junit/write-summary! #(swap! summaries conj (select-keys % [:test :pass :fail :error]))}
      ;; As a top-level run: this test already runs inside one, which would make the call nested.
      #(with-bindings {#'hawk/*in-run?* false
                       #'*out*          (java.io.StringWriter.)}
         (#'hawk/find-and-run-tests-with-options (merge {:mode :repl} options))))
    @summaries))

(deftest ^:synchronized summary-covers-the-whole-run-test
  (testing "a run with :times writes one summary, with every pass's counts"
    (is (= [{:test 2, :pass 2, :fail 0, :error 0}]
           (summaries-written {:only ['mb.hawk.core-test/simple], :times 2}))))

  (testing "a run that selects no tests still finishes, so it gets a summary"
    (is (= [{:test 0, :pass 0, :fail 0, :error 0}]
           (summaries-written {:only ['mb.hawk.core-test], :only-tags [:no-such-tag]})))))

(deftest ^:synchronized nested-run-writes-no-junit-test
  (testing "a run that a test starts reports nothing to JUnit, which belongs to the outer run"
    (let [events (atom [])]
      (with-redefs-fn {#'hawk.junit/handle-event! #(swap! events conj (:type %))}
        #(binding [*out* (java.io.StringWriter.)]
           (with-bindings {#'hawk/*in-run?* true}
             (hawk/run-tests [#'simple]))))
      (is (empty? @events))))

  (testing "a top-level run does report to JUnit"
    (let [events (atom [])]
      (with-redefs-fn {#'hawk.junit/handle-event! #(swap! events conj (:type %))}
        #(binding [*out* (java.io.StringWriter.)]
           (with-bindings {#'hawk/*in-run?* false}
             (hawk/run-tests [#'simple]))))
      (is (= [:begin-test-run :summary]
             (filter #{:begin-test-run :summary} @events))))))

(deftest ^:synchronized custom-reporter-gets-no-summary-test
  (testing "a run with its own :report writes no JUnit files, so it gets no summary"
    (is (empty? (summaries-written {:only ['mb.hawk.core-test/simple], :report (constantly nil)})))))

(deftest ^:synchronized hook-started-run-writes-no-junit-test
  (testing "a run that an after-run hook starts is nested, and reports nothing to JUnit"
    (let [events (atom [])]
      (with-redefs-fn {#'hawk.junit/handle-event!  #(swap! events conj (:type %))
                       #'hawk.junit/clear-output!  (constantly nil)
                       #'hawk.junit/write-summary! (constantly nil)
                       #'hawk.hooks/after-run      (fn [_] (hawk/run-tests [#'simple]))}
        #(with-bindings {#'hawk/*in-run?* false
                         #'*out*          (java.io.StringWriter.)}
           (#'hawk/find-and-run-tests-with-options {:mode :repl, :only ['mb.hawk.core-test/simple]})))
      ;; One run's worth: the main run's, not the hook's.
      (is (= [:begin-test-run :summary]
             (filter #{:begin-test-run :summary} @events))))))
