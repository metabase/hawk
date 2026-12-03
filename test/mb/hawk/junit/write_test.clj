(ns mb.hawk.junit.write-test
  (:require
   [clojure.java.io :as io]
   [clojure.test :refer :all]
   [clojure.xml :as xml]
   [mb.hawk.junit.write :as write])
  (:import
   (java.io ByteArrayInputStream File StringWriter)
   (java.nio.file Files)
   (java.nio.file.attribute FileAttribute)
   (java.util.concurrent Executors)
   (javax.xml.stream XMLOutputFactory XMLStreamWriter)))

(set! *warn-on-reflection* true)

(defn- result->element
  "Run `result` through the (private) assertion writer and parse the single element it produces, returning an XML
  map of the shape `{:tag ..., :attrs {...}, :content [...]}`."
  [result]
  (let [sw                 (StringWriter.)
        ^XMLStreamWriter w (.createXMLStreamWriter (XMLOutputFactory/newInstance) sw)]
    (.writeStartDocument w)
    (#'write/write-assertion-result!* w result)
    (.writeEndDocument w)
    (.flush w)
    (xml/parse (ByteArrayInputStream. (.getBytes (str sw) "UTF-8")))))

(def ^:private base-result
  {:file             "write_test.clj"
   :line             42
   :testing-contexts []
   :expected         1
   :actual           2
   :diffs            nil})

(deftest failure-message-attribute-test
  (testing "a :fail with a :message gets a `message` attribute on the <failure> element"
    (let [{:keys [tag attrs]} (result->element (assoc base-result :type :fail :message "should be equal"))]
      (is (= :failure tag))
      (is (= "should be equal" (:message attrs)))))

  (testing "a :fail without a :message has no `message` attribute"
    (let [{:keys [tag attrs]} (result->element (assoc base-result :type :fail :message nil))]
      (is (= :failure tag))
      (is (not (contains? attrs :message))))))

(def ^:private uncaught-message
  "The generic message `clojure.test` attaches to any exception that escapes a test var."
  "Uncaught exception, not in assertion.")

(deftest error-message-attribute-test
  (testing "an :error uses the exception's own message (not clojure.test's generic one) alongside `type`"
    (let [{:keys [tag attrs]} (result->element (assoc base-result
                                                      :type :error
                                                      :message uncaught-message
                                                      :actual (ex-info "kaboom" {})))]
      (is (= :error tag))
      (is (= "clojure.lang.ExceptionInfo" (:type attrs)))
      (is (= "kaboom" (:message attrs)))))

  (testing "an :error uses the *root cause* message when the exception has a cause chain"
    (let [{:keys [attrs]} (result->element (assoc base-result
                                                  :type :error
                                                  :message uncaught-message
                                                  :actual (ex-info "outer" {} (ex-info "deadlock - the real cause" {}))))]
      (is (= "deadlock - the real cause" (:message attrs)))))

  (testing "an :error falls back to the clojure.test :message when :actual is not a Throwable"
    (let [{:keys [attrs]} (result->element (assoc base-result
                                                  :type :error
                                                  :message "some non-exception message"
                                                  :actual :not-a-throwable))]
      (is (not (contains? attrs :type)))
      (is (= "some non-exception message" (:message attrs)))))

  (testing "an :error with no exception message and no :message has `type` but no `message`"
    (let [{:keys [attrs]} (result->element (assoc base-result
                                                  :type :error
                                                  :message nil
                                                  :actual (Throwable.)))]
      (is (= "java.lang.Throwable" (:type attrs)))
      (is (not (contains? attrs :message))))))

(defn- var-less-error->testcase
  "Run `result` through the (private) var-less error writer and parse the `<testcase>` element it produces."
  [result]
  (let [sw                 (StringWriter.)
        ^XMLStreamWriter w (.createXMLStreamWriter (XMLOutputFactory/newInstance) sw)]
    (.writeStartDocument w)
    (#'write/write-var-less-error!* w result)
    (.writeEndDocument w)
    (.flush w)
    (xml/parse (ByteArrayInputStream. (.getBytes (str sw) "UTF-8")))))

(deftest var-less-error-name-test
  (testing "a var-less error name is non-empty and never encodes a resolvable ns/var"
    (testing "with a namespace + fixture scope, the ns is included but not as an `ns/var` form"
      (let [nom (#'write/var-less-error-name {:testing-path ['metabase.foo-test :clojure.test/once-fixtures]
                                              :message      "Uncaught exception during fixture initialization."})]
        (is (seq nom))
        (is (re-find #"metabase\.foo-test" nom))
        (is (re-find #":once fixture" nom))
        ;; the collector attributes a failure by resolving `classname`/name to `ns/var`; the name must not look like one
        (is (not (re-find #"metabase\.foo-test/" nom)))))

    (testing "with no testing-path and no message, it still yields a non-empty name"
      (is (seq (#'write/var-less-error-name {}))))))

(deftest var-less-error-testcase-test
  (testing "a var-less error is emitted as a <testcase> with a non-empty name and NO classname"
    (let [{:keys [tag attrs content]}
          (var-less-error->testcase {:testing-path ['metabase.foo-test :clojure.test/once-fixtures]
                                     :message      "Uncaught exception during fixture initialization."
                                     :actual       (ex-info "fixture boom" {})})]
      (is (= :testcase tag))
      (is (seq (:name attrs)))
      ;; the crux of the contract: no resolvable var, so `parseJunit` yields `path: undefined` -> full rerun
      (is (not (contains? attrs :classname)))
      (let [{error-tag :tag, error-attrs :attrs} (first (filter :tag content))]
        (is (= :error error-tag))
        (is (= "clojure.lang.ExceptionInfo" (:type error-attrs)))
        (is (= "fixture boom" (:message error-attrs)))))))

(defn- do-with-output-dir
  "Call `f` with a fresh temporary directory standing in for the JUnit output dir."
  [f]
  (let [dir (.toFile (Files/createTempDirectory "hawk-junit" (make-array FileAttribute 0)))]
    (binding [write/*output-dir* (str dir)]
      (f dir))))

(defn- file-names [^File dir]
  (sort (map #(.getName ^File %) (.listFiles dir))))

(deftest write-var-less-errors-test
  (testing "each batch replaces the last one whole, leaving no temporary file"
    (do-with-output-dir
     (fn [dir]
       (write/write-var-less-errors! nil [{:message "first", :actual (ex-info "first" {})}])
       (write/write-var-less-errors! nil [{:message "first", :actual (ex-info "first" {})}
                                          {:message "second", :actual (ex-info "second" {})}])
       (is (= ["mb_hawk_errors_outside_tests.xml"] (file-names dir)))
       (is (= "2" (-> (io/file dir "mb_hawk_errors_outside_tests.xml") xml/parse :attrs :errors))))))

  (testing "an empty batch writes nothing"
    (do-with-output-dir
     (fn [dir]
       (write/write-var-less-errors! 'my.app-test [])
       (is (empty? (file-names dir))))))

  (testing "a namespace's errors get a file named after it"
    (do-with-output-dir
     (fn [dir]
       (write/write-var-less-errors! 'my.app-test [{:message "boom", :actual (ex-info "boom" {})}])
       (is (= ["mb_hawk_fixture_errors.my.app_test.xml"] (file-names dir)))))))

(deftest failed-write-test
  (testing "a failed write is logged, leaves no file, and keeps the run from being marked finished"
    (do-with-output-dir
     (fn [dir]
       ;; This test's own failure flag and pool, so the enclosing run's are untouched.
       (with-redefs-fn {#'write/write-failed? (atom false)
                        #'write/thread-pool   (atom nil)}
         #(let [err (StringWriter.)]
            (binding [*err* err]
              (is (false? (#'write/write-file! "broken.xml" (fn [_] (throw (ex-info "disk full" {})))))))
            (is (re-find #"could not write JUnit file .*broken\.xml \(disk full\)" (str err)))
            (is (empty? (file-names dir)))
            (is (false? (write/wait-for-writes-to-finish)))
            (write/clean-output-dir!)
            (is (true? (write/wait-for-writes-to-finish)))))))))

(deftest write-ns-result-test
  (testing "a namespace's results land in its own file, leaving no temporary file"
    (do-with-output-dir
     (fn [dir]
       (#'write/write-ns-result!* {:ns            (the-ns 'mb.hawk.junit.write-test)
                                   :duration-ms   5
                                   :timestamp     "2026-12-01T00:00:00Z"
                                   :test-count    0
                                   :error-count   0
                                   :failure-count 0
                                   :results       []})
       (is (= ["mb.hawk.junit.write_test.xml"] (file-names dir)))
       (is (= "mb.hawk.junit.write-test"
              (-> (io/file dir "mb.hawk.junit.write_test.xml") xml/parse :attrs :name)))))))

(deftest write-summary-test
  (testing "the summary file holds the run's counts as JSON"
    (do-with-output-dir
     (fn [dir]
       (write/write-summary! {:type :summary, :test 3, :pass 5, :fail 1, :error 0, :duration 12.5})
       (is (= [write/summary-filename] (file-names dir)))
       (is (= "{\"test\": 3, \"pass\": 5, \"fail\": 1, \"error\": 0}\n"
              (slurp (io/file dir write/summary-filename))))))))

(deftest rejected-ns-write-test
  (testing "a namespace write after the writers shut down is logged and keeps the run from being marked finished"
    (let [pool (doto (Executors/newCachedThreadPool) (.shutdown))
          err  (StringWriter.)]
      ;; This test's own pool and failure flag, so the enclosing run's writers are untouched.
      (with-redefs-fn {#'write/thread-pool   (atom pool)
                       #'write/write-failed? (atom false)}
        #(do
           (binding [*err* err]
             (write/write-ns-result! {:ns (the-ns 'mb.hawk.junit.write-test)}))
           (is (re-find #"could not write JUnit results for mb\.hawk\.junit\.write-test" (str err)))
           (is (false? (write/wait-for-writes-to-finish))))))))

(deftest pool-less-ns-write-test
  (testing "a namespace write with no writers at all also keeps the run from being marked finished"
    (with-redefs-fn {#'write/thread-pool   (atom nil)
                     #'write/write-failed? (atom false)}
      #(do
         (binding [*err* (StringWriter.)]
           (write/write-ns-result! {:ns (the-ns 'mb.hawk.junit.write-test)}))
         (is (false? (write/wait-for-writes-to-finish)))))))

(deftest clean-output-dir-test
  (testing "cleaning removes an earlier run's summary and files, and recreates the dir"
    (do-with-output-dir
     (fn [dir]
       ;; This test's own pool and failure flag, so the enclosing run's are untouched.
       (with-redefs-fn {#'write/thread-pool   (atom nil)
                        #'write/write-failed? (atom false)}
         #(do
            (write/write-summary! {:test 1, :pass 1, :fail 0, :error 0})
            (spit (io/file dir "old.xml") "<testsuite/>")
            (write/clean-output-dir!)
            (is (.isDirectory ^File dir))
            (is (empty? (file-names dir)))))))))

(deftest summary-digits-are-ascii-test
  (testing "the summary is valid JSON whatever the JVM's locale"
    (let [default (java.util.Locale/getDefault)]
      (try
        (java.util.Locale/setDefault (java.util.Locale/forLanguageTag "ar-EG-u-nu-arab"))
        (do-with-output-dir
         (fn [dir]
           (write/write-summary! {:test 12, :pass 34, :fail 0, :error 0})
           (is (= "{\"test\": 12, \"pass\": 34, \"fail\": 0, \"error\": 0}\n"
                  (slurp (io/file dir write/summary-filename))))))
        (finally
          (java.util.Locale/setDefault default))))))

(deftest clean-output-dir-retires-old-writers-test
  (testing "cleaning first drains writers a run left behind, so they can't write into the cleaned dir"
    (do-with-output-dir
     (fn [_dir]
       (let [old-pool (Executors/newCachedThreadPool)]
         ;; This test's own pool and failure flag, so the enclosing run's are untouched.
         (with-redefs-fn {#'write/thread-pool   (atom old-pool)
                          #'write/write-failed? (atom false)}
           #(do
              (write/clean-output-dir!)
              (is (.isTerminated old-pool))
              (is (nil? @@#'write/thread-pool)))))))))
