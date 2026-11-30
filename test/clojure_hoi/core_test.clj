(ns clojure-hoi.core-test
  (:require [clojure.test :refer [deftest is run-tests]]
            [clojure-hoi.parallel-filter-test]
            [clojure-hoi.primes-test]
            [clojure-hoi.core :refer [strings-without-neighbors]]))

(deftest examples-and-boundaries
  (is (= '("") (strings-without-neighbors '("a" "b" "c") 0)))
  (is (= '("a" "b" "c")
         (strings-without-neighbors '("a" "b" "c") 1)))
  (is (= '("ab" "ac" "ba" "bc" "ca" "cb")
         (strings-without-neighbors '("a" "b" "c") 2)))
  (is (= '() (strings-without-neighbors '() 2)))
  (is (= '("aba" "bab")
         (strings-without-neighbors '("a" "b") 3))))

(deftest invalid-length
  (is (thrown? clojure.lang.ExceptionInfo
               (strings-without-neighbors '("a") -1)))
  (is (thrown? clojure.lang.ExceptionInfo
               (strings-without-neighbors '("a") 1.5))))

(defn -main [& _]
  (let [result (try
                 (run-tests 'clojure-hoi.core-test
                            'clojure-hoi.primes-test
                            'clojure-hoi.parallel-filter-test)
                 (finally (shutdown-agents)))]
    (when (pos? (+ (:fail result) (:error result)))
      (System/exit 1))))
