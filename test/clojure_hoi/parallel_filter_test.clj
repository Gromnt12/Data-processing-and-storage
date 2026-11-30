(ns clojure-hoi.parallel-filter-test
  (:require [clojure.test :refer [deftest is]]
            [clojure-hoi.parallel-filter :refer [parallel-filter]])
  (:import [java.util.concurrent CountDownLatch TimeUnit]))

(deftest finite-input
  (doseq [input [[] [0 1 2 3 4] [6 2 6 1 8 1 4] (range 100)]]
    (is (= (filter even? input) (parallel-filter even? input 3 2))))
  (is (= [nil false nil] (parallel-filter (constantly true) [nil false nil])))
  (is (empty? (parallel-filter neg? (range 2000) 2 3))))

(deftest infinite-input
  (is (= [0 77 154 231 308]
         (take 5 (parallel-filter #(zero? (mod % 77)) (range) 3 2)))))

(deftest bounded-lazy-input
  (let [seen (atom 0)
        input (map #(do (swap! seen inc) %) (iterate inc 0))
        result (parallel-filter even? input 4 2)]
    (is (zero? @seen))
    (is (= 0 (first result)))
    ;; partition-all может прочитать первый элемент следующего блока.
    (is (<= @seen 9))))

(deftest blocks-run-concurrently
  ;; Первые элементы двух блоков ждут друг друга перед продолжением.
  (let [started (CountDownLatch. 2)
        pred (fn [n]
               (if (#{0 2} n)
                 (do (.countDown started) (.await started 5 TimeUnit/SECONDS))
                 true))]
    (is (= [0 1 2 3] (parallel-filter pred (range 4) 2 2)))))
