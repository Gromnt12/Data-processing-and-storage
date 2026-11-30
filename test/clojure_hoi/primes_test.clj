(ns clojure-hoi.primes-test
  (:require [clojure.test :refer [deftest is]]
            [clojure-hoi.primes :refer [primes]]))

(deftest first-ten-primes
  (is (= [2 3 5 7 11 13 17 19 23 29] (take 10 primes))))

(deftest primes-through-one-thousand
  ;; Независимая проверка делением, в том числе для квадратов
  ;; и чисел с несколькими различными простыми делителями.
  (let [prime? (fn [n]
                 (not-any? #(zero? (rem n %))
                           (take-while #(<= (* % %) n) (range 2 n))))]
    (is (= (filter prime? (range 2 1001))
           (take-while #(<= % 1000) primes)))))

(deftest ten-thousandth-prime
  (is (= 104729 (nth primes 9999))))
