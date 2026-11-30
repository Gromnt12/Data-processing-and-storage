(ns clojure-hoi.primes)

(defn- sieve [candidate composites]
  (lazy-seq
    (loop [n candidate, table composites]
      (let [next-odd (+' n 2)]
        (if-let [steps (get table n)]
          ;; У одного составного числа может быть несколько простых делителей.
          (recur next-odd
                 (reduce (fn [entries step]
                           (update entries (+' n step) (fnil conj []) step))
                         (dissoc table n)
                         steps))
          ;; Меньшие кратные n уже вычеркнуты меньшими простыми делителями.
          (cons n (sieve next-odd (assoc table (*' n n) [(*' 2 n)]))))))))

(def primes
  "Бесконечная ленивая последовательность простых чисел по возрастанию."
  (cons 2 (sieve 3 {})))
