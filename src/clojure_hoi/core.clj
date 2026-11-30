(ns clojure-hoi.core)

(defn strings-without-neighbors
  "Returns all strings of length n from alphabet, with no equal adjacent letters.
   alphabet is a sequence of one-character strings; n is a non-negative integer."
  [alphabet n]
  (when-not (and (integer? n) (not (neg? n)))
    (throw (ex-info "N must be a non-negative integer" {:n n})))
  (reduce
   (fn [words _]
     (reduce concat
             '()
             (map (fn [word]
                    (map (fn [letter] (str word letter))
                         (remove (fn [letter]
                                   (= (last word) (first letter)))
                                 alphabet)))
                  words)))
   '("")
   (range n)))

(defn -main [& args]
  (let [n (if (seq args) (parse-long (first args)) 2)
        alphabet (if (next args) (rest args) '("a" "b" "c"))]
    (when (nil? n)
      (throw (ex-info "First argument must be an integer N" {:args args})))
    (println (strings-without-neighbors alphabet n))))
