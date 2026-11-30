(ns clojure-hoi.parallel-filter)

(defn parallel-filter
  "Лениво фильтрует вход с сохранением порядка. Каждый future проверяет
   один блок. Одновременно в очереди находится не более workers блоков."
  ([pred coll]
   (parallel-filter pred coll 64 4))
  ([pred coll block-size workers]
   (when-not (every? pos-int? [block-size workers])
     (throw (IllegalArgumentException. "block-size и workers должны быть положительными целыми")))
   (letfn [(emit [queue blocks]
             (lazy-seq
               (loop [pending queue, remaining blocks]
                 (cond
                   (and (< (count pending) workers) (seq remaining))
                   (let [block (first remaining)
                         job (future (filterv pred block))]
                     (recur (conj pending job) (rest remaining)))

                   (seq pending)
                   (let [matches @(peek pending)
                         tail (pop pending)]
                     (if (seq matches)
                       (concat matches (emit tail remaining))
                       (recur tail remaining)))))))]
     (emit clojure.lang.PersistentQueue/EMPTY (partition-all block-size coll)))))

(defn -main [& _]
  ;; Моделируем проверку с ожиданием ответа внешнего сервиса.
  (let [pred (fn [n] (Thread/sleep 2) (even? n))
        input (range 256)]
    (try
      (dorun (parallel-filter pred (range 32) 8 4))
      (dorun (filter pred (range 32)))
      (println "filter, 256 элементов:")
      (let [expected (time (vec (filter pred input)))]
        (println "parallel-filter, 4 работника, по 8 элементов в блоке:")
        (let [actual (time (vec (parallel-filter pred input 8 4)))]
          (assert (= expected actual))
          (println "Результаты совпали. Найдено элементов:" (count actual))))
      (finally (shutdown-agents)))))
