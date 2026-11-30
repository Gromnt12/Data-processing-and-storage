(ns task-c6)

;;;an empty route map
;;;it is enough to use either forward or backward part (they correspond to each other including shared reference to number of tickets)
;;;:forward is a map with route start point names as keys and nested map as values
;;;each nested map has route end point names as keys and route descriptor as values
;;;each route descriptor is a map (structure in fact) of the fixed structure where 
;;;:price contains ticket price
;;;and :tickets contains reference to tickets number
;;;:backward has the same structure but start and end points are reverted 
(def empty-map
  {:forward {},
   :backward {}})

(defn route
  "Add a new route (route) to the given route map
   route-map - route map to modify
   from - name (string) of the start point of the route
   to - name (string) of the end poiunt of the route
   price - ticket price
   tickets-num - number of tickets available"
  [route-map from to price tickets-num]
  (when (neg? price)
    (throw (IllegalArgumentException. "Цена билета должна быть неотрицательной")))
  (let [tickets (ref tickets-num :validator (fn [state] (>= state 0))),     ;reference for the number of tickets 
        orig-source-desc (or (get-in route-map [:forward from]) {}),
        orig-reverse-dest-desc (or (get-in route-map [:backward to]) {}),
        route-desc {:price price,                                            ;route descriptor
                   :tickets tickets},
        source-desc (assoc orig-source-desc to route-desc),
        reverse-dest-desc (assoc orig-reverse-dest-desc from route-desc)]
    (-> route-map
      (assoc-in [:forward from] source-desc)
      (assoc-in [:backward to] reverse-dest-desc))))

(def ^:dynamic *transaction-attempts*
  "Счётчик запусков тела dosync для текущего эксперимента."
  nil)

(defn- restore-path [parents from to]
  (loop [city to, path '()]
    (if (= city from)
      path
      (recur (get parents city) (conj path city)))))

(defn- cheapest-path [route-map from to]
  ;; Очередь содержит пары [цена город] с наименьшей ценой в начале.
  (loop [queue (sorted-set [0 from]), costs {from 0}, parents {}]
    (when-let [[cost city :as entry] (first queue)]
      (if (= city to)
        {:price cost :path (restore-path parents from to)}
        (let [relax (fn [[q distances prev :as current] dest {:keys [price tickets]}]
                      (let [candidate (+ cost price)
                            known (get distances dest)]
                        (if (and (or (nil? known) (< candidate known))
                                 (pos? @tickets))
                          [(conj (disj q [known dest]) [candidate dest])
                           (assoc distances dest candidate)
                           (assoc prev dest city)]
                          current)))
              [q distances prev] (reduce-kv relax [(disj queue entry) costs parents]
                                            (get-in route-map [:forward city] {}))]
          (recur q distances prev))))))

(defn book-tickets
  "Бронирует по одному билету на каждый участок самого дешёвого доступного пути.
   :path перечисляет пункты прибытия. При отказе возвращается :error."
  [route-map from to]
  (if (= from to)
    {:path '() :price 0}
    (dosync
      (when *transaction-attempts* (swap! *transaction-attempts* inc))
      (if-let [booking (cheapest-path route-map from to)]
        (do
          (doseq [[a b] (partition 2 1 (cons from (:path booking)))]
            (alter (get-in route-map [:forward a b :tickets]) dec))
          booking)
        {:error :no-available-route}))))

;;;cities
(defn new-route-map []
  (-> empty-map
             (route "City1" "Capital"    200 5)
             (route "Capital" "City1"    250 5)
             (route "City2" "Capital"    200 5)
             (route "Capital" "City2"    250 5)
             (route "City3" "Capital"    300 3)
             (route "Capital" "City3"    400 3)
             (route "City1" "Town1_X"    50 2)
             (route "Town1_X" "City1"    150 2)
             (route "Town1_X" "TownX_2"  50 2)
             (route "TownX_2" "Town1_X"  150 2)
             (route "TownX_2" "City2"    50 3)
             (route "City2" "TownX_2"    150 3)
             (route "City2" "Town2_3"    50 2)
             (route "Town2_3" "City2"    150 2)
             (route "Town2_3" "City3"    50 3)
             (route "City3" "Town2_3"    150 2)))

(def spec1 (new-route-map))

(defn booking-future [route-map from to init-delay loop-delay]
  (future 
    (Thread/sleep init-delay) 
    (loop [bookings []]
      (Thread/sleep loop-delay)
      (let [booking (book-tickets route-map from to)]
        (cond
          (:error booking) bookings
          (= from to) (conj bookings booking)
          :else (recur (conj bookings booking)))))))

(defn print-bookings [name ft]
  (println (str name ":") (count ft) "bookings")
  (doseq [booking ft]
    (println "price:" (booking :price) "path:" (booking :path) )))

(defn run
  "Три клиента бронируют билеты до исчерпания доступных маршрутов.
   Каждый запуск начинает с исходного запаса билетов."
  ([] (run [0 2 4] 12))
  ([initial-delays loop-delay]
   (let [route-map (new-route-map)
         requests [["City1" "City3"] ["City1" "City2"] ["City2" "City3"]]
         attempts (atom 0)
         begin (System/nanoTime)]
     (when-not (and (= (count requests) (count initial-delays))
                    (every? nat-int? (conj (vec initial-delays) loop-delay)))
       (throw (IllegalArgumentException. "Нужны три начальные задержки и интервал в миллисекундах")))
     (binding [*transaction-attempts* attempts]
       (let [jobs (mapv (fn [[from to] delay]
                          (booking-future route-map from to delay loop-delay))
                        requests initial-delays)
             bookings (mapv deref jobs)
             ;; Каждый клиент завершает цикл одним отказом.
             completed (+ (count jobs) (reduce + (map count bookings)))]
         {:bookings (zipmap requests bookings)
          :elapsed-ms (/ (- (System/nanoTime) begin) 1e6)
          :transactions completed
          :attempts @attempts
          :restarts (- @attempts completed)})))))

(defn -main [& _]
  (try
    (let [result (run)]
      (doseq [[[from to] bookings] (:bookings result)]
        (print-bookings (str from " -> " to) bookings))
      (prn (dissoc result :bookings)))
    (finally (shutdown-agents))))
