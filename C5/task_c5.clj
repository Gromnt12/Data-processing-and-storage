(ns task-c5
  (:import [java.util.concurrent CountDownLatch Phaser]))

(defn- run-table [n work]
  (when-not (and (pos-int? n) (>= n 2))
    (throw (IllegalArgumentException. "Нужно как минимум два философа")))
  (let [forks (vec (repeatedly n #(ref {:uses 0 :held? false})))
        ready (CountDownLatch. n)
        start (promise)
        jobs (mapv (fn [i]
                     (future
                       (.countDown ready)
                       @start
                       (work (forks i) (forks (mod (inc i) n)))))
                   (range n))]
    (.await ready)
    (let [begin (System/nanoTime)]
      (deliver start true)
      (let [meals (mapv deref jobs)
            elapsed (/ (- (System/nanoTime) begin) 1e6)]
        {:elapsed-ms elapsed
         :meals meals
         :fork-uses (mapv #(:uses @%) forks)}))))

(defn dine
  "Каждый философ чередует размышление и еду заданное число раз.
   Время задаётся в миллисекундах."
  [n think-ms eat-ms rounds]
  (when-not (every? nat-int? [think-ms eat-ms rounds])
    (throw (IllegalArgumentException. "Время и число циклов должны быть целыми и неотрицательными")))
  (let [attempts (atom 0)
        result (run-table
                 n (fn [left right]
                     (dotimes [_ rounds]
                       (Thread/sleep think-ms)
                       (dosync
                         ;; Atom учитывает и те попытки, которые STM откатит.
                         (swap! attempts inc)
                         (alter left update :uses inc)
                         (alter right update :uses inc)
                         ;; Обе вилки заняты на всё время еды. При откате
                         ;; счётчики вилок вернутся к прежним значениям.
                         (Thread/sleep eat-ms)))
                     rounds))]
    (assoc result :stm-restarts (- @attempts (* n rounds)))))

(defn livelock
  "Ограниченный эксперимент с симметричным захватом вилок.
   Барьер воспроизводит одно и то же расписание на каждом круге."
  [n rounds]
  (when-not (pos-int? rounds)
    (throw (IllegalArgumentException. "Число попыток должно быть положительным")))
  (when-not (and (pos-int? n) (<= 2 n 65535))
    (throw (IllegalArgumentException. "Для барьера нужно от 2 до 65535 участников")))
  (let [phase (Phaser. n)
        sync! (fn []
                (when (neg? (.arriveAndAwaitAdvance phase))
                  (throw (ex-info "Эксперимент прерван" {}))))
        result (run-table
                 n (fn [left right]
                     (try
                       (loop [i 0, meals 0]
                         (if (= i rounds)
                           meals
                           (do
                             (dosync (alter left assoc :held? true))
                             (sync!)
                             (let [ate? (dosync
                                          (when-not (:held? @right)
                                            (alter right assoc :held? true)
                                            (alter left update :uses inc)
                                            (alter right update :uses inc)
                                            true))]
                               ;; Все успевают проверить правую вилку до того,
                               ;; как кто-нибудь положит левую обратно.
                               (sync!)
                               (dosync
                                 (alter left assoc :held? false)
                                 (when ate? (alter right assoc :held? false)))
                               (sync!)
                               (recur (inc i) (if ate? (inc meals) meals))))))
                       (catch Throwable e
                         (.forceTermination phase)
                         (throw e)))))]
    (assoc result :acquisition-attempts (* n rounds))))

(defn -main [& args]
  (try
    (prn
      (cond
        (empty? args) (dine 5 5 10 10)
        (and (= "livelock" (first args)) (= 3 (count args)))
        (apply livelock (map parse-long (rest args)))
        (= 4 (count args)) (apply dine (map parse-long args))
        :else (throw (IllegalArgumentException.
                       "Аргументы: N THINK_MS EAT_MS ROUNDS или livelock N ROUNDS"))))
    (finally (shutdown-agents))))
