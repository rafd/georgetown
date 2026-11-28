(ns georgetown.sim.terrain
  (:require
    [georgetown.sim.util.noise :as noise]))

(defn normalize-kernel [kernel]
  (let [sum (->> (mapcat identity kernel)
                 (reduce +))]
    (mapv (fn [x] (mapv #(/ % sum) x)) kernel)))

(defn gaussian-kernel [size sigma]
  (let [center (quot size 2)
        factor (/ 1 (* 2 Math/PI sigma sigma))
        gaussian (fn [x y]
                   (* factor (Math/exp (- (/ (+ (* (- x center) (- x center))
                                               (* (- y center) (- y center)))
                                            (* 2 sigma sigma))))))]
    (normalize-kernel
     (vec (for [x (range size)]
            (vec (for [y (range size)]
                   (gaussian x y))))))))

(defn convolve [matrix kernel]
  (let [rows (count matrix)
        cols (count (first matrix))
        ksize (count kernel)
        kcenter (quot ksize 2)]
    (vec (for [i (range rows)]
           (vec (for [j (range cols)]
                  (->> (for [ki (range ksize)
                             kj (range ksize)]
                         (let [ii (- i (- ki kcenter))
                               jj (- j (- kj kcenter))]
                           (if (and (>= ii 0) (< ii rows) (>= jj 0) (< jj cols))
                             (* (get-in matrix [ii jj]) (get-in kernel [ki kj]))
                             0)))
                       (reduce +))))))))

(defn gaussian-blur [size sigma matrix]
  (let [kernel (gaussian-kernel size sigma)]
    (convolve matrix kernel)))

#_(gaussian-blur
    3 1.0
    [[1 2 3]
     [4 5 6]
     [7 8 9]])

(defn clamp [low high value]
  (max low (min high value)))

(defn moisture
  [elevations]
  ;; moist wind blows from the west and loses moisture as it travels upwards
  ;; https://en.wikipedia.org/wiki/Orographic_lift
  (->> elevations
       (mapv (fn [row]
               (->> row
                    (cons 0)
                    (partition 2 1 [0])
                    (map (fn [[a b]]
                           [b (- b a)]))
                    (reduce (fn [memo [elevation elevation-delta]]
                              (let [moisture-loss (clamp 0.0 1.0
                                                         ;; some amount from traveling over
                                                         ;; more when elevation increases
                                                         (+ (* (::air memo)
                                                               0.05)
                                                            (* (::air memo)
                                                               (* 10
                                                                  (max 0 elevation-delta)
                                                                  (max 0 elevation-delta)
                                                                  elevation
                                                                  elevation))))]
                                (-> memo
                                    (update ::air +
                                            (- moisture-loss)
                                            ;; low lands evaporate some back
                                            (+ (* moisture-loss
                                                  (- 1 elevation)))
                                            ;; water adds more
                                            (if (zero? elevation)
                                              0.1
                                              0)
                                            )
                                    (update ::land conj (clamp 0.0 1.0
                                                               ;; scale air to land values
                                                               (* 12
                                                                  moisture-loss))))))
                            {::air 1.0
                             ::land []})
                    ::land
                    ((fn [v]
                       (subvec v 0 (inc (count row))))))))
       ;; blur, to simulate not "strictly north-south" wind
       (gaussian-blur 3 0.7)
       (gaussian-blur 5 0.5)
       (gaussian-blur 7 0.3)))

#_(moisture [[0.01 0.01 0.01 0.01]])

#_(moisture [[0.02 0.1 0.1 0.9 0.1]])

(defn gaussian [x sigma]
  (Math/exp (- (/ (Math/pow (- x 0.5) 2)
                  (* 2 (Math/pow sigma 2))))))

#_(* (gaussian 0.9 0.2)
     (gaussian 0.9 0.2))

(defn make-interpolator
  [[x0 x1] [y0 y1]]
  (let [m (/ (- y1 y0) (- x1 x0))
        b (- y0 (* m x0))]
    (fn [x]
      (+ (* m x) b))))

(def island-size 22)

(defn interior-elevation [size seed]
  (let [initial (noise/grid {:width size :height size
                             :scale 0.1 :seed seed :bands 10})
        gaussified (for [x (range size)
                         y (range size)]
                     (* ;; power, for steeper terrain
                        (Math/pow (get-in initial [x y]) 4)
                        ;; reduce height at edges (0.5 => 30% at edges)
                        (gaussian (/ x (dec size)) 0.5)
                        (gaussian (/ y (dec size)) 0.5)))
        rescale (make-interpolator
                  [(apply min gaussified)
                   (apply max gaussified)]
                  [0 1])
        threshold-water (fn [e]
                          (if (<= e 0.003)
                            0.0
                            e))
        final (->> gaussified
                   (mapv rescale)
                   (mapv threshold-water))]
    (vec
      (for [x (range size)]
        (vec
          (for [y (range size)]
            (get final (+ (* x size) y))))))))

(defn elevation
  "outer ring is always water"
  [seed]
  (let [interior (interior-elevation (- island-size 2) seed)
        last-index (dec island-size)]
    (vec
      (for [x (range island-size)]
        (vec
          (for [y (range island-size)]
            (if (or (zero? x)
                    (zero? y)
                    (= last-index x)
                    (= last-index y))
              0.0
              (get-in interior [(dec x) (dec y)]))))))))

#_(elevation (rand-int 5000))

(def latitude-range [-45.0 45.0])

(defn latitude [seed]
  (let [[low high] latitude-range]
    ;; java.util.Random gives near-equal first values for near-equal seeds
    (+ low (* (- high low)
              (.nextDouble (java.util.SplittableRandom. seed))))))

#_(latitude 1234)

(defn rank-normalize
  "values -> uniform 0..1 by rank (lowest 0.0, highest 1.0)"
  [values]
  (let [rank-of (->> values
                     (map-indexed vector)
                     (sort-by second)
                     (map-indexed (fn [rank [index _value]]
                                    [index rank]))
                     (into {}))
        last-rank (max 1 (dec (count values)))]
    (->> (range (count values))
         (mapv (fn [index]
                 (/ (rank-of index) (double last-rank)))))))

#_(rank-normalize [0.4 0.1 0.9 0.5])

(defn lot-seeds
  "0..1 per lot, low-frequency noise; spread to uniform so it can be used as a phase"
  [seed]
  (let [grid (noise/grid {:width island-size
                          :height island-size
                          :scale 0.08
                          :bands 1001
                          ;; offset seed, so not correlated with elevation
                          :seed (+ seed 7919)})
        normalized (rank-normalize (vec (apply concat grid)))]
    (->> normalized
         (partition island-size)
         (mapv vec))))

#_(lot-seeds 1234)

(defn lot-properties [seed]
  (let [e (elevation seed)]
    {::elevation e
     ::wind :TODO
     ::temperature :todo
     ::moisture (moisture e)
     ::seed (lot-seeds seed)}))
