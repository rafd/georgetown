(ns georgetown.sim.environment
  (:require
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.biome :as biome]
    [georgetown.sim.climate :as climate]))

(defn piecewise-linear
  "points are [x y] with increasing x; flat outside the first and last point"
  [points value]
  (let [[first-x first-y] (first points)
        [last-x last-y] (last points)]
    (cond
      (<= value first-x)
      first-y
      (>= value last-x)
      last-y
      :else
      (->> (partition 2 1 points)
           (some (fn [[[x0 y0] [x1 y1]]]
                   (when (<= x0 value x1)
                     (+ y0 (* (- y1 y0)
                              (/ (- value x0) (- x1 x0)))))))))))

;; terrain

(def neighbour-offsets
  [[-1 0] [1 0] [0 -1] [0 1]])

(defn lots-by-position [lots]
  (->> lots
       (map (fn [lot]
              [[(:lot/x lot) (:lot/y lot)] lot]))
       (into {})))

(defn neighbour-lots [lots-by-position {:lot/keys [x y]}]
  (->> neighbour-offsets
       (keep (fn [[delta-x delta-y]]
               (get lots-by-position [(+ x delta-x) (+ y delta-y)])))))

(defn slope
  "max elevation difference to a neighbour lot (1.0 = 4000 m)"
  [lot neighbour-lots]
  (->> neighbour-lots
       (map (fn [neighbour]
              (Math/abs (double (- (:lot/elevation lot) (:lot/elevation neighbour))))))
       (reduce max 0.0)))

(defn coastal? [neighbour-lots]
  (boolean (some (fn [neighbour]
                   (biome/water? (:lot/elevation neighbour)))
                 neighbour-lots)))

;; site = season-independent properties of a lot

(defn site
  [{:site/keys [latitude lot neighbour-lots]}]
  (let [elevation (:lot/elevation lot)
        moisture (:lot/moisture lot)
        mean-temperature (climate/lot-mean-temperature latitude elevation)]
    {:site/latitude latitude
     :site/elevation elevation
     :site/moisture moisture
     :site/mean-temperature mean-temperature
     :site/water? (biome/water? elevation)
     :site/slope (slope lot neighbour-lots)
     :site/coastal? (coastal? neighbour-lots)}))

;; sites do not change during play (only latitude + lot terrain);
;; opportunity to cache
(defn island-sites
  "lot id -> site"
  [island lots]
  (let [latitude (:island/latitude island)
        by-position (lots-by-position lots)]
    (->> lots
         (map (fn [lot]
                [(:lot/id lot)
                 (site {:site/latitude latitude
                        :site/lot lot
                        :site/neighbour-lots (neighbour-lots by-position lot)})]))
         (into {}))))

;; factors

(defmulti environment-factors
  "returns ordered [[factor-kw value] ...]"
  (fn [environment _site _day]
    environment))

(defn combined-factor [factors]
  (->> factors
       (map second)
       (reduce * 1.0)))

(defn monthly-factors
  "for forecasts; 12 entries of [month factors]"
  [environment site]
  (->> (range 12)
       (map (fn [month]
              (let [mid-month-day (-> (* (+ month 0.5) (/ climate/days-per-year 12))
                                      Math/floor
                                      long)]
                [month (environment-factors environment site mid-month-day)])))))

(defn annual-mean-factor [environment site]
  (let [monthly (->> (monthly-factors environment site)
                     (map (fn [[_month factors]]
                            (combined-factor factors))))]
    (/ (reduce + monthly)
       (count monthly))))

;; crops
;; each factor is at most 1.0, so the best lot gives the full base output

;; soil = what climate gives over a long time (zonal soil)
;; annual mean C -> fertility; cold = frozen / slow humus, hot = fast weathering
(def soil-temperature-curve
  [[1 0.2] [8 0.5] [12 1.0] [20 1.0] [27 0.7]])

;; moisture -> fertility; dry = thin / salty, wet = rain washes nutrients out
(def soil-leaching-curve
  [[0.0 0.7] [0.2 1.0] [0.4 1.0] [1.0 0.6]])

(defn soil-fertility [mean-temperature moisture]
  (* (piecewise-linear soil-temperature-curve mean-temperature)
     (piecewise-linear soil-leaching-curve moisture)))

;; degrees C -> factor
(def crop-temperature-curve
  [[5 0.0] [15 1.0] [27 1.0] [38 0.0]])

;; moisture -> factor; very wet = waterlogged
(def crop-moisture-curve
  [[0.0 0.0] [0.15 1.0] [0.75 1.0] [1.0 0.6]])

;; sun hours -> factor
(def crop-full-sun-hours 13.2)
(def crop-minimum-sun-factor 0.3)

;; slope -> factor; land slope median ~0.1, p90 ~0.28
(def crop-slope-curve
  [[0.05 1.0] [0.4 0.3]])

;; flat land next to water is best; other land gets less
(def alluvial-max-slope 0.05)
(def non-alluvial-factor 0.85)

(defn crop-sun-factor [latitude day]
  (-> (/ (climate/sun-hours latitude day) crop-full-sun-hours)
      (max crop-minimum-sun-factor)
      (min 1.0)))

(defn alluvial-factor [{:site/keys [slope coastal?]}]
  (if (and coastal?
           (<= slope alluvial-max-slope))
    1.0
    non-alluvial-factor))

(defmethod environment-factors :environment/crops
  [_ {:site/keys [latitude elevation moisture mean-temperature slope water?] :as site} day]
  [[:factor/soil (if water?
                   0.0
                   (soil-fertility mean-temperature moisture))]
   [:factor/temperature (piecewise-linear crop-temperature-curve
                                          (climate/lot-temperature latitude day elevation))]
   [:factor/moisture (piecewise-linear crop-moisture-curve moisture)]
   [:factor/sun (crop-sun-factor latitude day)]
   [:factor/slope (piecewise-linear crop-slope-curve slope)]
   [:factor/alluvial (alluvial-factor site)]])

(rcf/tests
  "piecewise-linear"
  (piecewise-linear crop-temperature-curve 0) := 0.0
  (piecewise-linear crop-temperature-curve 10) := 0.5
  (piecewise-linear crop-temperature-curve 20) := 1.0
  (piecewise-linear crop-moisture-curve 2) := 0.6

  "site from neighbours"
  (let [lots [{:lot/id 1 :lot/x 0 :lot/y 0 :lot/elevation 0.0 :lot/moisture 1.0}
              {:lot/id 2 :lot/x 1 :lot/y 0 :lot/elevation 0.01 :lot/moisture 0.3}
              {:lot/id 3 :lot/x 2 :lot/y 0 :lot/elevation 0.04 :lot/moisture 0.3}]
        sites (island-sites {:island/latitude 10.0} lots)]
    [(:site/coastal? (sites 2))
     (:site/coastal? (sites 3))
     (:site/water? (sites 1))
     (alluvial-factor (sites 2))
     (alluvial-factor (sites 3))])
  := [true false true 1.0 non-alluvial-factor]

  "soil: temperate + medium moisture is best"
  (soil-fertility 15 0.3) := 1.0
  (< (soil-fertility 25 0.95) 0.5) := true
  (< (soil-fertility 3 0.5) 0.3) := true

  "temperate medium-moisture land beats hot wet land"
  (let [flat-site (fn [elevation moisture]
                    (let [lot {:lot/elevation elevation
                               :lot/moisture moisture}]
                      (site {:site/latitude 10.0
                             :site/lot lot
                             :site/neighbour-lots [lot lot lot lot]})))]
    (> (annual-mean-factor :environment/crops (flat-site 0.3 0.3))
       (* 1.5 (annual-mean-factor :environment/crops (flat-site 0.01 0.95)))))
  := true

  "factors are at most 1.0"
  (->> (for [latitude [-60 -30 0 30 60]
             moisture [0.0 0.3 1.0]
             elevation [0.01 0.3 0.8]
             day (range 0 365 30)
             :let [lot {:lot/elevation elevation
                        :lot/moisture moisture}]]
         (environment-factors :environment/crops
                              (site {:site/latitude latitude
                                     :site/lot lot
                                     :site/neighbour-lots [lot]})
                              day))
       (mapcat (fn [factors]
                 (map second factors)))
       (every? (fn [value]
                 (<= 0.0 value 1.0))))
  := true)
