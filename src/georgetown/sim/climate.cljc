(ns georgetown.sim.climate
  (:require
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.time :as time]))

(def days-per-year 365)

;; northern spring equinox
(def start-day-of-year 80)

;; northern summer solstice (172) + 30 days of lag
(def warmest-day-of-year 202)

(def lapse-rate-per-metre (/ 6.5 1000))

(defn day-of-year
  "0-based; epoch 0 is the northern spring equinox"
  [epoch]
  (-> (quot epoch time/ticks-per-day)
      (+ start-day-of-year)
      (mod days-per-year)))

(defn southern? [latitude]
  (neg? latitude))

(defn season [latitude day]
  (let [northern-season (cond
                          (< day 80) :season/winter
                          (< day 172) :season/spring
                          (< day 266) :season/summer
                          (< day 355) :season/autumn
                          :else :season/winter)]
    (if (southern? latitude)
      ({:season/winter :season/summer
        :season/spring :season/autumn
        :season/summer :season/winter
        :season/autumn :season/spring} northern-season)
      northern-season)))

(defn degrees->radians [degrees]
  (* degrees (/ Math/PI 180)))

(defn solar-declination [day]
  (* 23.44 (Math/sin (/ (* 2 Math/PI (+ 284 day))
                        days-per-year))))

(defn sun-hours [latitude day]
  (let [hour-angle-cosine (* -1
                             (Math/tan (degrees->radians latitude))
                             (Math/tan (degrees->radians (solar-declination day))))]
    (* (/ 24 Math/PI)
       (Math/acos (-> hour-angle-cosine
                      (max -1.0)
                      (min 1.0))))))

(defn mean-sea-level-temperature [latitude]
  (- 27 (* 0.4 (Math/abs (double latitude)))))

(defn seasonal-amplitude [latitude]
  (* 0.3 (Math/abs (double latitude))))

(defn sea-level-temperature [latitude day]
  (let [hemisphere-sign (if (southern? latitude) -1 1)]
    (+ (mean-sea-level-temperature latitude)
       (* hemisphere-sign
          (seasonal-amplitude latitude)
          (Math/cos (/ (* 2 Math/PI (- day warmest-day-of-year))
                       days-per-year))))))

(defn elevation->metres
  "elevation is 0..1"
  [elevation]
  (* elevation 4000))

(defn elevation-cooling [elevation]
  (* lapse-rate-per-metre (elevation->metres elevation)))

(defn lot-temperature [latitude day elevation]
  (- (sea-level-temperature latitude day)
     (elevation-cooling elevation)))

(defn lot-mean-temperature [latitude elevation]
  (- (mean-sea-level-temperature latitude)
     (elevation-cooling elevation)))

(defn lot-warmest-temperature [latitude elevation]
  (+ (lot-mean-temperature latitude elevation)
     (seasonal-amplitude latitude)))

(rcf/tests
  "latitude 10 gives a mean sea-level temperature of 23 C"
  (lot-mean-temperature 10 0) := 23.0
  (lot-mean-temperature 10 1) := -3.0

  "equator has ~12 sun hours all year"
  (every? (fn [day]
            (< 11.9 (sun-hours 0 day) 12.1))
          (range days-per-year)) := true

  "50 N: long summer days, short winter days"
  (< 15.5 (sun-hours 50 172) 16.6) := true
  (< 7.5 (sun-hours 50 355) 8.5) := true

  "southern hemisphere flips"
  (< (sun-hours -50 172) 8.5) := true
  (> (sea-level-temperature -40 warmest-day-of-year)
     (sea-level-temperature 40 warmest-day-of-year)) := false
  (season -40 200) := :season/winter

  "new island starts in spring"
  (day-of-year 0) := 80
  (season 10 (day-of-year 0)) := :season/spring
  (day-of-year time/ticks-per-year) := 80)
