(ns georgetown.sim.time
  (:require
    [hyperfiddle.rcf :as rcf]))

;; an epoch counts ticks; a tick is one shift
(def shift-order
  [:time-shift/morning
   :time-shift/afternoon
   :time-shift/evening
   :time-shift/night])

(def ticks-per-day (count shift-order))

;; no leap years
(def days-per-year 365)

(def ticks-per-year (* days-per-year ticks-per-day))

(def month-lengths [31 28 31 30 31 30 31 31 30 31 30 31])

(def month-start-days
  "0-based day of year on which each month starts"
  (->> month-lengths
       (reductions + 0)
       butlast
       vec))

;; epoch 0 is September 2, 1839 (Henry George's birthday)
(def start-year 1839)
(def start-day-of-year (+ (month-start-days 8) 1))

(defn ticks->years [ticks]
  (/ ticks ticks-per-year))

(defn epoch->shift [epoch]
  (nth shift-order (mod epoch ticks-per-day)))

(defn epoch->day
  "days since epoch 0"
  [epoch]
  (quot epoch ticks-per-day))

(defn epoch->day-of-year
  "0-based; 0 is January 1"
  [epoch]
  (-> (epoch->day epoch)
      (+ start-day-of-year)
      (mod days-per-year)))

(defn epoch->year [epoch]
  (+ start-year
     (quot (+ (epoch->day epoch) start-day-of-year)
           days-per-year)))

(defn day-of-year->month
  "0-based; 0 is January"
  [day-of-year]
  (->> month-start-days
       (take-while (fn [start-day]
                     (<= start-day day-of-year)))
       count
       dec))

(defn mid-month-day-of-year [month]
  (+ (month-start-days month)
     (quot (month-lengths month) 2)))

(defn epoch->date [epoch]
  (let [day-of-year (epoch->day-of-year epoch)
        month (day-of-year->month day-of-year)]
    {:date/year (epoch->year epoch)
     :date/month (inc month)
     :date/day (inc (- day-of-year (month-start-days month)))}))

(defn zero-pad [number]
  (if (< number 10)
    (str "0" number)
    (str number)))

(defn format-date
  "YYYY-MM-DD"
  [epoch]
  (let [{:date/keys [year month day]} (epoch->date epoch)]
    (str year "-" (zero-pad month) "-" (zero-pad day))))

;; docs.lot.change-rate - deed rate cannot be lowered (nor lot abandoned) for 1 year
(defn deed-rate-lock [rate-changed-at current-epoch]
  (let [expiry (+ rate-changed-at ticks-per-year)]
    {:locked? (< current-epoch expiry)
     :days-remaining (long (Math/ceil (/ (- expiry current-epoch) ticks-per-day)))}))

(rcf/tests
  "epoch 0 is Henry George's birthday"
  (format-date 0) := "1839-09-02"
  (epoch->shift 0) := :time-shift/morning
  (epoch->shift 3) := :time-shift/night

  "year rolls over on January 1"
  (format-date (* ticks-per-day (- days-per-year start-day-of-year))) := "1840-01-01"
  (format-date (dec (* ticks-per-day (- days-per-year start-day-of-year)))) := "1839-12-31"
  (format-date ticks-per-year) := "1840-09-02"

  "months"
  (day-of-year->month 0) := 0
  (day-of-year->month 31) := 1
  (day-of-year->month 364) := 11
  (mid-month-day-of-year 0) := 15)
