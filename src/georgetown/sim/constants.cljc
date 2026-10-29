(ns georgetown.sim.constants
  (:require
    [georgetown.sim.time :as time]))

;; a tick is one shift; 4 ticks per simulated day
(def shift-order
  [:time-shift/morning
   :time-shift/afternoon
   :time-shift/evening
   :time-shift/night])

(defn epoch->shift [epoch]
  (nth shift-order (mod epoch (count shift-order))))

;; cljs has no ratios, use division

(def citizen-food-stock-target 8)
(def hungry-stress-increase 0.05)
(def unhoused-stress-increase 0.10)
(def learn-rate 0.001)
(def stress-amp-base 0.0001)
(def skill-decline-base 0.0001)
(def base-death-chance (/ 1.0 (* 80 time/ticks-per-year)))
(def death-stress-factor 3.0)
(def birth-chance-per-citizen-per-tick (/ 1.0 (* 25 time/ticks-per-year)))
(def citizen-immigration-chance (/ 1 100))
(def max-emigration-chance (/ 1 100))
(def money-supply-target-per-citizen 0)
(def citizens-dividend-rate 0.005)
(def event-retention-ticks (* 2 time/ticks-per-year))

;; shift-allocation joy weights
(def joy-weight-security 5.0)
(def joy-weight-activity 0.25)
(def joy-weight-self-improvement 1.0)
(def joy-weight-stress 2.0)
;; days of savings at which the security term reaches half its maximum;
;; low, so that one shift's wage matters to a citizen with no savings
(def security-halfway-days 3.0)
;; citizens with fewer days of savings than this count as job seekers (stats only)
(def job-seeker-days 30.0)

;; allocation solver stops at whichever comes first
(def allocation-max-solve-seconds 1.0)
(def allocation-relative-gap-limit 0.05)
