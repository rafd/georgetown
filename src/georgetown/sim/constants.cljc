(ns georgetown.sim.constants
  (:require
    [georgetown.sim.time :as time]))

;; cljs has no ratios, use division

;; citizens eat 1 food per tick
(def citizen-food-stock-target (* 7 time/ticks-per-day))
;; fraction of citizen food that spoils each tick
(def citizen-food-decay 0.002)
(def hungry-stress-increase 0.05)
(def unhoused-stress-increase 0.10)
;; physical stress per squared straight-line lot distance travelled to an offer
;; (5 lots -> 0.075, 10 lots -> 0.3)
(def travel-stress-per-squared-lot 0.003)
(def learn-rate 0.001)
(def stress-amp-base 0.0001)
(def skill-decline-base 0.0001)
(def base-death-chance (/ 1.0 (* 80 time/ticks-per-year)))
(def death-stress-factor 3.0)
(def birth-chance-per-citizen-per-tick (/ 1.0 (* 25 time/ticks-per-year)))
(def citizen-immigration-chance (/ 1 100))
(def max-emigration-chance (/ 1 100))
(def citizens-dividend-rate 0.005)
(def event-retention-ticks (* 2 time/ticks-per-year))

;; shift-allocation joy weights
(def joy-weight-security 2.0)
(def joy-weight-activity 0.25)
(def joy-weight-self-improvement 1.0)
(def joy-weight-stress 2.0)
;; citizens with fewer days of savings than this count as job seekers (stats only)
(def job-seeker-days 30.0)

;; allocation solver stops at whichever comes first
(def allocation-max-solve-seconds 1.0)
(def allocation-relative-gap-limit 0.05)
