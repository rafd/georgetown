(ns georgetown.sim.citizen
  (:require
    [dat.uuid :as uuid]
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.environment :as environment]
    [georgetown.sim.schema :as schema]
    [georgetown.sim.time :as time]
    [georgetown.sim.util.math :as math]))

(defn random [generator-k]
  (assoc (->> schema/schema
              :entity/citizen
              (map (fn [[k v]]
                     (when-let [g (get v generator-k)]
                       [k (g)])))
              (into {}))
         :citizen/id (uuid/random)))

;; money and food read stocks keyed by resource, as in world snapshots
(defn money [citizen]
  (get-in citizen [:citizen/stocks :resource/money :stock/amount] 0.0))

(defn food [citizen]
  (get-in citizen [:citizen/stocks :resource/food :stock/amount] 0.0))

(defn age-in-years [citizen]
  (time/ticks->years (:citizen/age-ticks citizen)))

(defn residency-in-years [citizen]
  (time/ticks->years (:citizen/residency-ticks citizen)))

(defn mean-stress [citizen]
  (/ (+ (:citizen/physical-stress citizen)
        (:citizen/mental-stress citizen))
     2))

(defn perceived-stress-type
  "0..1, rises with stress up to stress 1 (no early saturation).
  Low tolerance: concave, reaches 1. High tolerance: convex, reaches 2 * (1 - preference)."
  [preference stress]
  (let [intolerance (* 2 (- 1 preference))]
    (* (min 1.0 intolerance)
       (- 1 (Math/pow (- 1 stress) intolerance)))))

(defn perceived-stress
  "Mean stress, scaled by how much each stress type bothers the citizen.
  Equals mean-stress when both preferences are at the 0.5 default."
  [citizen]
  (->> {:citizen/physical-stress :citizen/preference.physical-stress
        :citizen/mental-stress :citizen/preference.mental-stress}
       (map (fn [[stress-key preference-key]]
              (perceived-stress-type (get citizen preference-key)
                                     (get citizen stress-key))))
       (reduce + 0.0)
       (* 0.5)))

#_(perceived-stress-type 0.2 0.7)

(defn stress-citizen [citizen amount]
  (-> citizen
      (update :citizen/physical-stress (fn [stress] (math/clamp01 (+ stress amount))))
      (update :citizen/mental-stress (fn [stress] (math/clamp01 (+ stress amount))))))

#_(random ::schema/generator-immigrant)
#_(random ::schema/generator-baby)

(defn travel-stress
  [from-lot to-lot]
  (* constants/travel-stress-per-squared-lot
     (environment/lot-distance-squared from-lot to-lot)))

#_(rcf/enable!)

(rcf/tests
  "perceived-stress"
  (let [close? (fn [a b]
                 (< (abs (- a b)) 1e-9))
        levels (->> (range 11)
                    (map (fn [step]
                           (/ step 10.0))))]

    "default preference perceives stress as is"
    (->> levels
         (every? (fn [stress]
                   (close? stress (perceived-stress-type 0.5 stress)))))
    := true
    (close? 0.3 (perceived-stress {:citizen/physical-stress 0.2
                                   :citizen/mental-stress 0.4
                                   :citizen/preference.physical-stress 0.5
                                   :citizen/preference.mental-stress 0.5}))
    := true

    "low tolerance does not saturate before stress 1"
    (< (perceived-stress-type 0.2 0.7)
       (perceived-stress-type 0.2 0.9)
       (perceived-stress-type 0.2 1.0))
    := true

    "high tolerance has no cliff at stress 1"
    (close? 0.4 (perceived-stress-type 0.8 1.0)) := true

    "full tolerance ignores stress"
    (perceived-stress-type 1.0 1.0) := 0.0

    "within 0..1, rises with stress, falls with tolerance"
    (->> (for [preference levels
               stress levels]
           (let [perceived (perceived-stress-type preference stress)]
             (and (<= 0.0 perceived 1.0)
                  (<= perceived (perceived-stress-type preference (min 1.0 (+ stress 0.1))))
                  (<= (perceived-stress-type (min 1.0 (+ preference 0.1)) stress) perceived))))
         (every? true?))
    := true))
