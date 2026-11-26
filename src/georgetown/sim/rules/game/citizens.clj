(ns georgetown.sim.rules.game.citizens
  (:require
    [event.render :as-alias render]
    [georgetown.sim.citizen :as citizen]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.events :as events]
    [georgetown.sim.rules.util.stocks :as stocks]
    [georgetown.sim.time :as time]
    [georgetown.sim.util.math :as math]))

(defn amped-stress [age-ticks stress]
  (let [age-factor (+ 0.5 (/ (time/ticks->years age-ticks) 100))]
    (math/clamp01 (+ stress (* constants/stress-amp-base age-factor (+ 0.5 stress))))))

(defn declined-skill
  [level age-ticks physical-stress mental-stress]
  (let [decline-factor (* constants/skill-decline-base
                          (+ 0.5 (/ (time/ticks->years age-ticks) 100))
                          (+ 0.5 (citizen/mean-stress {:citizen/physical-stress (amped-stress age-ticks physical-stress)
                                                       :citizen/mental-stress (amped-stress age-ticks mental-stress)})))]
    (math/clamp01 (* level (- 1 decline-factor)))))

(tr/defrule citizen-maintenance
  "Citizens age, accumulate stress, and lose unused skills"
  :what
  [?citizen :citizen/age-ticks ?age-ticks]
  [?citizen :citizen/residency-ticks ?residency-ticks]
  [?citizen :citizen/physical-stress ?physical-stress]
  [?citizen :citizen/mental-stress ?mental-stress]
  [?citizen :citizen/skill.intellect ?intellect]
  [?citizen :citizen/skill.fitness ?fitness]
  [?citizen :citizen/skill.social ?social]
  :then
  {:db/id ?citizen
   :citizen/age-ticks (inc ?age-ticks)
   :citizen/residency-ticks (inc ?residency-ticks)
   :citizen/physical-stress (amped-stress (inc ?age-ticks) ?physical-stress)
   :citizen/mental-stress (amped-stress (inc ?age-ticks) ?mental-stress)
   :citizen/skill.intellect (declined-skill ?intellect (inc ?age-ticks) ?physical-stress ?mental-stress)
   :citizen/skill.fitness (declined-skill ?fitness (inc ?age-ticks) ?physical-stress ?mental-stress)
   :citizen/skill.social (declined-skill ?social (inc ?age-ticks) ?physical-stress ?mental-stress)})

(defn death-chance [citizen]
  (* constants/base-death-chance
     (+ 1 (* constants/death-stress-factor (citizen/mean-stress citizen)))
     (Math/pow (/ (+ (citizen/age-in-years citizen) 1) 40) 2)))

(defn dies? [age-ticks physical-stress mental-stress]
  (< (rand) (death-chance {:citizen/age-ticks age-ticks
                           :citizen/physical-stress physical-stress
                           :citizen/mental-stress mental-stress})))

(tr/defrule deaths
  "Citizens may die, by age and stress"
  :what
  [?citizen :citizen/id ?citizen-id]
  [?citizen :citizen/name ?name]
  [?citizen :citizen/age-ticks ?age-ticks]
  [?citizen :citizen/physical-stress ?physical-stress]
  [?citizen :citizen/mental-stress ?mental-stress]
  [(dies? ?age-ticks ?physical-stress ?mental-stress)]
  :then
  (stocks/departure ?citizen :citizen/stocks :flow/death)
  [:db/retractEntity ?citizen]
  (events/event
    {:event/type :event.type/citizen-died
     :event/render [[::render/citizen {:citizen-id ?citizen-id
                                       :citizen-name ?name}]
                    " died at age " (int (time/ticks->years ?age-ticks))]}))

(defn emigration-chance
  "Citizens who feel very stressed are likely to leave the island."
  [citizen]
  (* constants/max-emigration-chance
     (Math/pow (citizen/perceived-stress citizen) 4)))

(defn emigrates? [physical-stress mental-stress physical-preference mental-preference]
  (< (rand) (emigration-chance {:citizen/physical-stress physical-stress
                                :citizen/mental-stress mental-stress
                                :citizen/preference.physical-stress physical-preference
                                :citizen/preference.mental-stress mental-preference})))

(tr/defrule emigration
  "Very stressed citizens may leave the island"
  :what
  [?citizen :citizen/id ?citizen-id]
  [?citizen :citizen/name ?name]
  [?citizen :citizen/residency-ticks ?residency-ticks]
  [?citizen :citizen/physical-stress ?physical-stress]
  [?citizen :citizen/mental-stress ?mental-stress]
  [?citizen :citizen/preference.physical-stress ?physical-preference]
  [?citizen :citizen/preference.mental-stress ?mental-preference]
  [(emigrates? ?physical-stress ?mental-stress ?physical-preference ?mental-preference)]
  :then
  (stocks/departure ?citizen :citizen/stocks :flow/emigration)
  [:db/retractEntity ?citizen]
  (events/event
    {:event/type :event.type/citizen-emigrated
     :event/render [[::render/citizen {:citizen-id ?citizen-id
                                       :citizen-name ?name}]
                    " emigrated after " (int (time/ticks->years ?residency-ticks))
                    " years on the island"]}))
