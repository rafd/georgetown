(ns georgetown.sim.rules.game.shelter-market
  (:require
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.market :as m]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.view :as view]))

(defn housing-tenders
  [world]
  (->> (:world/offers world)
       (filter blueprints/shelter-offer?)
       (map (fn [offer]
              (let [capacity (or (:offerable/capacity (blueprints/offerables (:offer/type offer)))
                                 0)
                    ;; var-less shelter (homesteads) is free
                    rent (or (:offer/amount offer) 0)]
                {:tender/offer-id (:offer/id offer)
                 :tender/actor-id (:offer/owner-id offer)
                 :tender/improvement-id (:offer/improvement-id offer)
                 :tender/unit-price rent
                 :tender/supply [:resource/shelter capacity]
                 :tender/demand [:resource/money (* capacity rent)]})))))

(defn shelter-market-stats
  [db]
  (let [world (view/world db #{:world/citizens :world/offers})
        citizens (vals (:world/citizens world))
        {:keys [clearing-price buyers available-supply]}
        (m/clear-market :resource/shelter citizens (housing-tenders world) (constantly 1))]
    {:demand (count citizens)
     :affordable-demand (count buyers)
     :available-supply available-supply
     :clearing-price clearing-price}))

;; shelter is rented once a day; day shifts keep last night's stats
(tr/defrule shelter-market
  "At night, housing offers set the shelter clearing price; allocation decides who rents"
  :what
  [?island :island/epoch ?epoch]
  [(constants/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?market :market/resource :resource/shelter]
  [(shelter-market-stats $) ?stats]
  :then
  [:db/add ?market :market/stats ?stats])
