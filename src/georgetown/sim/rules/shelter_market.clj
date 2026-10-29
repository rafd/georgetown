(ns georgetown.sim.rules.shelter-market
  (:require
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.market :as m]))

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

(defn shelter-market
  {:rule/description "At night, housing offers set the shelter clearing price; allocation decides who rents"
   :rule/inputs #{:world/shift :world/offers :world/citizens :world/previous-public-stats}
   :rule/outputs #{:world/shelter-market-stats}}
  [{:world/keys [shift citizens previous-public-stats] :as world}]
  {:world/shelter-market-stats
   (if (= :time-shift/night shift)
     (let [citizens (vals citizens)
           {:keys [clearing-price buyers available-supply]}
           (m/clear-market :resource/shelter citizens (housing-tenders world) (constantly 1))]
       {:demand (count citizens)
        :affordable-demand (count buyers)
        :available-supply available-supply
        :clearing-price clearing-price})
     ;; shelter is rented once a day, so day shifts report last night
     (get-in previous-public-stats [:sim.out/resources :resource/shelter]))})

(def rules
  [#'shelter-market])
