(ns georgetown.sim.tick
  (:require
    [bloom.commons.uuid :as uuid]
    [com.rpl.specter :as x]
    [dat.api :as dat]
    [taoensso.telemere :as t]
    [georgetown.server.db :as db-api]
    [georgetown.server.events :as events]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.engine :as engine]
    [georgetown.sim.rules :as rules]))

;; ---- world extraction ----

(defn stocks-by-resource [stocks]
  (->> stocks
       (map (fn [stock]
              [(:stock/resource stock) stock]))
       (into {})))

(defn extract-world
  [db island-id]
  (let [island (db-api/q db '[:find (pull ?island [:island/epoch
                                            :island/public-stats
                                            {:island/citizens [* {:citizen/stocks [:stock/id
                                                                                   :stock/resource
                                                                                   :stock/amount]}]}]) .
                       :in $ ?island-id
                       :where
                       [?island :island/id ?island-id]]
                     island-id)
        actors (->> (db-api/q db '[:find [(pull ?actor
                                         [:actor/id
                                          :actor/type
                                          :actor/money-balance
                                          {:user/_actors [:user/id]}
                                          {:actor/loans [:loan/id]}
                                          {:actor/stocks [:stock/id
                                                          :stock/resource
                                                          :stock/amount]}]) ...]
                            :in $ ?island-id
                            :where
                            [?island :island/id ?island-id]
                            [?island :island/actors ?actor]]
                          island-id)
                    (map (fn [actor]
                           [(:actor/id actor)
                            {:actor/type (:actor/type actor)
                             :actor/bot? (and (= :actor.type/oligarch (:actor/type actor))
                                              (empty? (:user/_actors actor)))
                             :actor/loan-count (count (:actor/loans actor))
                             :actor/money-balance (:actor/money-balance actor)
                             :actor/stocks (stocks-by-resource (:actor/stocks actor))}]))
                    (into {}))
        improvements (->> (db-api/q db '[:find (pull ?improvement
                                              [:improvement/id
                                               :improvement/type
                                               {:improvement/offers [:offer/id
                                                                     :offer/type
                                                                     :offer/amount]}
                                               {:improvement/stocks [:stock/id
                                                                     :stock/resource
                                                                     :stock/amount]}])
                                  ?actor-id
                                  :in $ ?island-id
                                  :where
                                  [?island :island/id ?island-id]
                                  [?island :island/lots ?lot]
                                  [?lot :lot/improvement ?improvement]
                                  [?lot :lot/deed ?deed]
                                  [?actor :actor/deeds ?deed]
                                  [?actor :actor/id ?actor-id]]
                                island-id)
                          (map (fn [[improvement actor-id]]
                                 [(:improvement/id improvement)
                                  {:improvement/type (:improvement/type improvement)
                                   :improvement/owner-id actor-id
                                   :improvement/offers (:improvement/offers improvement)
                                   :improvement/stocks (stocks-by-resource (:improvement/stocks improvement))}]))
                          (into {}))
        offers (->> improvements
                    (mapcat (fn [[improvement-id improvement]]
                              (->> (:improvement/offers improvement)
                                   (filter blueprints/offer-active?)
                                   (map (fn [offer]
                                          (assoc offer
                                            :offer/improvement-id improvement-id
                                            :offer/owner-id (:improvement/owner-id improvement)
                                            :offer/category (blueprints/offer-category offer))))))))
        loans (->> (db-api/q db
                     ;; need loan-id so that it doesn't dedupe
                     '[:find [(pull ?loan [* {:actor/_loans
                                              [:actor/id]}]) ...]
                       :in $ ?island-id
                       :where
                       [?island :island/id ?island-id]
                       [?island :island/actors ?actor]
                       [?actor :actor/loans ?loan]]
                     island-id)
                   (map (fn [loan]
                          ;; datascript returns reverse component refs as a vector
                          (let [owner (first (:actor/_loans loan))]
                            (-> loan
                                (dissoc :actor/_loans :db/id)
                                (assoc :loan/owner-id (:actor/id owner)))))))
        deed-rates (db-api/q db
                     ;; need deed-id so that it doesn't dedupe
                     '[:find ?actor-id ?rate ?deed-id
                       :in $ ?island-id
                       :where
                       [?island :island/id ?island-id]
                       [?island :island/actors ?actor]
                       [?actor :actor/id ?actor-id]
                       [?actor :actor/deeds ?deed]
                       [?deed :deed/id ?deed-id]
                       [?deed :deed/rate ?rate]]
                     island-id)
        free-lots (db-api/q db
                    '[:find ?lot-id ?x ?y
                      :in $ ?island-id
                      :where
                      [?island :island/id ?island-id]
                      [?island :island/lots ?lot]
                      [?lot :lot/id ?lot-id]
                      [?lot :lot/x ?x]
                      [?lot :lot/y ?y]
                      [(missing? $ ?lot :lot/deed)]
                      [(missing? $ ?lot :lot/improvement)]]
                    island-id)]
    {:world/epoch (:island/epoch island)
     :world/shift (constants/epoch->shift (:island/epoch island))
     :world/previous-public-stats (:island/public-stats island)
     :world/citizens (->> (:island/citizens island)
                          (map (fn [citizen]
                                 [(:citizen/id citizen)
                                  (update citizen :citizen/stocks stocks-by-resource)]))
                          (into {}))
     :world/actors actors
     :world/initial-actor-balances (->> actors
                                        (map (fn [[actor-id actor]]
                                               [actor-id (:actor/money-balance actor)]))
                                        (into {}))
     :world/improvements improvements
     :world/offers offers
     :world/loans loans
     :world/deed-rates deed-rates
     :world/free-lots (->> free-lots
                           (map (fn [[lot-id x y]]
                                  [lot-id {:lot/x x
                                           :lot/y y}]))
                           (into {}))
     :world/utilizations (->> improvements
                              vals
                              (mapcat :improvement/offers)
                              (map (fn [offer]
                                     [(:offer/id offer) 0.0]))
                              (into {}))}))

;; ---- persistence ----

(defn stock-txs
  [holder-id-attr holder-id stocks-rel stocks]
  (->> stocks
       (keep (fn [[_resource stock]]
               (if (:stock/id stock)
                 [:db/add [:stock/id (:stock/id stock)]
                  :stock/amount (double (:stock/amount stock))]
                 (when (pos? (:stock/amount stock))
                   {holder-id-attr holder-id
                    stocks-rel [(-> stock
                                    (assoc :stock/id (uuid/random))
                                    (update :stock/amount double))]}))))))

(defn traced-rules
  [rules]
  (->> rules
       (map engine/normalize-rule)
       (map (fn [rule]
              (update rule :rule/fn
                      (fn [rule-fn]
                        (fn [inputs]
                          (t/trace! {:id :tick/rule
                                     :data {:rule/id (:rule/id rule)}}
                            (rule-fn inputs)))))))))

(defn tick-txs
  [db island-id world]
  (let [new-epoch (inc (:world/epoch world))]
    (doall
      (concat
        (for [[k v] {;; transit is struggling with bignums(?)
                     ;; for now, just cast all to double
                     :island/public-stats (x/transform
                                            (x/walker number?)
                                            double
                                            (:world/public-stats world))
                     :island/joy (long (:world/joy world))
                     :island/epoch new-epoch}]
          [:db/add [:island/id island-id] k v])
        ;; citizens
        (for [citizen (vals (:world/citizens world))]
          (-> citizen
              (dissoc :citizen/stocks)
              (update :citizen/savings double)))
        (mapcat (fn [[citizen-id citizen]]
                  (stock-txs :citizen/id citizen-id
                             :citizen/stocks (:citizen/stocks citizen)))
                (:world/citizens world))
        ;; actors
        (mapcat (fn [[actor-id actor]]
                  (concat
                    [[:db/add [:actor/id actor-id]
                      :actor/money-balance (long (:actor/money-balance actor))]]
                    (when (= :actor.type/oligarch (:actor/type actor))
                      [[:db/add [:actor/id actor-id]
                        :actor/private-stats
                        {:stats.private/net-cashflow (double
                                                       (- (:actor/money-balance actor)
                                                          (get-in world [:world/initial-actor-balances actor-id] 0)))
                         :stats.private/stabilization-payment (double (get (:world/actor-interest-deltas world) actor-id 0))}]])
                    (stock-txs :actor/id actor-id
                               :actor/stocks (:actor/stocks actor))))
                (:world/actors world))
        ;; improvement stocks
        (mapcat (fn [[improvement-id improvement]]
                  (stock-txs :improvement/id improvement-id
                             :improvement/stocks (:improvement/stocks improvement)))
                (:world/improvements world))
        ;; offer utilization
        (for [[offer-id utilization] (:world/utilizations world)]
          [:db/add [:offer/id offer-id] :offer/utilization utilization])
        ;; events
        ;; (before the :world/txs retractions, so [:actor/id ...] lookup refs still resolve)
        (->> (:world/events world)
             (mapcat (fn [event]
                       (events/event-txs db island-id
                                         (assoc event :event/epoch new-epoch)))))
        (events/prune-event-txs db island-id (- new-epoch constants/event-retention-ticks))
        (:world/txs world)
        ;; births & immigration
        (when (seq (:world/new-citizens world))
          [{:island/id island-id
            :island/citizens (vec (:world/new-citizens world))}])))))

(defn tick!
  [db island-id]
  (t/trace! {:id :tick/tick!
             :data {:island/id island-id}}
    (dat/with-transaction [tx db]
      (let [world (t/trace! {:id :tick/extract-world}
                    (extract-world tx island-id))
            world (t/trace! {:id :tick/run-rules}
                    (engine/run (traced-rules rules/all-rules) world))
            txs (t/trace! {:id :tick/build-txs}
                  (tick-txs tx island-id world))]
        (t/trace! {:id :tick/transact}
          (db-api/transact! tx txs))))))
