(ns georgetown.sim.rules.game.actors.oligarch
  (:require
    [datascript.core :as d]
    [georgetown.sim.actor-actions :as actions]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.construction :as construction]
    [georgetown.sim.debt :as debt]
    [georgetown.sim.environment :as environment]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.island :as island]
    [georgetown.sim.rules.util.view :as view]
    [georgetown.sim.time :as time]))

(defn bot-ids [world]
  (->> (view/oligarchs world)
       (keep (fn [[actor-id actor]]
               (when (and (:actor/bot? actor)
                          (not (:actor/bankrupt? actor)))
                 actor-id)))))

(defn rent [clearing-price]
  (Math/round (double clearing-price)))

(tr/defrule oligarch-rents
  "At night, bot oligarchs set house rents to the shelter clearing price"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?market :market/resource :resource/shelter]
  [?market :market/stats ?stats]
  [(get ?stats :clearing-price) ?clearing-price]
  [(rent ?clearing-price) ?rent]
  [?actor :actor/type :actor.type/oligarch]
  [?actor :actor/bot? true]
  [?actor :actor/deeds ?deed]
  [?lot :lot/deed ?deed]
  [?lot :lot/improvement ?improvement]
  [?improvement :improvement/offers ?offer]
  [?offer :offer/type :offer/house.rental]
  [(get-else $ ?offer :offer/amount -1) ?amount]
  [(not= ?rent ?amount)]
  :then
  [:db/add ?offer :offer/amount ?rent])

(def default-wage 10)

(defn job-rate-offer-type?
  [offer-type]
  (->> (:offerable/var (blueprints/offerables offer-type))
       (some (fn [offerable-var]
               (= :var/job-rate (:var/id offerable-var))))))

(defn going-wage
  "median job rate on the island, so bot sites can hire"
  [island-db]
  (let [job-rates (->> (d/q '[:find ?offer ?offer-type ?amount
                              :where
                              [?offer :offer/type ?offer-type]
                              [?offer :offer/amount ?amount]]
                            island-db)
                       (filter (fn [[_offer offer-type _amount]]
                                 (job-rate-offer-type? offer-type)))
                       (map (fn [[_offer _offer-type amount]]
                              amount))
                       sort
                       vec)]
    (if (seq job-rates)
      (max 1 (nth job-rates (quot (count job-rates) 2)))
      default-wage)))

(defn bot-improvements
  "{:actor :improvement :improvement-type :status} per improvement of a bot oligarch"
  [island-db]
  (->> (d/q '[:find ?actor ?actor-id ?improvement ?improvement-type
              :where
              [?actor :actor/bot? true]
              [?actor :actor/type :actor.type/oligarch]
              [?actor :actor/id ?actor-id]
              [?actor :actor/deeds ?deed]
              [?lot :lot/deed ?deed]
              [?lot :lot/improvement ?improvement]
              [?improvement :improvement/type ?improvement-type]]
            island-db)
       (map (fn [[actor actor-id improvement improvement-type]]
              (let [improvement-entity (d/entity island-db improvement)]
                {:actor actor
                 :actor-id actor-id
                 :improvement improvement
                 :improvement-entity improvement-entity
                 :improvement-type improvement-type
                 :status (construction/improvement-status improvement-entity)})))))

(defn material-needs
  "resource -> amount that the improvements' construction sites still lack"
  [improvements]
  (->> improvements
       (filter (fn [improvement]
                 (= :improvement.status/construction (:status improvement))))
       (mapcat (fn [{:keys [improvement-type improvement-entity]}]
                 (let [on-hand (actions/site-on-hand improvement-entity)]
                   (->> (construction/materials-still-needed improvement-type (or (:improvement/progress improvement-entity) 0.0))
                        (map (fn [[resource amount]]
                               [resource (- amount (get on-hand resource 0.0))]))))))
       (reduce (fn [memo [resource amount]]
                 (update memo resource (fnil + 0.0) amount))
               {})
       (filter (fn [[_resource amount]]
                 (pos? amount)))
       (into {})))

(defn desired-offer-amount
  "the job rate a bot sets on one of its offers; nil to leave the offer as is, :none to close it"
  [{:keys [offer-type status improvement-type needs wage]}]
  (let [offerable (blueprints/offerables offer-type)
        producer-resource (some (fn [[resource producer-type]]
                                  (when (= producer-type improvement-type)
                                    resource))
                                blueprints/material-producers)]
    (cond
      (construction/site-status? (blueprints/offerable-status offerable))
      wage

      (and producer-resource
           (= :improvement.status/active status))
      (if (contains? needs producer-resource)
        wage
        :none)

      :else
      nil)))

(defn offer-change
  "[offer amount current], amount nil to close; nil when nothing changes"
  [offer desired]
  (let [current (:offer/amount offer)]
    (cond
      (nil? desired) nil
      (= :none desired) (when (some? current)
                          [(:db/id offer) nil current])
      (not= desired current) [(:db/id offer) desired current])))

(defn bot-offer-changes
  "for bot site and producer jobs"
  [island-db]
  (let [wage (going-wage island-db)]
    (->> (bot-improvements island-db)
         (group-by :actor)
         vals
         (mapcat (fn [improvements]
                   (let [needs (material-needs improvements)]
                     (for [{:keys [improvement-entity improvement-type status]} improvements
                           offer (:improvement/offers improvement-entity)
                           :let [change (offer-change offer
                                                      (desired-offer-amount {:offer-type (:offer/type offer)
                                                                             :status status
                                                                             :improvement-type improvement-type
                                                                             :needs needs
                                                                             :wage wage}))]
                           :when change]
                       change)))))))

(defn offer-amount-txs
  [offer amount current]
  (if (some? amount)
    [[:db/add offer :offer/amount amount]]
    [[:db/retract offer :offer/amount current]]))

(tr/defrule oligarch-wages
  "At night, bot oligarchs hire for their sites, and for their producers while their sites lack materials"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [(bot-offer-changes $) [[?offer ?amount ?current] ...]]
  :then
  (offer-amount-txs ?offer ?amount ?current))

(defn house-profitable?
  [world actor-id clearing-price]
  (let [daily-revenue (* clearing-price
                         (:offerable/capacity (blueprints/offerables :offer/house.rental)))
        daily-loan-payment (-> (get-in world [:world/actors actor-id :actor/loan-count] 0)
                               debt/next-potential-loan
                               :loan/daily-payment-amount)]
    (< daily-loan-payment daily-revenue)))

(defn house-labour-cost
  [wage]
  (* 2 wage (:construction/work (construction/construction :improvement.type/house))))

(defn best-lot-id
  "the candidate lot where the improvement's environment is richest"
  [sites improvement-type lot-ids]
  (let [environment (blueprints/improvement-environment improvement-type)]
    (some->> (seq lot-ids)
             (map (fn [lot-id]
                    [lot-id (if environment
                              (environment/annual-mean-factor environment (sites lot-id))
                              (rand))]))
             (apply max-key second)
             first)))

(defn bot-project
  "{:improvement-type} for what a bot builds next; nil when it builds nothing.
   Supply first: a missing producer of what its sites lack, then a new house once it has no house site."
  [{:keys [world actor-id clearing-price improvements unserved?]}]
  (let [needs (material-needs improvements)
        producing (->> improvements
                       (remove (fn [improvement]
                                 (= :improvement.status/demolition (:status improvement))))
                       (map :improvement-type)
                       set)
        missing-producer (->> (keys needs)
                              sort
                              (map blueprints/material-producers)
                              (remove producing)
                              first)
        house-site? (->> improvements
                         (some (fn [improvement]
                                 (and (= :improvement.type/house (:improvement-type improvement))
                                      (= :improvement.status/construction (:status improvement))))))]
    (cond
      missing-producer
      {:improvement-type missing-producer}

      (and (not house-site?)
           unserved?
           (house-profitable? world actor-id clearing-price))
      {:improvement-type :improvement.type/house})))

;; each bot builds at most once a run, so only the lots taken by earlier bots need tracking
(defn investments
  "{:actor-id :lot-id :improvement-type :wild-lot} per bot oligarch that builds;
   :wild-lot is set when the lot must first be bought from the homesteaders"
  [island-db]
  (let [{:world/keys [shelter-market-stats free-lots wild-lots] :as world}
        (view/world island-db #{:world/shelter-market-stats :world/free-lots :world/wild-lots :world/actors})
        clearing-price (:clearing-price shelter-market-stats)
        candidate-lots (merge free-lots wild-lots)
        improvements-by-actor-id (group-by :actor-id (bot-improvements island-db))
        sites (delay (island/sites island-db))]
    (when clearing-price
      (->> (bot-ids world)
           (reduce (fn [{:keys [lot-ids] :as memo} actor-id]
                     (let [project (bot-project {:world world
                                                 :actor-id actor-id
                                                 :clearing-price clearing-price
                                                 :improvements (improvements-by-actor-id actor-id)
                                                 :unserved? (pos? (or (:unserved-count shelter-market-stats) 0))})
                           improvement-type (:improvement-type project)
                           lot-id (when improvement-type
                                    (best-lot-id @sites
                                                 improvement-type
                                                 (->> lot-ids
                                                      (filter (fn [lot-id]
                                                                (blueprints/placeable? improvement-type (candidate-lots lot-id)))))))]
                       (if lot-id
                         (-> memo
                             (update :lot-ids disj lot-id)
                             (update :investments conj {:actor-id actor-id
                                                        :lot-id lot-id
                                                        :improvement-type improvement-type
                                                        :wild-lot (wild-lots lot-id)}))
                         memo)))
                   {:lot-ids (set (keys candidate-lots))
                    :investments []})
           :investments))))

(defn loan-count [island-db actor-eid]
  (count (:actor/loans (d/entity island-db actor-eid))))

(defn investment-txs
  "Borrows when short of money, then claims (or buys and clears) the lot and starts building"
  [{:keys [actor-id money loan-count lot-id epoch wild-lot improvement-type wage] :as investment}]
  (let [build (-> investment
                  (select-keys [:actor-id :state-actor-id :lot-id :lot :epoch :improvement-type]))
        cost (+ (or (:blueprint/price (blueprints/blueprints improvement-type)) 0)
                (if (= :improvement.type/house improvement-type)
                  (house-labour-cost wage)
                  0))]
    (concat
      (when (< money cost)
        (actions/borrow-txs actor-id loan-count))
      (if wild-lot
        ;; wilderness is free, so the homesteaders get nothing for it
        (concat
          (actions/transfer-deed-txs {:actor-id actor-id
                                      :lot-id lot-id
                                      :deed-id (:wild-lot/deed-id wild-lot)
                                      :rate (:wild-lot/rate wild-lot)
                                      :epoch epoch})
          (actions/clear-wild-txs (:wild-lot/improvement-id wild-lot))
          (actions/build-txs build))
        (actions/claim-and-build-txs build)))))

(tr/defrule oligarch-investment
  "At night, bot oligarchs build producers for what their sites lack, and a house when rent covers the loan payment"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [(investments $) [?investment ...]]
  [(get ?investment :actor-id) ?actor-id]
  [(get ?investment :lot-id) ?lot-id]
  [(get ?investment :improvement-type) ?improvement-type]
  [?actor :actor/id ?actor-id]
  [?actor :actor/stocks ?stock]
  [?stock :stock/resource :resource/money]
  [?stock :stock/amount ?money]
  [(loan-count $ ?actor) ?loan-count]
  [(going-wage $) ?wage]
  [?lot :lot/id ?lot-id]
  [?lot :lot/x ?x]
  [?lot :lot/y ?y]
  [?state :actor/type :actor.type/state]
  [?state :actor/id ?state-id]
  :then
  (investment-txs {:actor-id ?actor-id
                   :money ?money
                   :loan-count ?loan-count
                   :wage ?wage
                   :state-actor-id ?state-id
                   :lot-id ?lot-id
                   :improvement-type ?improvement-type
                   :wild-lot (:wild-lot ?investment)
                   :lot {:lot/x ?x
                         :lot/y ?y}
                   :epoch ?epoch}))
