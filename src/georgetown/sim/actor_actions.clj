(ns georgetown.sim.actor-actions
  (:require
    [bloom.commons.uuid :as uuid]
    [datascript.core :as d]
    [event.render :as-alias render]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.construction :as construction]
    [georgetown.sim.debt :as debt]
    [georgetown.sim.rules.util.events :as events]
    [georgetown.sim.rules.util.stocks :as stocks]
    [georgetown.sim.types :as types]))

(defn deed-txs
  [{:keys [actor-id lot-id rate epoch]}]
  ;; string tempid: several deeds can be created within one tick transaction
  (let [tempid (str "deed-" lot-id)]
    [{:db/id tempid
      :deed/id (uuid/random)
      :deed/rate rate
      :deed/rate-changed-at epoch}
     [:db/add [:lot/id lot-id] :lot/deed tempid]
     [:db/add [:actor/id actor-id] :actor/deeds tempid]]))

(defn offer-txs
  ;; offer-amounts: {offerable-id amount}
  [improvement-type status offer-amounts]
  ;; offers with vars start without an amount, ie. inactive
  (->> (blueprints/status-offerables improvement-type status)
       (mapv (fn [offerable]
               (let [amount (get offer-amounts (:offerable/id offerable))]
                 (cond-> {:offer/id (uuid/random)
                          :offer/type (:offerable/id offerable)}
                   amount
                   (assoc :offer/amount amount)))))))

(defn improvement-tx
  [{:keys [lot-id improvement-type offer-amounts stocks]}]
  (let [status (if (construction/instant? improvement-type)
                 :improvement.status/active
                 :improvement.status/construction)]
    {:lot/id lot-id
     :lot/improvement
     (cond->
       {:improvement/id (uuid/random)
        :improvement/type improvement-type
        :improvement/status status
        :improvement/offers (offer-txs improvement-type status offer-amounts)}
       (construction/site-status? status)
       (assoc :improvement/progress 0.0)
       (seq stocks)
       (assoc :improvement/stocks stocks))}))

(defn set-offer-amount-tx
  [offer-id amount]
  [:db/add [:offer/id offer-id] :offer/amount amount])

(def improvement-event-verbs
  {:event.type/building " started building "
   :event.type/built " built "
   :event.type/demolishing " started demolishing "
   :event.type/demolished " demolished "})

(defn improvement-event
  "event data; wrap with sim or server events"
  [{:keys [actor-id lot improvement-type event-type]}]
  {:event/type event-type
   :event/render [[::render/actor {:actor-id actor-id}]
                  (improvement-event-verbs event-type)
                  [::render/improvement {:improvement-type improvement-type}]
                  " on " [::render/lot {:lot-id (:lot/id lot)
                                        :lot-x (:lot/x lot)
                                        :lot-y (:lot/y lot)}]]})

(defn build-txs
  [{:keys [actor-id state-actor-id lot-id lot improvement-type offer-amounts]}]
  (let [price (or (:blueprint/price (blueprints/blueprints improvement-type)) 0)]
    (concat
      (when (pos? price)
        (stocks/transfer {:from [:actor/id actor-id]
                          :from-attr :actor/stocks
                          :to [:actor/id state-actor-id]
                          :to-attr :actor/stocks
                          :resource :resource/money
                          :amount price
                          :flow :flow/building}))
      [(improvement-tx {:lot-id lot-id
                        :improvement-type improvement-type
                        :offer-amounts offer-amounts})
       (events/event
         (improvement-event {:actor-id actor-id
                             :lot (assoc lot :lot/id lot-id)
                             :improvement-type improvement-type
                             :event-type (if (construction/instant? improvement-type)
                                           :event.type/built
                                           :event.type/building)}))])))

(defn retract-stocks-txs
  "records the stocks as leaving, then removes them"
  [db improvement flow-key pred]
  (let [stocks (->> (:improvement/stocks (d/entity db improvement))
                    (filter pred))]
    (concat
      (->> stocks
           (remove (fn [stock]
                     (zero? (:stock/amount stock))))
           (map (fn [stock]
                  (stocks/record-for improvement :improvement/stocks (:stock/resource stock) flow-key (- (:stock/amount stock))))))
      (->> stocks
           (map (fn [stock]
                  [:db/retractEntity (:db/id stock)]))))))

(defn set-status-txs
  "replaces the improvement's offers with those of the new status"
  [db improvement status]
  (let [improvement-entity (d/entity db improvement)
        improvement-type (:improvement/type improvement-entity)]
    (concat
      (->> (:improvement/offers improvement-entity)
           (map (fn [offer]
                  [:db/retractEntity (:db/id offer)])))
      [{:db/id (:db/id improvement-entity)
        :improvement/status status
        :improvement/offers (offer-txs improvement-type status {})}]
      (if (construction/site-status? status)
        [[:db/add (:db/id improvement-entity) :improvement/progress 0.0]]
        (when-let [progress (:improvement/progress improvement-entity)]
          [[:db/retract (:db/id improvement-entity) :improvement/progress progress]])))))

(defn owner-event-data
  [db improvement event-type]
  (let [improvement-entity (d/entity db improvement)]
    (improvement-event {:actor-id (:actor/id (stocks/improvement-owner improvement-entity))
                        :lot (:lot/_improvement improvement-entity)
                        :improvement-type (:improvement/type improvement-entity)
                        :event-type event-type})))

(defn owner-event-txs
  [db improvement event-type]
  (events/event-txs db (owner-event-data db improvement event-type)))

(defn complete-construction-txs
  [db improvement]
  (concat
    (retract-stocks-txs db improvement :flow/construction (constantly true))
    (set-status-txs db improvement :improvement.status/active)
    (owner-event-txs db improvement :event.type/built)))

(defn complete-construction
  [improvement]
  [:db.fn/call complete-construction-txs improvement])

(defn site-on-hand
  [improvement-entity]
  (->> (:improvement/stocks improvement-entity)
       (map (fn [stock]
              [(:stock/resource stock) (:stock/amount stock)]))
       (into {})))

(defn demolish-txs
  "instant improvements go at once; others become demolition sites; callers add the event"
  [db improvement]
  (let [improvement-entity (d/entity db improvement)
        improvement-type (:improvement/type improvement-entity)
        status (construction/improvement-status improvement-entity)]
    (cond
      (construction/instant? improvement-type)
      [(stocks/departure (:db/id improvement-entity) :improvement/stocks :flow/demolition)
       [:db/retractEntity (:db/id improvement-entity)]]

      (= :improvement.status/demolition status)
      []

      :else
      (concat
        (retract-stocks-txs db (:db/id improvement-entity) :flow/demolition (constantly true))
        (set-status-txs db (:db/id improvement-entity) :improvement.status/demolition)
        [[:db/add (:db/id improvement-entity) :improvement/salvage
          (construction/salvage {:improvement-type improvement-type
                                 :status status
                                 :progress (:improvement/progress improvement-entity)
                                 :on-hand (site-on-hand improvement-entity)})]
         [:db/add (:db/id improvement-entity) :improvement/demolition-work
          (double (construction/demolition-work {:improvement-type improvement-type
                                                 :status status
                                                 :progress (:improvement/progress improvement-entity)}))]]))))

(defn release-salvage-txs
  "demolition is done: the salvage becomes stocks that logistics moves out"
  [db improvement]
  (let [improvement-entity (d/entity db improvement)]
    (concat
      (->> (:improvement/salvage improvement-entity)
           (map (fn [[resource amount]]
                  (stocks/add (:db/id improvement-entity) :improvement/stocks resource amount :flow/salvage))))
      [[:db/add (:db/id improvement-entity) :improvement/salvage {}]])))

(defn release-salvage
  [improvement]
  [:db.fn/call release-salvage-txs improvement])

(defn finish-demolition-txs
  [db improvement]
  (concat
    (owner-event-txs db improvement :event.type/demolished)
    (retract-stocks-txs db improvement :flow/demolition (constantly true))
    [[:db/retractEntity improvement]]))

(defn finish-demolition
  [improvement]
  [:db.fn/call finish-demolition-txs improvement])

(defn abandon-salvage-txs
  [db improvement]
  (concat
    (retract-stocks-txs db improvement :flow/abandoned
                        (fn [stock]
                          (contains? types/material-resources (:stock/resource stock))))
    [[:db/add improvement :improvement/salvage {}]]))

(defn claim-and-build-txs
  [{:keys [actor-id lot-id epoch] :as build}]
  (concat
    (deed-txs {:actor-id actor-id
               :lot-id lot-id
               :rate 0
               :epoch epoch})
    (build-txs build)))

(defn transfer-deed-txs
  "Replaces the lot's deed with one for the buyer; the rate goes up by 1"
  [{:keys [actor-id lot-id deed-id rate epoch]}]
  (concat
    [[:db/retractEntity [:deed/id deed-id]]]
    (deed-txs {:actor-id actor-id
               :lot-id lot-id
               :rate (inc rate)
               :epoch epoch})))

(defn wild-improvement-type?
  [improvement-type]
  (contains? #{:improvement.type/wilderness
               :improvement.type/shore}
             improvement-type))

(defn clear-wild-txs
  "Wilderness and shore are free, so clearing them has no refund and no event"
  [improvement-id]
  [(stocks/departure [:improvement/id improvement-id] :improvement/stocks :flow/cleared)
   [:db/retractEntity [:improvement/id improvement-id]]])

(defn borrow-txs
  [actor-id loan-count]
  (let [loan (debt/next-potential-loan loan-count)]
    [(stocks/add [:actor/id actor-id] :actor/stocks :resource/money (:loan/amount loan) :flow/loan)
     (stocks/record-for [:actor/id actor-id] :actor/stocks :resource/debt :flow/loan (:loan/amount loan))
     {:actor/id actor-id
      :actor/loans [(assoc loan :loan/id (uuid/random))]}]))
