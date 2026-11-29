(ns georgetown.sim.actor-actions
  (:require
    [bloom.commons.uuid :as uuid]
    [event.render :as-alias render]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.debt :as debt]
    [georgetown.sim.rules.util.events :as events]
    [georgetown.sim.rules.util.stocks :as stocks]))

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

(defn improvement-tx
  ;; offer-amounts: {offerable-id amount}
  [{:keys [lot-id improvement-type offer-amounts stocks]}]
  {:lot/id lot-id
   :lot/improvement
   (cond->
     {:improvement/id (uuid/random)
      :improvement/type improvement-type
      ;; offers with vars start without an amount, ie. inactive
      :improvement/offers
      (->> (:blueprint/offerables (blueprints/blueprints improvement-type))
           (mapv (fn [offerable]
                   (let [amount (get offer-amounts (:offerable/id offerable))]
                     (cond-> {:offer/id (uuid/random)
                              :offer/type (:offerable/id offerable)}
                       amount
                       (assoc :offer/amount amount))))))}
     (seq stocks)
     (assoc :improvement/stocks stocks))})

(defn set-offer-amount-tx
  [offer-id amount]
  [:db/add [:offer/id offer-id] :offer/amount amount])

(defn build-txs
  [{:keys [actor-id state-actor-id lot-id lot improvement-type offer-amounts]}]
  (let [price (:blueprint/price (blueprints/blueprints improvement-type))]
    (concat
      (stocks/transfer {:from [:actor/id actor-id]
                        :from-attr :actor/stocks
                        :to [:actor/id state-actor-id]
                        :to-attr :actor/stocks
                        :resource :resource/money
                        :amount price
                        :flow :flow/building})
      [(improvement-tx {:lot-id lot-id
                        :improvement-type improvement-type
                        :offer-amounts offer-amounts})
       (events/event {:event/type :event.type/built
                      :event/render [[::render/actor {:actor-id actor-id}]
                                     " built "
                                     [::render/improvement {:improvement-type improvement-type}]
                                     " on " [::render/lot {:lot-id lot-id
                                                           :lot-x (:lot/x lot)
                                                           :lot-y (:lot/y lot)}]]})])))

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
