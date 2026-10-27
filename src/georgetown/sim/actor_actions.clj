(ns georgetown.sim.actor-actions
  (:require
    [bloom.commons.uuid :as uuid]
    [event.render :as-alias render]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.debt :as debt]
    [georgetown.sim.world :as world]))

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
  [{:keys [lot-id improvement-type offer-amounts]}]
  {:lot/id lot-id
   :lot/improvement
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
                     (assoc :offer/amount amount))))))}})

(defn set-offer-amount-tx
  [offer-id amount]
  [:db/add [:offer/id offer-id] :offer/amount amount])

(defn add-txs [world txs]
  (update world :world/txs (fnil into []) txs))

(defn add-events [world events]
  (update world :world/events (fnil into []) events))

(defn claim-and-build
  [world {:keys [actor-id lot-id improvement-type offer-amounts]}]
  (let [price (:blueprint/price (blueprints/blueprints improvement-type))
        lot (get-in world [:world/free-lots lot-id])]
    (-> world
        (update :world/free-lots dissoc lot-id)
        (world/update-actor-money actor-id (- price))
        (world/update-actor-money (world/state-actor-id world) price)
        (add-txs (conj (deed-txs {:actor-id actor-id
                                  :lot-id lot-id
                                  :rate 0
                                  :epoch (:world/epoch world)})
                       (improvement-tx {:lot-id lot-id
                                        :improvement-type improvement-type
                                        :offer-amounts offer-amounts})))
        (add-events [{:event/type :event.type/built
                      :event/source :source/simulation
                      :event/render [[::render/actor {:actor-id actor-id}]
                                     " built "
                                     [::render/improvement {:improvement-type improvement-type}]
                                     " on " [::render/lot {:lot-id lot-id
                                                           :lot-x (:lot/x lot)
                                                           :lot-y (:lot/y lot)}]]}]))))

(defn borrow
  [world actor-id]
  (let [loan (debt/next-potential-loan (get-in world [:world/actors actor-id :actor/loan-count] 0))]
    (-> world
        (world/update-actor-money actor-id (:loan/amount loan))
        (update-in [:world/actors actor-id :actor/loan-count] (fnil inc 0))
        (add-txs [{:actor/id actor-id
                   :actor/loans [(assoc loan :loan/id (uuid/random))]}]))))
