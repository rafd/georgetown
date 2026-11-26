(ns georgetown.sim.api
  (:require
    [bloom.commons.uuid :as uuid]
    [event.render :as-alias render]
    [georgetown.server.db :as db]
    [georgetown.server.events :as events]
    [georgetown.server.state :as s]
    [georgetown.sim.actor-actions :as actions]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.debt :as debt]
    [georgetown.sim.stock :as stock]
    [georgetown.sim.time :as time]))

(def queries
  [
   {:id :query/islands
    :params {:user-id :any}
    :return
    (fn [_]
      (s/all-of-type (db/db) :island/id
                     '[:island/id
                       :island/latitude
                       {:island/lots [:lot/x
                                      :lot/y
                                      :lot/elevation
                                      :lot/moisture]}
                       {:island/actors [:actor/id
                                        :actor/bankrupt?
                                        {:user/_actors [:user/id]}]}]))}
   {:id :command/create-island!
    :params [:map
             [:user-id {:optional true} [:maybe :uuid]]]
    :effect
    (fn [_]
      (s/create-island! (db/db)))}])

(def commands
  (->> [
   {:id :command/immigrate!
    :params {:user-id :user/id
             :island-id :island/id}
    :conditions
    (fn [{:keys [tx user-id island-id]}]
      [[#(s/exists? tx :user/id user-id)]
       [#(s/exists? tx :island/id island-id)]
       [#(nil? (s/->actor-id tx user-id [:island/id island-id]))]])
    :effect
    (fn [{:keys [tx user-id island-id]}]
      (let [actor-id (uuid/random)]
        (db/transact! tx
          (concat
            [{:db/id -1
              :actor/id actor-id
              :actor/type :actor.type/oligarch
              :actor/stocks [(stock/money-stock 0)]}
             [:db/add [:island/id island-id]
              :island/actors -1]
             [:db/add [:user/id user-id]
              :user/actors -1]]
            (events/event-txs tx island-id
                              {:event/type :event.type/actor-joined
                               :event/render [[::render/actor {:actor-id actor-id}]
                                              " joined the island"]})))))}

   {:id :command/buy-lot!
    :params {:user-id :user/id
             :lot-id :lot/id}
    :conditions
    (fn [{:keys [tx user-id lot-id]}]
      [[#(s/exists? tx :user/id user-id)]
       [#(s/exists? tx :lot/id lot-id)]
       [#(s/->actor-id tx user-id [:lot/id lot-id])] ;; is actor on this island
       [#(not (s/owns? tx user-id [:lot/id lot-id]))]]
      ;; TODO check if can afford - s/money-txs :withdraw will throw, so not urgent
      )
    :effect
    (fn [{:keys [tx user-id lot-id]}]
      (let [actor-id (s/->actor-id tx user-id [:lot/id lot-id])
            lot (s/by-id tx [:lot/id lot-id]
                         [:lot/x
                          :lot/y
                          {:lot/improvement [:improvement/type]}
                          {:lot/deed
                           [:deed/id
                            :deed/rate
                            {:actor/_deeds [:actor/id]}]}])
            current-epoch (s/qget tx [:lot/id lot-id]
                                  [:island/_lots :island/epoch])
            island-id (s/qget tx [:lot/id lot-id]
                              [:island/_lots :island/id])
            deed (:lot/deed lot)
            ;; datascript returns reverse component refs as a vector
            previous-owner-id (:actor/id (first (:actor/_deeds deed)))
            purchase-event-txs
            (events/event-txs tx island-id
                              {:event/type :event.type/lot-purchased
                               ;; into, not concat: the stored value must be a vector
                               :event/render (cond-> [[::render/actor {:actor-id actor-id}]
                                                      " bought "
                                                      [::render/lot {:lot-id lot-id
                                                                     :lot-x (:lot/x lot)
                                                                     :lot-y (:lot/y lot)}]]
                                               deed
                                               (into [" from "
                                                      [::render/actor
                                                       {:actor-id previous-owner-id}]]))})]
        (if deed
          (let [refund-amount (or (:blueprint/price (blueprints/blueprints (:improvement/type (:lot/improvement lot))))
                                  0)]
            (db/transact! tx
              (concat
                (s/money-txs tx
                  [;; refund previous owner
                   [:deposit previous-owner-id refund-amount :flow/lot-purchase]
                   ;; charge new owner
                   [:withdraw actor-id refund-amount :flow/lot-purchase]])
                ;; remove previous deed
                [[:db/retractEntity [:deed/id (:deed/id deed)]]]
                (actions/deed-txs {:actor-id actor-id
                                   :lot-id lot-id
                                   :rate (inc (:deed/rate deed))
                                   :epoch current-epoch})
                purchase-event-txs)))
          (db/transact! tx
            (concat
              (actions/deed-txs {:actor-id actor-id
                                 :lot-id lot-id
                                 :rate 0
                                 :epoch current-epoch})
              purchase-event-txs)))))}

   {:id :command/change-rate!
    :params {:user-id :user/id
             :deed-id :deed/id
             :rate :deed/rate}
    :conditions
    (fn [{:keys [tx user-id deed-id rate]}]
      [[#(s/exists? tx :user/id user-id)]
       [#(s/exists? tx :deed/id deed-id)]
       [#(s/owns? tx user-id [:deed/id deed-id])]
       [;; docs.lot.change-rate - when changing the tax rate, it cannot be lowered for 1 year
        #(let [{current-rate :deed/rate
                changed-at :deed/rate-changed-at}
               (s/by-id tx [:deed/id deed-id]
                        [:deed/rate
                         :deed/rate-changed-at])]
           (or (< current-rate rate)
               (let [current-epoch (s/qget tx [:deed/id deed-id]
                                           [:lot/_deed
                                            :island/_lots
                                            :island/epoch])]
                 (not (:locked? (time/deed-rate-lock changed-at current-epoch))))))]])
    :effect
    (fn [{:keys [tx deed-id rate]}]
      (db/transact! tx
        [{:deed/id deed-id
          :deed/rate rate
          :deed/rate-changed-at (s/qget tx [:deed/id deed-id] [:lot/_deed :island/_lots :island/epoch])}]))}

   ;; docs.lot.abandon - a lot can be abandoned
   {:id :command/abandon!
    :params {:user-id :user/id
             :deed-id :deed/id}
    :conditions
    (fn [{:keys [tx user-id deed-id]}]
      [[#(s/exists? tx :user/id user-id)]
       [#(s/exists? tx :deed/id deed-id)]
       [#(s/owns? tx user-id [:deed/id deed-id])]
       [;; docs.lot.abandon - a lot cannot be abandoned if there is still an improvement on it
        #(nil? (s/qget tx [:deed/id deed-id] [:lot/_deed :lot/improvement]))]
       [;; docs.lot.abandon - a lot cannot be abandoned if the rate has been changed within the last year
        #(let [changed-at (s/qget tx [:deed/id deed-id] [:deed/rate-changed-at])
               current-epoch (s/qget tx [:deed/id deed-id] [:lot/_deed :island/_lots :island/epoch])]
           (not (:locked? (time/deed-rate-lock changed-at current-epoch))))]])
    :effect
    (fn [{:keys [tx deed-id]}]
      (let [island-id (s/qget tx [:deed/id deed-id]
                              [:lot/_deed :island/_lots :island/id])
            lot-id (s/qget tx [:deed/id deed-id] [:lot/_deed :lot/id])
            lot-x (s/qget tx [:deed/id deed-id] [:lot/_deed :lot/x])
            lot-y (s/qget tx [:deed/id deed-id] [:lot/_deed :lot/y])]
        (db/transact! tx
          (concat
            [[:db/retractEntity [:deed/id deed-id]]]
            (events/event-txs tx island-id
                              {:event/type :event.type/lot-abandoned
                               :event/render [[::render/lot {:lot-id lot-id
                                                             :lot-x lot-x
                                                             :lot-y lot-y}]
                                              " was abandoned"]})))))}

   {:id :command/build!
    :params {:user-id :user/id
             :lot-id :lot/id
             :improvement-type :improvement/type}
    :conditions
    (fn [{:keys [tx user-id lot-id improvement-type]}]
      [[#(s/exists? tx :user/id user-id)]
       [#(s/exists? tx :lot/id lot-id)]
       [#(contains? blueprints/blueprints improvement-type)]
       [#(:blueprint/user-buildable? (blueprints/blueprints improvement-type))]
       [#(s/owns? tx user-id [:lot/id lot-id])]
       [#(nil? (:lot/improvement (s/by-id tx [:lot/id lot-id] [:lot/improvement])))]
       [#(blueprints/placeable? improvement-type (s/by-id tx [:lot/id lot-id] [:lot/elevation]))]
       [#(s/can-afford? tx (s/->actor-id tx user-id [:lot/id lot-id])
                        (:blueprint/price (blueprints/blueprints improvement-type)))]])
    :effect
    (fn [{:keys [tx user-id lot-id improvement-type]}]
      (let [blueprint (blueprints/blueprints improvement-type)
            amount (:blueprint/price blueprint)
            island-id (s/qget tx [:lot/id lot-id] [:island/_lots :island/id])
            actor-id (s/->actor-id tx user-id [:lot/id lot-id])
            lot (s/by-id tx [:lot/id lot-id] [:lot/x :lot/y])]
        (db/transact! tx
          (concat
            [(actions/improvement-tx {:lot-id lot-id
                                      :improvement-type improvement-type})]
            (s/money-txs tx
              [[:deposit (s/state-actor-id tx island-id) amount :flow/building]
               [:withdraw actor-id amount :flow/building]])
            (events/event-txs tx island-id
                              {:event/type :event.type/built
                               :event/render [[::render/actor {:actor-id actor-id}]
                                              " built "
                                              [::render/improvement {:improvement-type improvement-type}]
                                              " on " [::render/lot {:lot-id lot-id
                                                                    :lot-x (:lot/x lot)
                                                                    :lot-y (:lot/y lot)}]]})))))}

   {:id :command/demolish!
    :params {:user-id :user/id
             :improvement-id :improvement/id}
    :conditions
    (fn [{:keys [tx user-id improvement-id]}]
        [[#(s/exists? tx :user/id user-id)]
         [#(s/exists? tx :improvement/id improvement-id)]
         [#(s/owns? tx user-id [:improvement/id improvement-id])]])
    :effect
    (fn [{:keys [tx user-id improvement-id]}]
      (let [improvement (s/by-id tx [:improvement/id improvement-id] [:improvement/type])
            island-id (s/qget tx [:improvement/id improvement-id]
                              [:lot/_improvement :island/_lots :island/id])
            lot-id (s/qget tx [:improvement/id improvement-id] [:lot/_improvement :lot/id])
            lot-x (s/qget tx [:improvement/id improvement-id] [:lot/_improvement :lot/x])
            lot-y (s/qget tx [:improvement/id improvement-id] [:lot/_improvement :lot/y])
            ;; get back only half
            amount (/ (:blueprint/price (blueprints/blueprints (:improvement/type improvement)))
                      2)]
        (db/transact! tx
          (concat
            (s/money-txs tx
              [[:deposit (s/state-actor-id tx island-id) (- amount) :flow/demolition]
               [:deposit (s/->actor-id tx user-id [:improvement/id improvement-id])
                amount
                :flow/demolition]])
            [[:db/retractEntity [:improvement/id improvement-id]]]
            (events/event-txs tx island-id
                              {:event/type :event.type/demolished
                               :event/render [[::render/improvement
                                               {:improvement-type (:improvement/type improvement)}]
                                              " on " [::render/lot {:lot-id lot-id
                                                                    :lot-x lot-x
                                                                    :lot-y lot-y}]
                                              " was demolished"]})))))}

   {:id :command/set-offer!
    :params {:user-id :user/id
             :improvement-id :improvement/id
             :offer-type :offer/type
             :offer-amount :offer/amount}
    :conditions
    (fn [{:keys [tx user-id improvement-id offer-type]}]
      [[#(s/exists? tx :user/id user-id)]
       [#(s/exists? tx :improvement/id improvement-id)]
       [#(s/owns? tx user-id [:improvement/id improvement-id])]
       ;; offer-type is allowed for this improvement
       [#(->> (blueprints/blueprints (:improvement/type
                                   (s/by-id tx [:improvement/id improvement-id]
                                            [:improvement/type])))
              :blueprint/offerables
              (some (fn [offerable]
                        (= (:offerable/id offerable) offer-type))))]])
    :effect
    (fn [{:keys [tx improvement-id offer-type offer-amount]}]
      (let [?existing-offer-id (->> (s/by-id tx [:improvement/id improvement-id]
                                             [{:improvement/offers
                                               [:offer/id :offer/type]}])
                                    :improvement/offers
                                    (filter (fn [offer]
                                              (= offer-type (:offer/type offer))))
                                    first
                                    :offer/id)]
        (db/transact! tx
          [{:improvement/id improvement-id
            :improvement/offers
            [{:offer/id (or ?existing-offer-id (uuid/random))
              :offer/type offer-type
              :offer/amount offer-amount}]}])))}

   {:id :command/borrow-loan!
    :params {:user-id :user/id
             :actor-id :actor/id}
    :conditions
    (fn [{:keys [tx user-id actor-id]}]
      [[#(s/exists? tx :user/id user-id)]
       [#(s/exists? tx :actor/id actor-id)]
       [#(s/owns? tx user-id [:actor/id actor-id])]])
    :effect
    (fn [{:keys [tx actor-id]}]
      (let [loan-count (->> (s/by-id tx [:actor/id actor-id]
                                     [:actor/loans])
                            :actor/loans
                            count)
            loan (debt/next-potential-loan loan-count)
            island-id (s/qget tx [:actor/id actor-id]
                              [:island/_actors :island/id])]
        (db/transact! tx
          (concat
            (s/money-txs tx
              [[:deposit actor-id (:loan/amount loan) :flow/loan]
               [:debt actor-id (:loan/amount loan) :flow/loan]])
            [{:actor/id actor-id
              :actor/loans
              [(assoc loan
                 :loan/id (uuid/random))]}]
            (events/event-txs tx island-id
                              {:event/type :event.type/loan-borrowed
                               :event/visibility :visibility/limited
                               :event/visibility-actor-ids #{actor-id}
                               :event/render ["You borrowed " [::render/money {:amount (:loan/amount loan)}]
                                              " from the bank"]})))))}

   {:id :command/set-loan-daily-payment-amount!
    :params {:user-id :user/id
             :loan-id :loan/id
             :daily-payment-amount :loan/daily-payment-amount}
    :conditions
    (fn [{:keys [tx user-id loan-id daily-payment-amount]}]
      [[#(s/exists? tx :user/id user-id)]
       [#(s/exists? tx :loan/id loan-id)]
       [#(s/owns? tx user-id [:loan/id loan-id])]
       [#(<= (:loan/minimum-daily-payment-amount
               (s/by-id tx [:loan/id loan-id]
                        [:loan/minimum-daily-payment-amount]))
             daily-payment-amount)]])
    :effect
    (fn [{:keys [tx loan-id daily-payment-amount]}]
      (db/transact! tx
        [[:db/add [:loan/id loan-id]
          :loan/daily-payment-amount daily-payment-amount]]))}

   {:id :command/repay-loan!
    :params {:user-id :user/id
             :loan-id :loan/id
             :amount :pos-int}
    :conditions
    (fn [{:keys [tx user-id loan-id amount]}]
      [[#(s/exists? tx :user/id user-id)]
       [#(s/exists? tx :loan/id loan-id)]
       [#(s/owns? tx user-id [:loan/id loan-id])]
       [#(s/can-afford? tx (s/->actor-id tx user-id [:loan/id loan-id])
                        amount)]])
    :effect
    (fn [{:keys [tx loan-id amount]}]
      (let [loan (s/by-id tx [:loan/id loan-id] [:loan/amount
                                              {:actor/_loans [:actor/id]}])
            ;; datascript returns reverse component refs as a vector
            actor-id (:actor/id (first (:actor/_loans loan)))]
        (if (<= (:loan/amount loan) amount)
          (let [island-id (s/qget tx [:loan/id loan-id]
                                  [:actor/_loans :island/_actors :island/id])]
            (db/transact! tx
              (concat
                [[:db/retractEntity [:loan/id loan-id]]]
                (s/money-txs tx
                  [[:withdraw actor-id (:loan/amount loan) :flow/loan-payment]
                   [:debt actor-id (- (:loan/amount loan)) :flow/loan-payment]])
                (events/event-txs tx island-id
                                  {:event/type :event.type/loan-paid-off
                                   :event/visibility :visibility/limited
                                   :event/visibility-actor-ids #{actor-id}
                                   :event/render ["You paid off a loan"]}))))
          (db/transact! tx
            (concat
              [[:db/add [:loan/id loan-id]
                :loan/amount (- (:loan/amount loan) amount)]]
              (s/money-txs tx
                [[:withdraw actor-id amount :flow/loan-payment]
                 [:debt actor-id (- amount) :flow/loan-payment]]))))))}]

  (map (fn [event]
         (assoc-in event [:params :tx] :any)))))
