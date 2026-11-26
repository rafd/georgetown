(ns georgetown.sim.rules.game.loans
  (:require
    [georgetown.sim.debt :as debt]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.events :as events]
    [georgetown.sim.rules.util.stocks :as stocks]
    [georgetown.sim.time :as time]))

(defn payment-amount
  [amount daily-payment-amount]
  (min (Math/ceil amount)
       daily-payment-amount))

(defn paid-off?
  [amount daily-payment-amount]
  (<= (- amount (payment-amount amount daily-payment-amount))
      0))

(defn new-loan-amount
  [amount daily-payment-amount annual-interest-rate]
  (debt/new-amount {:loan/amount amount
                    :loan/daily-payment-amount daily-payment-amount
                    :loan/annual-interest-rate annual-interest-rate}))

(defn interest
  [amount daily-payment-amount new-amount]
  (- new-amount
     (- amount (payment-amount amount daily-payment-amount))))

(tr/defrule loan-payments
  "Nightly, actors make payments on their loans"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?actor :actor/loans ?loan]
  [?loan :loan/amount ?amount]
  [?loan :loan/daily-payment-amount ?daily-payment-amount]
  [?actor :actor/stocks ?stock]
  [?stock :stock/resource :resource/money]
  :then
  (stocks/add ?actor :actor/stocks :resource/money (- (payment-amount ?amount ?daily-payment-amount)) :flow/loan-payment)
  (stocks/record-for ?actor :actor/stocks :resource/debt :flow/loan-payment (- (payment-amount ?amount ?daily-payment-amount))))

(tr/defrule loan-payoffs
  "Loans that the nightly payment covers are paid off"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?actor :actor/loans ?loan]
  [?actor :actor/id ?actor-id]
  [?loan :loan/amount ?amount]
  [?loan :loan/daily-payment-amount ?daily-payment-amount]
  [(paid-off? ?amount ?daily-payment-amount)]
  :then
  ;; the last payment can exceed what is left
  (stocks/record-for ?actor :actor/stocks :resource/debt :flow/loan-payment (- (payment-amount ?amount ?daily-payment-amount) ?amount))
  [:db/retractEntity ?loan]
  (events/event
    {:event/type :event.type/loan-paid-off
     :event/visibility :visibility/limited
     :event/visibility-actor-ids #{?actor-id}
     :event/render ["You paid off a loan"]}))

(tr/defrule loan-interest
  "Nightly, open loans accrue interest, less the payment"
  :what
  [?island :island/epoch ?epoch]
  [(time/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?actor :actor/loans ?loan]
  [?loan :loan/amount ?amount]
  [?loan :loan/daily-payment-amount ?daily-payment-amount]
  [?loan :loan/annual-interest-rate ?annual-interest-rate]
  [(new-loan-amount ?amount ?daily-payment-amount ?annual-interest-rate) ?new-amount]
  :then
  [:db/add ?loan :loan/amount ?new-amount]
  (stocks/record-for ?actor :actor/stocks :resource/debt :flow/interest (interest ?amount ?daily-payment-amount ?new-amount)))
