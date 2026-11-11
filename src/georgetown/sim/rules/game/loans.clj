(ns georgetown.sim.rules.game.loans
  (:require
    [georgetown.sim.constants :as constants]
    [georgetown.sim.debt :as debt]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.events :as events]))

(defn payment-amount
  [amount daily-payment-amount]
  (min (Math/ceil amount)
       daily-payment-amount))

(defn paid-off?
  [amount daily-payment-amount]
  (<= (- amount (payment-amount amount daily-payment-amount))
      0))

(tr/defrule loan-payments
  "Nightly, actors make payments on their loans"
  :what
  [?island :island/epoch ?epoch]
  [(constants/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?actor :actor/loans ?loan]
  [?loan :loan/amount ?amount]
  [?loan :loan/daily-payment-amount ?daily-payment-amount]
  [?actor :actor/stocks ?stock]
  [?stock :stock/resource :resource/money]
  :then
  [:tr/update ?stock :stock/amount - (payment-amount ?amount ?daily-payment-amount)])

(tr/defrule loan-payoffs
  "Loans that the nightly payment covers are paid off"
  :what
  [?island :island/epoch ?epoch]
  [(constants/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?actor :actor/loans ?loan]
  [?actor :actor/id ?actor-id]
  [?loan :loan/amount ?amount]
  [?loan :loan/daily-payment-amount ?daily-payment-amount]
  [(paid-off? ?amount ?daily-payment-amount)]
  :then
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
  [(constants/epoch->shift ?epoch) ?shift]
  [(= :time-shift/night ?shift)]
  [?actor :actor/loans ?loan]
  [?loan :loan/amount ?amount]
  [?loan :loan/daily-payment-amount ?daily-payment-amount]
  [?loan :loan/annual-interest-rate ?annual-interest-rate]
  :then
  [:db/add ?loan :loan/amount (debt/new-amount {:loan/amount ?amount
                                                :loan/daily-payment-amount ?daily-payment-amount
                                                :loan/annual-interest-rate ?annual-interest-rate})])
