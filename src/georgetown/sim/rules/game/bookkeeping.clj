(ns georgetown.sim.rules.game.bookkeeping
  (:require
    [georgetown.sim.constants :as constants]
    [georgetown.sim.rules.engine :as tr]))

(tr/defrule open-private-stats
  "Oligarchs' opening balance, for the end-of-tick net cashflow"
  :what
  [?actor :actor/type :actor.type/oligarch]
  [?actor :actor/stocks ?stock]
  [?stock :stock/resource :resource/money]
  [?stock :stock/amount ?amount]
  :then
  [:db/add ?actor :actor/private-stats {:stats.private/opening-balance ?amount}])

(tr/defrule reset-utilizations
  "Offer utilizations are recomputed each tick"
  :what
  [?offer :offer/utilization ?utilization]
  [(pos? ?utilization)]
  :then
  [:db/add ?offer :offer/utilization 0.0])

(tr/defrule advance-epoch
  "The tick ends"
  :what
  [?island :island/epoch ?epoch]
  :then
  [:db/add ?island :island/epoch (inc ?epoch)])

(defn expired? [epoch event-epoch]
  (< event-epoch (- epoch constants/event-retention-ticks)))

(tr/defrule prune-events
  "Old events leave the feed"
  :what
  [?island :island/epoch ?epoch]
  [?island :island/events ?event]
  [?event :event/epoch ?event-epoch]
  [(expired? ?epoch ?event-epoch)]
  :then
  [:db/retractEntity ?event])
