(ns georgetown.sim.stock
  (:require
    [dat.uuid :as uuid]))

(defn stock [resource amount]
  {:stock/id (uuid/random)
   :stock/resource resource
   :stock/amount (double amount)})

(defn money-stock [amount]
  (stock :resource/money amount))
