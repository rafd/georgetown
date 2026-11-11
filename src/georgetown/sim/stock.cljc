(ns georgetown.sim.stock
  (:require
    [dat.uuid :as uuid]))

(defn money-stock [amount]
  {:stock/id (uuid/random)
   :stock/resource :resource/money
   :stock/amount (double amount)})
