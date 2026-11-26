(ns georgetown.dev.misc
  (:require
    [georgetown.server.db :as db]
    [georgetown.server.state :as s]))

;; grant all residencies some money
#_(doseq [actor-id (db/q (db/db) '[:find [?actor-id ...]
                           :where
                           [?actor :actor/id ?actor-id]])]
    (db/transact! (db/db) (s/money-txs (db/db) [[:deposit actor-id 1000 :flow/dev]])))

#_(db/q (db/db) '[:find [(pull ?actor [*]) ...]
        :where
        [?actor :actor/id _]])

(defn clear-orphaned-improvements! []
  (->> (db/q (db/db) '[:find [?improvement ...]
               :where
               [?lot :lot/improvement ?improvement]
               [(missing? $ ?lot :lot/deed)]])
       (map (fn [e]
              [:db/retractEntity e]))
       (db/transact! (db/db))))

(defn remove-empty-islands! []
  (->> (db/q '[:find [?island ...]
               :where
               [?island :island/id _]
               [(missing? $ ?island :island/actors)]])
       (map (fn [e-id]
              [:db/retractEntity e-id]))
       (db/transact!)))

(defn remove-bankrupt-actors! []
  (->> (db/q (db/db) '[:find [?e ...]
               :where
               [?e :actor/id _]
               [?e :actor/stocks ?stock]
               [?stock :stock/resource :resource/money]
               [?stock :stock/amount ?balance]
               [(neg? ?balance)]])
       (map (fn [e-id]
              [:db/retractEntity e-id]))
       (db/transact! (db/db))))



