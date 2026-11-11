(ns georgetown.sim.rules.util.events
  (:require
    [bloom.commons.uuid :as uuid]
    [datascript.core :as d]))

(defn event-txs
  [db {:event/keys [visibility-actor-ids] :as event}]
  (let [{island-eid :e epoch :v} (first (d/datoms db :aevt :island/epoch))]
    [{:db/id island-eid
      :island/events
      [(cond-> (merge {:event/id (uuid/random)
                       ;; rules run before the epoch advances
                       :event/epoch (inc epoch)
                       :event/source :source/simulation
                       :event/visibility :visibility/public}
                      (dissoc event :event/visibility-actor-ids))
         (seq visibility-actor-ids)
         (assoc :event/visibility-actors
                (mapv (fn [actor-id]
                        [:actor/id actor-id])
                      visibility-actor-ids)))]}]))

(defn event
  "Tx statement that adds an event to the island's feed."
  [event]
  [:db.fn/call event-txs event])
