(ns georgetown.server.events
  (:require
    [bloom.commons.uuid :as uuid]
    [georgetown.server.db :as db-api]
    [georgetown.server.state :as s]))

(def feed-limit 100)

(defn event-txs
  [db island-id {:event/keys [epoch visibility-actor-ids] :as event}]
  [{:island/id island-id
    :island/events
    [(-> {:event/id (uuid/random)
          :event/epoch (or epoch
                           (s/qget db [:island/id island-id] [:island/epoch]))
          :event/source :source/actor
          :event/visibility :visibility/public}
         (merge (dissoc event :event/visibility-actor-ids))
         (merge (when (seq visibility-actor-ids)
                  {:event/visibility-actors
                   (mapv (fn [actor-id]
                           [:actor/id actor-id])
                         visibility-actor-ids)}))
         db-api/remove-nil-vals)]}])

(defn recent [events]
  (->> events
       (sort-by (juxt :event/epoch
                      (fn [event]
                        (str (:event/id event)))))
       reverse
       (take feed-limit)))

(defn recent-public-events [db island-id]
  (->> (db-api/q db '[:find [(pull ?event [*]) ...]
               :in $ ?island-id
               :where
               [?island :island/id ?island-id]
               [?island :island/events ?event]
               [?event :event/visibility :visibility/public]]
             island-id)
       recent))

(defn recent-limited-events [db island-id actor-id]
  (->> (db-api/q db '[:find [(pull ?event [*]) ...]
               :in $ ?island-id ?actor-id
               :where
               [?island :island/id ?island-id]
               [?island :island/events ?event]
               [?event :event/visibility-actors ?actor]
               [?actor :actor/id ?actor-id]]
             island-id
             actor-id)
       recent
       ;; don't ship the recipient list to the client
       (map (fn [event]
              (dissoc event :event/visibility-actors)))))

(defn prune-event-txs [db island-id cutoff-epoch]
  (->> (db-api/q db '[:find [?event ...]
               :in $ ?island-id ?cutoff-epoch
               :where
               [?island :island/id ?island-id]
               [?island :island/events ?event]
               [?event :event/epoch ?epoch]
               [(< ?epoch ?cutoff-epoch)]]
             island-id
             cutoff-epoch)
       (map (fn [event-entity]
              [:db/retractEntity event-entity]))))
