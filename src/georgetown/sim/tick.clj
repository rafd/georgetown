(ns georgetown.sim.tick
  (:require
    [dat.api :as dat]
    [datascript.core :as d]
    [taoensso.telemere :as t]
    [georgetown.server.db :as db-api]
    [georgetown.sim.rules :as rules]
    [georgetown.sim.rules.engine :as tr]))

(defn tick!
  [db island-id]
  (t/trace! {:id :tick/tick!
             :data {:island/id island-id}}
    (dat/with-transaction [tx db]
      (let [raw-db @(dat/conn tx)
            island-eid (:db/id (d/entity raw-db [:island/id island-id]))
            {:engine/keys [tx-data]} (t/trace! {:id :tick/run-rules}
                                       (tr/run rules/ordered-rules raw-db island-eid))]
        (t/trace! {:id :tick/transact}
          (db-api/transact! tx tx-data))))))
