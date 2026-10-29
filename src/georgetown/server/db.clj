(ns georgetown.server.db
  (:require
    [clojure.java.io :as io]
    [dat.api :as dat]
    [datascript.core :as datascript]
    [taoensso.nippy :as nippy]
    [georgetown.sim.schema :as schema])
  (:import
    [java.nio.file CopyOption Files StandardCopyOption]))

(defonce db-atom (atom nil))

(def datascript-dump-file "data/datascript.nippy")

(defn write-datascript-dump!
  [file datom-vectors]
  (let [tmp-file (io/file (str file ".tmp"))]
    (io/make-parents tmp-file)
    (nippy/freeze-to-file tmp-file (vec datom-vectors))
    (Files/move (.toPath tmp-file)
                (.toPath (io/file file))
                (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                        StandardCopyOption/REPLACE_EXISTING]))))

;; :db/fn values are functions, so they are not dumped;
;; re-register them after restore (state/register-functions!)
(defn dump-datascript!
  [db]
  (->> (datascript/datoms (dat/with-transaction [tx db]
                            @(dat/conn tx))
                          :eavt)
       (remove (fn [datom]
                 (= :db/fn (:a datom))))
       (map (fn [datom]
              [(:e datom) (:a datom) (:v datom) (:tx datom)]))
       (write-datascript-dump! datascript-dump-file)))

(defn init-db! []
  (let [db (dat/init! :dat.db/datascript schema/schema {})
        conn (dat/conn db)]
    (when (.exists (io/file datascript-dump-file))
      (datascript/reset-conn! conn
        (datascript/init-db
          (->> (nippy/thaw-from-file datascript-dump-file)
               (map (fn [[e a v tx]]
                      (datascript/datom e a v tx))))
          (datascript/schema @conn))))
    db))

(defn connect! []
  (reset! db-atom (init-db!)))

(defn db []
  (if (nil? @db-atom)
    (connect!)
    @db-atom))

(defn remove-nil-vals [m]
  (->> m
       (filter (fn [[_k v]]
                 (some? v)))
       (into {})))

(defn transact! [db txs]
  (dat/transact! db txs))

(defn add-citizen!
  [db island-id citizen]
  (transact! db
    [{:island/id island-id
      :island/citizens [citizen]}]))

(defn q [db query & args]
  (apply dat/q query @db args))

#_(connect!)

;; all
#_(q (db) '[:find [?e ...]
       :where [?e _ _]])

;; TODO close when app closes
;; or else lock gets stuck
#_(dat/close! db-atom)

(defn retract-all! [db]
  (transact! db
    (->> (q db '[:find [?e ...]
              :where [?e _ _]])
         (map (fn [e] [:db/retractEntity e])))))

(defn clear! [db]
  (dat/clear! db))

;; WATCHERS
;; dat/listen! is per conn, so re-register whenever the conn or watchers change

(defonce watchers (atom {}))

(defn watch! [k f]
  (swap! watchers assoc k f))

(defn register-watchers! []
  (doseq [[k f] @watchers]
    (dat/listen! (db) k f)))

(add-watch watchers
  ::watcher-watcher
  (fn [_ _ _ _]
    (register-watchers!)))

(add-watch db-atom
  ::db-watcher
  (fn [_ _ _ _]
    (register-watchers!)))
