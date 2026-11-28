;; tick timing on a fresh island, for before/after comparisons
;;
;; run: TICKS=20 lein run -m clojure.main dev-src/bench_tick.clj
;; DUMP=<datascript.nippy> starts from a dump instead of a fresh island;
;; SETUP=<file.clj> is loaded after setup (sees the-db, island-id), eg. a migration
;; (alters rand and uuid vars globally: never load it in a live REPL)

(require
 '[bloom.commons.uuid :as uuid]
 '[dat.api :as dat]
 '[dat.uuid :as dat-uuid]
 '[datascript.core :as datascript]
 '[taoensso.nippy :as nippy]
 '[taoensso.telemere :as t]
 '[georgetown.server.db :as db]
 '[georgetown.server.state :as state]
 '[georgetown.sim.schema :as schema]
 '[georgetown.sim.tick :as tick]
 '[georgetown.sim.util.math :as math])

(def seeded-random (java.util.Random. 42))

(alter-var-root #'clojure.core/rand
                (constantly (fn seeded-rand
                              ([] (.nextDouble seeded-random))
                              ([n] (* n (.nextDouble seeded-random))))))

(alter-var-root #'clojure.core/rand-int
                (constantly (fn seeded-rand-int [n]
                              (long (* n (.nextDouble seeded-random))))))

(alter-var-root #'clojure.core/rand-nth
                (constantly (fn seeded-rand-nth [coll]
                              (nth coll (long (* (count coll) (.nextDouble seeded-random)))))))

(alter-var-root #'clojure.core/shuffle
                (constantly (fn seeded-shuffle [coll]
                              (let [array-list (java.util.ArrayList. ^java.util.Collection coll)]
                                (java.util.Collections/shuffle array-list seeded-random)
                                (vec array-list)))))

(alter-var-root #'math/beta
                (constantly (fn seeded-beta [_ _]
                              (.nextDouble seeded-random))))

(def uuid-counter (atom 0))

(def deterministic-uuid
  (fn []
    (java.util.UUID. 0 (swap! uuid-counter inc))))

(alter-var-root #'uuid/random (constantly deterministic-uuid))
(alter-var-root #'dat-uuid/random (constantly deterministic-uuid))

;; trace output prints whole dbs, which dominates tick time
(t/set-min-level! :warn)

(def the-db (dat/init! :dat.db/datascript schema/schema {}))

(if-let [dump-file (System/getenv "DUMP")]
  (datascript/reset-conn! (dat/conn the-db)
    (datascript/init-db
      (->> (nippy/thaw-from-file dump-file)
           (map (fn [[e a v tx]]
                  (datascript/datom e a v tx))))
      (datascript/schema @(dat/conn the-db))))
  (state/create-island! the-db))

(def island-id (db/q the-db '[:find ?id . :where [_ :island/id ?id]]))

(when-let [setup-file (System/getenv "SETUP")]
  (load-file setup-file))

(def warmup-ticks (Long/parseLong (or (System/getenv "WARMUP") "4")))
(def measured-ticks (Long/parseLong (or (System/getenv "TICKS") "20")))

(defn timed-tick-ms []
  (let [start (System/nanoTime)]
    (tick/tick! the-db island-id)
    (/ (- (System/nanoTime) start) 1e6)))

(dotimes [_ warmup-ticks]
  (tick/tick! the-db island-id))

(def tick-ms (vec (repeatedly measured-ticks timed-tick-ms)))

(defn percentile [values fraction]
  (let [sorted (vec (sort values))]
    (sorted (min (dec (count sorted))
                 (long (* fraction (count sorted)))))))

(defn entity-count [attr]
  (count (db/q the-db [:find '[?e ...] :where ['?e attr]])))

(prn {:ticks measured-ticks
      :total-ms (Math/round (double (reduce + tick-ms)))
      :mean-ms (/ (Math/round (* 10 (/ (reduce + tick-ms) (count tick-ms)))) 10.0)
      :p50-ms (Math/round (double (percentile tick-ms 0.5)))
      :p95-ms (Math/round (double (percentile tick-ms 0.95)))
      :max-ms (Math/round (double (reduce max tick-ms)))
      :citizens (entity-count :citizen/id)
      :offers (entity-count :offer/id)
      :improvement-types (->> (db/q the-db '[:find ?improvement ?type
                                             :where
                                             [?improvement :improvement/type ?type]])
                              (map second)
                              frequencies
                              (sort-by first))})

(shutdown-agents)
(System/exit 0)
