(ns georgetown.sim.island
  (:require
    [bloom.commons.uuid :as uuid]
    [georgetown.sim.actor-actions :as actions]
    [georgetown.sim.biome :as biome]
    [georgetown.sim.citizen :as citizen]
    [georgetown.sim.environment :as environment]
    [georgetown.sim.schema :as schema]
    [georgetown.sim.stock :as stock]
    [georgetown.sim.terrain :as terrain]))

(def market-resources
  [:resource/food
   :resource/shelter
   :resource/labour])

(defn market [resource]
  {:market/id (uuid/random)
   :market/resource resource
   :market/stats {}})

(defn generate
  ([seed]
   {:island/id (uuid/random)
    :island/actors [{:actor/id (uuid/random)
                     :actor/type :actor.type/homesteader
                     :actor/stocks [(stock/money-stock 0)]}
                    {:actor/id (uuid/random)
                     :actor/type :actor.type/state
                     :actor/stocks [(stock/money-stock 10000)]}
                    {:actor/id (uuid/random)
                     :actor/type :actor.type/oligarch
                     :actor/bot? true
                     :actor/stocks [(stock/money-stock 0)]}]
    :island/markets (mapv market market-resources)
    :island/epoch 0
    :island/joy 0
    :island/seed seed
    :island/latitude (terrain/latitude seed)
    :island/citizens (repeatedly 5 (fn [] (citizen/random ::schema/generator-immigrant)))
    :island/lots
    (let [properties (terrain/lot-properties seed)]
      (for [x (range terrain/island-size)
            y (range terrain/island-size)]
        {:lot/id (uuid/random)
         :lot/x x
         :lot/y y
         :lot/elevation (get-in properties [::terrain/elevation x y])
         :lot/moisture (get-in properties [::terrain/moisture x y])
         :lot/seed (get-in properties [::terrain/seed x y])}))})
  ([] (generate (rand-int 5000))))

(defn wild-improvement-type
  "nil for water away from the shore"
  [lots-by-position lot]
  (cond
    (not (biome/water? (:lot/elevation lot)))
    :improvement.type/wilderness

    (environment/shore? lot (environment/neighbour-lots lots-by-position lot))
    :improvement.type/shore))

(defn wild-txs
  "Wilderness on free land lots and shore on free shore water lots, held by the homesteader;
   lots: all of the island's lots (for neighbours)"
  [{:keys [lots free-lot-ids homesteader-id epoch]}]
  (let [lots-by-position (environment/lots-by-position lots)]
    (->> lots
         (filter (fn [lot]
                   (contains? free-lot-ids (:lot/id lot))))
         (mapcat (fn [lot]
                   (when-let [improvement-type (wild-improvement-type lots-by-position lot)]
                     (concat
                       (actions/deed-txs {:actor-id homesteader-id
                                          :lot-id (:lot/id lot)
                                          :rate 0
                                          ;; :deed/rate-changed-at is a PosInt
                                          :epoch (max 1 epoch)})
                       [(actions/improvement-tx {:lot-id (:lot/id lot)
                                                 :improvement-type improvement-type})])))))))

(defn new-island-wild-txs
  [island]
  (wild-txs {:lots (:island/lots island)
             :free-lot-ids (set (map :lot/id (:island/lots island)))
             :homesteader-id (->> (:island/actors island)
                                  (filter (fn [actor]
                                            (= :actor.type/homesteader (:actor/type actor))))
                                  first
                                  :actor/id)
             :epoch (:island/epoch island)}))
