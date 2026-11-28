(ns georgetown.sim.island
  (:require
    [bloom.commons.uuid :as uuid]
    [georgetown.sim.citizen :as citizen]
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
         :lot/moisture (get-in properties [::terrain/moisture x y])}))})
  ([] (generate (rand-int 5000))))
