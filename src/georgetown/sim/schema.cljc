(ns georgetown.sim.schema
  (:require
    [dat.malli :as dat-malli]
    [malli.registry :as malli-registry]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.names :as names]
    [georgetown.sim.stock :as stock]
    [georgetown.sim.time :as time]
    [georgetown.sim.types :as types]
    [georgetown.sim.util.math :as math]))

(def Email
  [:re #"^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\.[a-zA-Z]{2,}$"])

;; https://docs.datomic.com/schema/schema-reference.html
(def schema
  {:entity/island
   {:island/id {:dat/type :db.type/uuid
                :dat/unique :dat.unique/identity}
    :island/seed {:dat/type :db.type/long
                  :dat/spec types/PosInt}
    :island/public-stats {}
    ;; {resource {flow-key {sector amount}}}, since the last report
    :island/flows {}
    ;; degrees; negative is southern hemisphere
    :island/latitude {:dat/type :db.type/float
                      :dat/spec [:double {:min -60 :max 60}]}
    :island/joy {:dat/type :db.type/long
                 :dat/spec types/PosInt}
    ;; this tick's demurrage rate
    :island/stabilization-rate {:dat/type :db.type/float}
    :island/actors {:dat/rel [:dat.rel/many :entity/actor :actor/id]
                    :dat/component? true}
    :island/citizens {:dat/rel [:dat.rel/many :entity/citizen :citizen/id]
                      :dat/component? true}
    :island/lots {:dat/rel [:dat.rel/many :entity/lot :lot/id]
                  :dat/component? true}
    :island/events {:dat/rel [:dat.rel/many :entity/event :event/id]
                    :dat/component? true}
    :island/markets {:dat/rel [:dat.rel/many :entity/market :market/id]
                     :dat/component? true}
    ;; number of ticks since start
    ;; 4 ticks per day
    :island/epoch {:dat/type :db.type/long
                   :dat/spec types/PosInt}}

   :entity/user
   {:user/id {:dat/type :db.type/uuid
              :dat/unique :dat.unique/identity}
    :user/email {:dat/type :db.type/string
                 :dat/spec Email
                 :dat/unique :dat.unique/identity}
    :user/actors {:dat/rel [:dat.rel/many :entity/actor :actor/id]
                  :dat/component? true}}

   ;; economic actors on an island; human oligarchs are referenced by :user/actors, bots are not
   :entity/actor
   {:actor/id {:dat/type :db.type/uuid
               :dat/unique :dat.unique/identity}
    :actor/type {:dat/type :db.type/keyword
                 :dat/spec [:enum :actor.type/homesteader :actor.type/state :actor.type/oligarch]}
    :actor/bot? {:dat/type :db.type/boolean}
    ;; bankrupt actors stay on the island, but can no longer act; their user may join again
    :actor/bankrupt? {:dat/type :db.type/boolean}
    :actor/private-stats {}
    :actor/stocks {:dat/rel [:dat.rel/many :entity/stock :stock/id]
                   :dat/component? true}
    :actor/deeds {:dat/rel [:dat.rel/many :entity/deed :deed/id]
                  :dat/component? true}
    :actor/loans {:dat/rel [:dat.rel/many :entity/loan :loan/id]
                  :dat/component? true}}

   :entity/citizen
   (-> {:citizen/id {:dat/type :db.type/uuid
                     :dat/unique :dat.unique/identity}
        :citizen/name {:dat/type :db.type/string
                       :dat/spec :string
                       ::generator-immigrant names/random-full-name
                       ::generator-baby names/random-full-name}
        :citizen/age-ticks {:dat/type :db.type/long
                            :dat/spec [:int {:min 0}]
                            ::generator-immigrant (fn []
                                                    (int (* 100 time/ticks-per-year (math/beta 20 50))))
                            ::generator-baby (fn [] 0)}
        ;; ticks since arriving on the island (birth or immigration)
        :citizen/residency-ticks {:dat/type :db.type/long
                                  :dat/spec [:int {:min 0}]
                                  ::generator-immigrant (fn [] 0)
                                  ::generator-baby (fn [] 0)}
        ;; set and cleared by rules, eg. :citizen.tag/hungry
        :citizen/tags {:dat/type :db.type/keyword
                       :dat/cardinality :dat.cardinality/many}
        ;; the time offer assigned for the current shift; absent when idle
        :citizen/offer {:dat/rel [:dat.rel/one :entity/offer :offer/id]}
        ;; lot of the last assigned offer; absent before the first assignment
        :citizen/lot {:dat/rel [:dat.rel/one :entity/lot :lot/id]}
        ;; food units bought at this tick's food market; cleared at the end of the tick
        :citizen/food-order {:dat/type :db.type/float
                             :dat/spec [:double {:min 0}]}
        :citizen/stocks {:dat/rel [:dat.rel/many :entity/stock :stock/id]
                         :dat/component? true
                         ::generator-immigrant (fn []
                                                 [(stock/money-stock (* 1200.0 (math/beta 5 5)))])
                         ::generator-baby (fn []
                                            [(stock/money-stock 0.0)])}}
       (into (for [k [;; citizens have different 'preferences' with regards to how they can spend their time
                      ;; preferences range from 0.0 to 1.0, and start around 0.5
                      ;; preferences are set at birth/immigration
                      :citizen/preference.security
                      :citizen/preference.self-improvement
                      :citizen/preference.physical-stress
                      :citizen/preference.mental-stress
                      :citizen/preference.spiritual-activity
                      :citizen/preference.social-activity
                      :citizen/preference.physical-activity
                      :citizen/preference.intellectual-activity
                      ;; citizens have 'talents', which affect the rate which skills improve
                      ;; talents range from 0.0 to 1.0, and start around 0.5
                      ;; talents are set at birth/immigration
                      :citizen/talent.intellect
                      :citizen/talent.fitness
                      :citizen/talent.social]]
               [k {:dat/type :db.type/float
                   :dat/spec [:double {:min 0 :max 1}]
                   ::generator-immigrant (fn [] (math/beta 5 5))
                   ::generator-baby (fn [] (math/beta 5 5))}]))
       (into (for [k [;; citizens have 'skills', which affect productivity, and improve when practised
                      :citizen/skill.intellect
                      :citizen/skill.fitness
                      :citizen/skill.social
                      ;; citizens have stress, which is affected by work, leisure, lack of food and shelter
                      :citizen/physical-stress
                      :citizen/mental-stress]]
               [k {:dat/type :db.type/float
                   :dat/spec [:double {:min 0 :max 1}]
                   ::generator-immigrant (fn [] (math/beta 5 5))
                   ::generator-baby (fn [] 0.1)}])))

   ;; one per resource; stats of the last clearing (shelter clears nightly)
   :entity/market
   {:market/id {:dat/type :db.type/uuid
                :dat/unique :dat.unique/identity}
    :market/resource {:dat/type :db.type/keyword
                      :dat/spec types/Resource}
    :market/stats {}}

   :entity/event
   {:event/id {:dat/type :db.type/uuid
               :dat/unique :dat.unique/identity}
    :event/epoch {:dat/type :db.type/long
                  :dat/spec types/PosInt}
    :event/type {:dat/type :db.type/keyword}
    :event/source {:dat/type :db.type/keyword
                   :dat/spec [:enum :source/actor :source/simulation]}
    :event/visibility {:dat/type :db.type/keyword
                       :dat/spec [:enum :visibility/public :visibility/limited :visibility/system]}
    ;; only for :visibility/limited; not a component (retracting an event must not retract actors)
    :event/visibility-actors {:dat/rel [:dat.rel/many :entity/actor :actor/id]}
    ;; display dsl, interpreted by georgetown.client.ui.events; plain data, no db refs
    :event/render {}}

   :entity/loan
   {:loan/id {:dat/type :db.type/uuid
              :dat/unique :dat.unique/identity}
    :loan/amount {:dat/type :db.type/long
                  :dat/spec types/PosInt}
    :loan/annual-interest-rate {:dat/type :db.type/float} ;; positive, typically between 0 and 0.3
    :loan/minimum-daily-payment-amount {:dat/type :db.type/long
                                        :dat/spec types/PosInt}
    :loan/daily-payment-amount {:dat/type :db.type/long
                                :dat/spec types/PosInt}}

   :entity/lot
   {:lot/id {:dat/type :db.type/uuid
             :dat/unique :dat.unique/identity}
    :lot/x {:dat/type :db.type/long
            :dat/spec types/NonNegInt}
    :lot/y {:dat/type :db.type/long
            :dat/spec types/NonNegInt}
    :lot/deed {:dat/rel [:dat.rel/one :entity/deed :deed/id]}
    :lot/improvement {:dat/rel [:dat.rel/one :entity/improvement :improvement/id]
                      :dat/component? true}
    :lot/elevation {:dat/type :db.type/float
                    :dat/spec [:double {:min 0 :max 1}]}
    :lot/moisture {:dat/type :db.type/float
                   :dat/spec [:double {:min 0 :max 1}]}
    ;; noise, uniform over the island; factors read it with their own rotation
    :lot/seed {:dat/type :db.type/float
               :dat/spec [:double {:min 0 :max 1}]}}

   :entity/deed
   {:deed/id {:dat/type :db.type/uuid
              :dat/unique :dat.unique/identity}
    :deed/rate {:dat/type :db.type/long
                :dat/spec :whole-int}
    :deed/rate-changed-at {:dat/type :db.type/long
                           :dat/spec types/PosInt}}

   :entity/improvement
   {:improvement/id {:dat/type :db.type/uuid
                     :dat/unique :dat.unique/identity}
    :improvement/type {:dat/type :db.type/keyword
                       :dat/spec (into [:enum] (keys blueprints/blueprints))}
    :improvement/offers {:dat/rel [:dat.rel/many :entity/offer :offer/id]
                         :dat/component? true}
    :improvement/stocks {:dat/rel [:dat.rel/many :entity/stock :stock/id]
                         :dat/component? true}
    ;; absent = active
    :improvement/status {:dat/type :db.type/keyword
                         :dat/spec types/ImprovementStatus}
    ;; work done toward the current status's target
    :improvement/progress {:dat/type :db.type/float
                           :dat/spec [:double {:min 0}]}
    ;; set when demolition starts; less for unfinished improvements
    :improvement/demolition-work {:dat/type :db.type/float
                                  :dat/spec [:double {:min 0}]}
    ;; {resource amount} that demolition gives back when done
    :improvement/salvage {}}

   :entity/stock
   {:stock/id {:dat/type :db.type/uuid
               :dat/unique :dat.unique/identity}
    :stock/resource {:dat/type :db.type/keyword
                     :dat/spec types/Resource}
    :stock/amount {:dat/type :db.type/float
                   :dat/spec [:double {:min 0}]}}

   :entity/offer
   {:offer/id {:dat/type :db.type/uuid
               :dat/unique :dat.unique/identity}
    :offer/type {:dat/type :db.type/keyword
                 :dat/spec (into [:enum] (keys blueprints/offerables))}
    ;; currently assuming only one var per offer
    :offer/amount {:dat/type :db.type/long
                   :dat/spec types/NonNegInt}
    :offer/utilization {:dat/type :db.type/float
                        :dat/spec [:double {:min 0 :max 1}]}
    ;; food units sold at this tick's food market; cleared at the end of the tick
    :offer/fill {:dat/type :db.type/float
                 :dat/spec [:double {:min 0}]}
    }})

(malli-registry/set-default-registry!
  (dat-malli/->malli-registry schema))
