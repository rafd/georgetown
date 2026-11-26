(ns georgetown.sim.rules.game.actors.government
  (:require
    [datascript.core :as d]
    [georgetown.sim.constants :as constants]
    [georgetown.sim.rules.engine :as tr]
    [georgetown.sim.rules.util.stocks :as stocks]))

(tr/defrule deed-taxes
  "Oligarchs pay taxes on their deeds to the government"
  :what
  [?actor :actor/type :actor.type/oligarch]
  [?actor :actor/deeds ?deed]
  [?deed :deed/rate ?rate]
  [?actor :actor/stocks ?stock]
  [?stock :stock/resource :resource/money]
  [?government :actor/type :actor.type/state]
  [?government :actor/stocks ?government-stock]
  [?government-stock :stock/resource :resource/money]
  :then
  (stocks/transfer {:from ?actor
                    :from-attr :actor/stocks
                    :to ?government
                    :to-attr :actor/stocks
                    :resource :resource/money
                    :amount ?rate
                    :flow :flow/deed-taxes}))

(defn citizen-share [government-balance population]
  (/ (* constants/citizens-dividend-rate (max 0 government-balance))
     population))

(tr/defrule citizens-dividend
  "A fraction of the government's money goes to citizens per capita"
  :what
  [?government :actor/type :actor.type/state]
  [?government :actor/stocks ?government-stock]
  [?government-stock :stock/resource :resource/money]
  [?government-stock :stock/amount ?balance]
  [(d/q [:find (count ?c) . :where [?c :citizen/id]] $) ?population]
  [?citizen :citizen/stocks ?citizen-stock]
  [?citizen-stock :stock/resource :resource/money]
  :then
  (stocks/transfer {:from ?government
                    :from-attr :actor/stocks
                    :to ?citizen
                    :to-attr :citizen/stocks
                    :resource :resource/money
                    :amount (citizen-share ?balance ?population)
                    :flow :flow/dividend}))
