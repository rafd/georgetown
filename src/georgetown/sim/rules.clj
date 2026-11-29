(ns georgetown.sim.rules
  (:require
    [georgetown.sim.rules.game.actors.government :as game.actors.government]
    [georgetown.sim.rules.game.actors.homesteaders :as game.actors.homesteaders]
    [georgetown.sim.rules.game.actors.oligarch :as game.actors.oligarch]
    [georgetown.sim.rules.game.allocation :as game.allocation]
    [georgetown.sim.rules.game.bookkeeping :as game.bookkeeping]
    [georgetown.sim.rules.game.citizens :as game.citizens]
    [georgetown.sim.rules.game.eating :as game.eating]
    [georgetown.sim.rules.game.food-logistics :as game.food-logistics]
    [georgetown.sim.rules.game.food-market :as game.food-market]
    [georgetown.sim.rules.game.loans :as game.loans]
    [georgetown.sim.rules.game.money :as game.money]
    [georgetown.sim.rules.game.population :as game.population]
    [georgetown.sim.rules.game.shelter-market :as game.shelter-market]
    [georgetown.sim.rules.game.shift-effects :as game.shift-effects]
    [georgetown.sim.rules.game.stats :as game.stats]))

;; a tick runs the phases, and the rules in each phase, in this order;
;; a rule sees the writes of the rules before it
(def phases
  [[:phase/open
    [#'game.bookkeeping/open-private-stats
     #'game.bookkeeping/reset-utilizations
     #'game.shift-effects/stock-decay
     #'game.shift-effects/wild-stock-seasons
     #'game.shift-effects/citizen-food-decay]]

   ;; silos first, so the oldest food reaches the markets first
   [:phase/logistics
    [#'game.food-logistics/silos->markets
     #'game.food-logistics/farms->markets
     #'game.food-logistics/farms->silos]]

   [:phase/markets
    [#'game.food-market/food-market
     #'game.food-market/food-purchases
     #'game.food-market/food-sales
     #'game.shelter-market/shelter-market]]

   ;; after the markets, so citizens eat what they just bought
   [:phase/eating
    [#'game.eating/clear-hunger
     #'game.eating/add-hunger
     #'game.eating/food-consumption
     #'game.eating/eat-food
     #'game.eating/hungry->stress]]

   [:phase/allocation
    [#'game.allocation/clear-assignments
     #'game.allocation/shift-allocation
     #'game.allocation/labour-market
     #'game.allocation/assigned-utilizations
     #'game.allocation/tag-unhoused
     #'game.allocation/untag-housed
     #'game.shift-effects/stock-effects
     #'game.shift-effects/food-production-results
     #'game.shift-effects/attribute-effects
     #'game.allocation/relocate
     #'game.shift-effects/shelter-results
     #'game.allocation/unhoused->stress]]

   [:phase/citizens
    [#'game.citizens/citizen-maintenance
     #'game.citizens/deaths
     #'game.citizens/emigration]]

   ;; loans before oligarch investment, so loans taken tonight are first charged tomorrow
   [:phase/actors
    [#'game.actors.homesteaders/homesteading
     #'game.loans/loan-payments
     #'game.loans/loan-payoffs
     #'game.loans/loan-interest
     #'game.actors.oligarch/oligarch-rents
     #'game.actors.oligarch/oligarch-investment]]

   [:phase/money
    [#'game.actors.government/deed-taxes
     #'game.actors.government/citizens-dividend
     #'game.money/stabilization-rate
     #'game.money/demurrage
     #'game.money/citizens-demurrage
     #'game.money/close-private-stats]]

   ;; improvements before deeds, which link them to the actor
   [:phase/bankruptcy
    [#'game.money/bankruptcy
     #'game.money/foreclose-improvements
     #'game.money/foreclose-deeds
     #'game.money/write-off-loans]]

   [:phase/report
    [#'game.stats/public-stats
     #'game.stats/island-joy
     #'game.stats/reset-flows]]

   ;; after the report, so newcomers count from the next tick
   [:phase/population
    [#'game.population/births
     #'game.population/immigration]]

   [:phase/close
    [#'game.food-market/clear-food-orders
     #'game.food-market/clear-offer-fills
     #'game.bookkeeping/advance-epoch
     #'game.bookkeeping/prune-events]]])

(def ordered-rules
  (->> phases
       (mapcat second)
       vec))
