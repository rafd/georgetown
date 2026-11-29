(ns georgetown.sim.blueprints
  (:require
    [malli.core :as malli]
    [georgetown.sim.biome :as biome]
    [georgetown.sim.types :as types]))

(def blueprints
  (->> [{:blueprint/id :improvement.type/house
         :blueprint/label "House"
         :blueprint/icon "🏠"
         :blueprint/description "Provides shelter"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 5000
         :blueprint/offerables
         [{:offerable/id :offer/house.rental
           :offerable/label "Rental"
           :offerable/icon "🛏️"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.0
                                        :citizen/preference.physical-activity 0.0
                                        :citizen/preference.intellectual-activity 0.0}
           :offerable/capacity 2
           :offerable/time-shifts #{:time-shift/night}
           :offerable/var [{:var/id :var/rent-rate
                            :var/label "Rent"
                            :var/unit [:/ :resource/money :resource/shelter]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/from-citizen :resource/money :var/rent-rate]
            [:effect.direction/to-citizen :resource/shelter 1]
            [:effect.direction/to-actor :resource/money :var/rent-rate]
            [:effect.direction/to-citizen :citizen/physical-stress -0.1]
            [:effect.direction/to-citizen :citizen/mental-stress -0.1]]}
          {:offerable/id :offer/house.rest
           :offerable/label "Rest"
           :offerable/icon "😴"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.5
                                        :citizen/preference.social-activity 0.2
                                        :citizen/preference.physical-activity 0.1
                                        :citizen/preference.intellectual-activity 0.2}
           :offerable/capacity 2
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/var []
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :citizen/physical-stress -0.04]
            [:effect.direction/to-citizen :citizen/mental-stress -0.04]]}]}

        {:blueprint/id :improvement.type/apartment
         :blueprint/label "Apartment"
         :blueprint/icon "🏢"
         :blueprint/description "Provides shelter"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 50000
         :blueprint/offerables
         [{:offerable/id :offer/apartment.rental
           :offerable/label "Rental"
           :offerable/icon "🛏️"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.0
                                        :citizen/preference.physical-activity 0.0
                                        :citizen/preference.intellectual-activity 0.0}
           :offerable/capacity 25
           :offerable/time-shifts #{:time-shift/night}
           :offerable/var [{:var/id :var/rent-rate
                            :var/label "Rent"
                            :var/unit [:/ :resource/money :resource/shelter]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/from-citizen :resource/money :var/rent-rate]
            [:effect.direction/to-citizen :resource/shelter 1]
            [:effect.direction/to-actor :resource/money :var/rent-rate]
            [:effect.direction/to-citizen :citizen/physical-stress -0.1]
            [:effect.direction/to-citizen :citizen/mental-stress -0.05]]}
          {:offerable/id :offer/apartment.rest
           :offerable/label "Rest"
           :offerable/icon "😴"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.5
                                        :citizen/preference.social-activity 0.2
                                        :citizen/preference.physical-activity 0.1
                                        :citizen/preference.intellectual-activity 0.2}
           :offerable/capacity 25
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/var []
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :citizen/physical-stress -0.04]
            [:effect.direction/to-citizen :citizen/mental-stress -0.03]]}]}


        {:blueprint/id :improvement.type/homestead
         :blueprint/label "Homestead"
         :blueprint/icon "🛖"
         :blueprint/description "Free shelter, built by homesteaders"
         :blueprint/user-buildable? false
         :blueprint/placements #{:placement/land}
         :blueprint/price 0
         :blueprint/offerables
         [{:offerable/id :offer/homestead.shelter
           :offerable/label "Shelter"
           :offerable/icon "🛏️"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.0
                                        :citizen/preference.physical-activity 0.0
                                        :citizen/preference.intellectual-activity 0.0}
           :offerable/capacity 2
           :offerable/time-shifts #{:time-shift/night}
           :offerable/var []
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/shelter 1]
            [:effect.direction/to-citizen :citizen/physical-stress -0.05]
            [:effect.direction/to-citizen :citizen/mental-stress -0.05]]}
          {:offerable/id :offer/homestead.rest
           :offerable/label "Rest"
           :offerable/icon "😴"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.5
                                        :citizen/preference.social-activity 0.2
                                        :citizen/preference.physical-activity 0.1
                                        :citizen/preference.intellectual-activity 0.2}
           :offerable/capacity 2
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/var []
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :citizen/physical-stress -0.03]
            [:effect.direction/to-citizen :citizen/mental-stress -0.03]]}]}

        {:blueprint/id :improvement.type/wilderness
         :blueprint/label "Wilderness"
         :blueprint/icon "🟩"
         :blueprint/description "Wild land, held by homesteaders"
         :blueprint/user-buildable? false
         :blueprint/placements #{:placement/land}
         :blueprint/price 0
         :blueprint/stocks [{:stock/resource :resource/wild-food
                            :stock/regrowth 0.015}]
         :blueprint/offerables
         [{:offerable/id :offer/wilderness.foraging
           :offerable/label "Foraging"
           :offerable/icon "🧺"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.1
                                        :citizen/preference.social-activity 0.1
                                        :citizen/preference.physical-activity 0.7
                                        :citizen/preference.intellectual-activity 0.1}
           :offerable/capacity 20
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.1
                                                  :citizen/skill.fitness 0.8
                                                  :citizen/skill.social 0.1}
           :offerable/environment :environment/wild
           :offerable/var []
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/from-self :resource/wild-food 4]
            [:effect.direction/to-citizen :resource/food 4]
            [:effect.direction/to-citizen :citizen/physical-stress 0.06]
            [:effect.direction/to-citizen :citizen/mental-stress 0.01]]}]}

        {:blueprint/id :improvement.type/shore
         :blueprint/label "Shore"
         :blueprint/icon "🟦"
         :blueprint/description "Wild shore waters, held by homesteaders"
         :blueprint/user-buildable? false
         :blueprint/placements #{:placement/water}
         :blueprint/price 0
         :blueprint/stocks [{:stock/resource :resource/wild-food
                            :stock/regrowth 0.015}]
         :blueprint/offerables
         [{:offerable/id :offer/shore.fishing
           :offerable/label "Fishing"
           :offerable/icon "🎣"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.2
                                        :citizen/preference.social-activity 0.1
                                        :citizen/preference.physical-activity 0.6
                                        :citizen/preference.intellectual-activity 0.1}
           :offerable/capacity 20
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.2
                                                  :citizen/skill.fitness 0.7
                                                  :citizen/skill.social 0.1}
           :offerable/environment :environment/wild-water
           :offerable/var []
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/from-self :resource/wild-food 4]
            [:effect.direction/to-citizen :resource/food 4]
            [:effect.direction/to-citizen :citizen/physical-stress 0.06]
            [:effect.direction/to-citizen :citizen/mental-stress 0.01]]}]}

        {:blueprint/id :improvement.type/park
         :blueprint/label "Park"
         :blueprint/icon "🌳"
         :blueprint/description "A tranquil place for replenish the soul"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 5000
         :blueprint/offerables
         [{:offerable/id :offer/park.leisure
           :offerable/label "Stroll"
           :offerable/icon "🚶"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.5
                                        :citizen/preference.social-activity 0.1
                                        :citizen/preference.physical-activity 0.3
                                        :citizen/preference.intellectual-activity 0.1}
           :offerable/capacity 50
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/var [{:var/id :var/entry-fee
                            :var/label "Entry Fee"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/from-citizen :resource/money :var/entry-fee]
            [:effect.direction/to-citizen :citizen/physical-stress -0.04]
            [:effect.direction/to-citizen :citizen/mental-stress -0.04]
            [:effect.direction/to-actor :resource/money :var/entry-fee]]}]}

        {:blueprint/id :improvement.type/farm
         :blueprint/label "Farm"
         :blueprint/icon "🌽"
         :blueprint/description "Produces food"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 5000
         :blueprint/stocks [{:stock/resource :resource/food
                            :stock/role :stock.role/output
                            :stock/decay 0.05}]
         :blueprint/offerables
         [{:offerable/id :offer/farm.job
           :offerable/label "Job"
           :offerable/icon "💼"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.1
                                        :citizen/preference.social-activity 0.1
                                        :citizen/preference.physical-activity 0.7
                                        :citizen/preference.intellectual-activity 0.1}
           :offerable/capacity 2
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon}
           :offerable/environment :environment/crops
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.1
                                                  :citizen/skill.fitness 0.8
                                                  :citizen/skill.social 0.1}
           :offerable/var [{:var/id :var/job-rate
                            :var/label "Job Rate"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/money :var/job-rate]
            [:effect.direction/to-citizen :citizen/physical-stress 0.05]
            [:effect.direction/to-citizen :citizen/mental-stress 0.01]
            [:effect.direction/from-actor :resource/money :var/job-rate]
            [:effect.direction/to-self :resource/food 40]]}]}

        {:blueprint/id :improvement.type/fish-farm
         :blueprint/label "Fish Farm"
         :blueprint/icon "🐟"
         :blueprint/description "Produces food, on water"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/water}
         :blueprint/price 7500
         :blueprint/stocks [{:stock/resource :resource/food
                            :stock/role :stock.role/output
                            :stock/decay 0.05}]
         :blueprint/offerables
         [{:offerable/id :offer/fish-farm.job
           :offerable/label "Job"
           :offerable/icon "💼"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.2
                                        :citizen/preference.social-activity 0.1
                                        :citizen/preference.physical-activity 0.6
                                        :citizen/preference.intellectual-activity 0.1}
           :offerable/capacity 2
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon}
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.2
                                                  :citizen/skill.fitness 0.7
                                                  :citizen/skill.social 0.1}
           :offerable/var [{:var/id :var/job-rate
                            :var/label "Job Rate"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/money :var/job-rate]
            [:effect.direction/to-citizen :citizen/physical-stress 0.06]
            [:effect.direction/to-citizen :citizen/mental-stress 0.01]
            [:effect.direction/from-actor :resource/money :var/job-rate]
            [:effect.direction/to-self :resource/food 12]]}]}

        {:blueprint/id :improvement.type/fishing-boats
         :blueprint/label "Fishing Boats"
         :blueprint/icon "⛵"
         :blueprint/description "Catches wild fish; the catch follows the local fish run"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/water}
         :blueprint/price 7500
         :blueprint/stocks [{:stock/resource :resource/food
                            :stock/role :stock.role/output
                            :stock/decay 0.05}]
         :blueprint/offerables
         [{:offerable/id :offer/fishing-boats.job
           :offerable/label "Job"
           :offerable/icon "💼"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.2
                                        :citizen/preference.social-activity 0.1
                                        :citizen/preference.physical-activity 0.6
                                        :citizen/preference.intellectual-activity 0.1}
           :offerable/capacity 2
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon}
           :offerable/environment :environment/open-water
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.2
                                                  :citizen/skill.fitness 0.7
                                                  :citizen/skill.social 0.1}
           :offerable/var [{:var/id :var/job-rate
                            :var/label "Job Rate"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/money :var/job-rate]
            [:effect.direction/to-citizen :citizen/physical-stress 0.06]
            [:effect.direction/to-citizen :citizen/mental-stress 0.01]
            [:effect.direction/from-actor :resource/money :var/job-rate]
            [:effect.direction/to-self :resource/food 30]]}]}

        {:blueprint/id :improvement.type/food-market
         :blueprint/label "Food Market"
         :blueprint/icon "🛒"
         :blueprint/description "Actors sell food to Citizens"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 5000
         :blueprint/stocks [{:stock/resource :resource/work
                            :stock/decay 0.02}
                           {:stock/resource :resource/food
                            :stock/role :stock.role/input
                            :stock/capacity 500.0
                            :stock/decay 0.01}]
         :blueprint/offerables
         [{:offerable/id :offer/food-market.job
           :offerable/label "Job"
           :offerable/icon "💼"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.5
                                        :citizen/preference.physical-activity 0.1
                                        :citizen/preference.intellectual-activity 0.4}
           :offerable/capacity 1
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.4
                                                  :citizen/skill.fitness 0.1
                                                  :citizen/skill.social 0.5}
           :offerable/var [{:var/id :var/job-rate
                            :var/label "Job Rate"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/money :var/job-rate]
            [:effect.direction/to-citizen :citizen/physical-stress 0.02]
            [:effect.direction/to-citizen :citizen/mental-stress 0.02]
            [:effect.direction/to-self :resource/work 1]
            [:effect.direction/from-actor :resource/money :var/job-rate]]}

          {:offerable/id :offer/food-market.offer
           :offerable/label "Selling Food"
           :offerable/icon "🍎"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.0
                                        :citizen/preference.physical-activity 0.0
                                        :citizen/preference.intellectual-activity 0.0}
           :offerable/capacity 25
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/var [{:var/id :var/food-price
                            :var/label "Food Price"
                            :var/unit [:/ :resource/money :resource/food]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/money :var/food-price]
            [:effect.direction/to-citizen :resource/food 1]
            [:effect.direction/from-self :resource/work 0.05]
            [:effect.direction/from-self :resource/food 1]
            [:effect.direction/to-actor :resource/money :var/food-price]]}]}

        {:blueprint/id :improvement.type/super-market
         :blueprint/label "Super Market"
         :blueprint/icon "🏪"
         :blueprint/description "Actors sell food to Citizens"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 25000
         :blueprint/stocks [{:stock/resource :resource/work
                            :stock/decay 0.02}
                           {:stock/resource :resource/food
                            :stock/role :stock.role/input
                            :stock/capacity 5000.0
                            :stock/decay 0.01}]
         :blueprint/offerables
         [{:offerable/id :offer/super-market.job
           :offerable/label "Job"
           :offerable/icon "💼"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.5
                                        :citizen/preference.physical-activity 0.1
                                        :citizen/preference.intellectual-activity 0.4}
           :offerable/capacity 10
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.4
                                                  :citizen/skill.fitness 0.1
                                                  :citizen/skill.social 0.5}
           :offerable/var [{:var/id :var/job-rate
                            :var/label "Job Rate"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/money :var/job-rate]
            [:effect.direction/to-citizen :citizen/physical-stress 0.02]
            [:effect.direction/to-citizen :citizen/mental-stress 0.02]
            [:effect.direction/to-self :resource/work 1]
            [:effect.direction/from-actor :resource/money :var/job-rate]]}

          {:offerable/id :offer/super-market.offer
           :offerable/label "Selling Food"
           :offerable/icon "🍎"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.0
                                        :citizen/preference.physical-activity 0.0
                                        :citizen/preference.intellectual-activity 0.0}
           :offerable/capacity 200
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/var [{:var/id :var/food-price
                            :var/label "Food Price"
                            :var/unit [:/ :resource/money :resource/food]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/money :var/food-price]
            [:effect.direction/to-citizen :resource/food 1]
            [:effect.direction/from-self :resource/work 0.05]
            [:effect.direction/from-self :resource/food 1]
            [:effect.direction/to-actor :resource/money :var/food-price]]}]}

        {:blueprint/id :improvement.type/big-farm
         :blueprint/label "Big Farm"
         :blueprint/icon "🚜"
         :blueprint/description "Produces food"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 50000
         :blueprint/stocks [{:stock/resource :resource/food
                            :stock/role :stock.role/output
                            :stock/decay 0.05}]
         :blueprint/offerables
         [{:offerable/id :offer/big-farm.job
           :offerable/label "Job"
           :offerable/icon "💼"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.1
                                        :citizen/preference.physical-activity 0.5
                                        :citizen/preference.intellectual-activity 0.4}
           :offerable/capacity 10
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/environment :environment/crops
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.4
                                                  :citizen/skill.fitness 0.5
                                                  :citizen/skill.social 0.1}
           :offerable/var [{:var/id :var/job-rate
                            :var/label "Job Rate"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/money :var/job-rate]
            [:effect.direction/to-citizen :citizen/physical-stress 0.04]
            [:effect.direction/to-citizen :citizen/mental-stress 0.01]
            [:effect.direction/from-actor :resource/money :var/job-rate]
            [:effect.direction/to-self :resource/food 80]]}]}

        {:blueprint/id :improvement.type/silo
         :blueprint/label "Silo"
         :blueprint/icon "🛢️"
         :blueprint/description "Stores food from farms for markets"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 5000
         :blueprint/stocks [{:stock/resource :resource/food
                            :stock/role :stock.role/storage
                            :stock/capacity 5000.0
                            :stock/decay 0.002}]
         :blueprint/offerables []}

        {:blueprint/id :improvement.type/big-silo
         :blueprint/label "Big Silo"
         :blueprint/icon "🏭"
         :blueprint/description "Stores lots of food from farms for markets"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 40000
         :blueprint/stocks [{:stock/resource :resource/food
                            :stock/role :stock.role/storage
                            :stock/capacity 50000.0
                            :stock/decay 0.002}]
         :blueprint/offerables []}

        {:blueprint/id :improvement.type/movie-theatre
         :blueprint/label "Movie Theatre"
         :blueprint/icon "🎬"
         :blueprint/description "Citizens watch movies to unwind"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 20000
         :blueprint/stocks [{:stock/resource :resource/work
                            :stock/decay 0.03}]
         :blueprint/offerables
         [{:offerable/id :offer/movie-theatre.job
           :offerable/label "Job"
           :offerable/icon "💼"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.6
                                        :citizen/preference.physical-activity 0.1
                                        :citizen/preference.intellectual-activity 0.3}
           :offerable/capacity 2
           :offerable/time-shifts #{:time-shift/afternoon
                                    :time-shift/evening}
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.3
                                                  :citizen/skill.fitness 0.1
                                                  :citizen/skill.social 0.6}
           :offerable/var [{:var/id :var/job-rate
                            :var/label "Job Rate"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/money :var/job-rate]
            [:effect.direction/to-citizen :citizen/physical-stress 0.01]
            [:effect.direction/to-citizen :citizen/mental-stress 0.02]
            [:effect.direction/to-self :resource/work 1]
            [:effect.direction/from-actor :resource/money :var/job-rate]]}
          {:offerable/id :offer/movie-theatre.screening
           :offerable/label "Movie Screening"
           :offerable/icon "🍿"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.3
                                        :citizen/preference.physical-activity 0.0
                                        :citizen/preference.intellectual-activity 0.7}
           :offerable/capacity 30
           :offerable/time-shifts #{:time-shift/afternoon
                                    :time-shift/evening}
           :offerable/var [{:var/id :var/ticket-price
                            :var/label "Ticket Price"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/from-citizen :resource/money :var/ticket-price]
            [:effect.direction/to-citizen :citizen/mental-stress -0.15]
            [:effect.direction/from-self :resource/work 0.1]
            [:effect.direction/to-actor :resource/money :var/ticket-price]]}]}

        {:blueprint/id :improvement.type/gym
         :blueprint/label "Gym"
         :blueprint/icon "🏋️"
         :blueprint/description "Citizens work out to build fitness"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 10000
         :blueprint/stocks [{:stock/resource :resource/work
                            :stock/decay 0.02}]
         :blueprint/offerables
         [{:offerable/id :offer/gym.job
           :offerable/label "Job"
           :offerable/icon "💼"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.2
                                        :citizen/preference.physical-activity 0.7
                                        :citizen/preference.intellectual-activity 0.1}
           :offerable/capacity 1
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.1
                                                  :citizen/skill.fitness 0.7
                                                  :citizen/skill.social 0.2}
           :offerable/var [{:var/id :var/job-rate
                            :var/label "Job Rate"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/money :var/job-rate]
            [:effect.direction/to-citizen :citizen/physical-stress 0.02]
            [:effect.direction/to-citizen :citizen/mental-stress 0.01]
            [:effect.direction/to-self :resource/work 1]
            [:effect.direction/from-actor :resource/money :var/job-rate]]}
          {:offerable/id :offer/gym.workout
           :offerable/label "Workout"
           :offerable/icon "💪"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.1
                                        :citizen/preference.social-activity 0.2
                                        :citizen/preference.physical-activity 0.8
                                        :citizen/preference.intellectual-activity 0.0}
           :offerable/capacity 15
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/var [{:var/id :var/entry-fee
                            :var/label "Entry Fee"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/from-citizen :resource/money :var/entry-fee]
            [:effect.direction/to-citizen :citizen/skill.fitness 0.01]
            [:effect.direction/to-citizen :citizen/mental-stress -0.05]
            [:effect.direction/to-citizen :citizen/physical-stress 0.02]
            [:effect.direction/from-self :resource/work 0.05]
            [:effect.direction/to-actor :resource/money :var/entry-fee]]}]}

        {:blueprint/id :improvement.type/library
         :blueprint/label "Library"
         :blueprint/icon "📚"
         :blueprint/description "A quiet place to read and learn"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 15000
         :blueprint/offerables
         [{:offerable/id :offer/library.reading
           :offerable/label "Reading"
           :offerable/icon "📖"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.2
                                        :citizen/preference.social-activity 0.0
                                        :citizen/preference.physical-activity 0.0
                                        :citizen/preference.intellectual-activity 0.8}
           :offerable/capacity 20
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/var [{:var/id :var/entry-fee
                            :var/label "Entry Fee"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/from-citizen :resource/money :var/entry-fee]
            [:effect.direction/to-citizen :citizen/skill.intellect 0.01]
            [:effect.direction/to-citizen :citizen/mental-stress -0.05]
            [:effect.direction/to-actor :resource/money :var/entry-fee]]}]}

        {:blueprint/id :improvement.type/pub
         :blueprint/label "Pub"
         :blueprint/icon "🍺"
         :blueprint/description "Citizens socialize over a pint"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 15000
         :blueprint/stocks [{:stock/resource :resource/work
                            :stock/decay 0.03}]
         :blueprint/offerables
         [{:offerable/id :offer/pub.job
           :offerable/label "Job"
           :offerable/icon "💼"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.0
                                        :citizen/preference.social-activity 0.7
                                        :citizen/preference.physical-activity 0.2
                                        :citizen/preference.intellectual-activity 0.1}
           :offerable/capacity 2
           :offerable/time-shifts #{:time-shift/evening}
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.1
                                                  :citizen/skill.fitness 0.2
                                                  :citizen/skill.social 0.7}
           :offerable/var [{:var/id :var/job-rate
                            :var/label "Job Rate"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/money :var/job-rate]
            [:effect.direction/to-citizen :citizen/physical-stress 0.01]
            [:effect.direction/to-citizen :citizen/mental-stress 0.03]
            [:effect.direction/to-self :resource/work 1]
            [:effect.direction/from-actor :resource/money :var/job-rate]]}
          {:offerable/id :offer/pub.night-out
           :offerable/label "A Night Out"
           :offerable/icon "🍻"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.1
                                        :citizen/preference.social-activity 0.8
                                        :citizen/preference.physical-activity 0.1
                                        :citizen/preference.intellectual-activity 0.1}
           :offerable/capacity 20
           :offerable/time-shifts #{:time-shift/evening}
           :offerable/var [{:var/id :var/drink-price
                            :var/label "Drink Price"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/from-citizen :resource/money :var/drink-price]
            [:effect.direction/to-citizen :citizen/mental-stress -0.1]
            [:effect.direction/to-citizen :citizen/skill.social 0.01]
            [:effect.direction/to-citizen :citizen/physical-stress 0.02]
            [:effect.direction/from-self :resource/work 0.1]
            [:effect.direction/to-actor :resource/money :var/drink-price]]}]}

        {:blueprint/id :improvement.type/spa
         :blueprint/label "Spa"
         :blueprint/icon "🧖"
         :blueprint/description "Deep relaxation for body and mind"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 30000
         :blueprint/stocks [{:stock/resource :resource/work
                            :stock/decay 0.03}]
         :blueprint/offerables
         [{:offerable/id :offer/spa.job
           :offerable/label "Job"
           :offerable/icon "💼"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.1
                                        :citizen/preference.social-activity 0.4
                                        :citizen/preference.physical-activity 0.4
                                        :citizen/preference.intellectual-activity 0.1}
           :offerable/capacity 2
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/skill-productivity-weights {:citizen/skill.intellect 0.2
                                                  :citizen/skill.fitness 0.4
                                                  :citizen/skill.social 0.4}
           :offerable/var [{:var/id :var/job-rate
                            :var/label "Job Rate"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/to-citizen :resource/money :var/job-rate]
            [:effect.direction/to-citizen :citizen/physical-stress 0.01]
            [:effect.direction/to-citizen :citizen/mental-stress 0.02]
            [:effect.direction/to-self :resource/work 1]
            [:effect.direction/from-actor :resource/money :var/job-rate]]}
          {:offerable/id :offer/spa.treatment
           :offerable/label "Spa Treatment"
           :offerable/icon "💆"
           :offerable/activity-weights {:citizen/preference.spiritual-activity 0.7
                                        :citizen/preference.social-activity 0.1
                                        :citizen/preference.physical-activity 0.3
                                        :citizen/preference.intellectual-activity 0.0}
           :offerable/capacity 8
           :offerable/time-shifts #{:time-shift/morning
                                    :time-shift/afternoon
                                    :time-shift/evening}
           :offerable/var [{:var/id :var/treatment-price
                            :var/label "Treatment Price"
                            :var/unit [:/ :resource/money :resource/time]}]
           :offerable/effects
           [[:effect.direction/from-citizen :resource/time 1]
            [:effect.direction/from-citizen :resource/money :var/treatment-price]
            [:effect.direction/to-citizen :citizen/physical-stress -0.2]
            [:effect.direction/to-citizen :citizen/mental-stress -0.1]
            [:effect.direction/from-self :resource/work 0.25]
            [:effect.direction/to-actor :resource/money :var/treatment-price]]}]}

        {:blueprint/id :improvement.type/monument
         :blueprint/label "Monument"
         :blueprint/icon "🗿"
         :blueprint/description "It's not good for anything, but looks cool I guess?"
         :blueprint/user-buildable? true
         :blueprint/placements #{:placement/land}
         :blueprint/price 500000
         :blueprint/offerables []}
        ]
       (types/key-by :blueprint/id)))

(malli/assert [:map-of :keyword types/Blueprint] blueprints)
#_(malli.error/humanize (malli/explain [:map-of :keyword types/Blueprint] blueprints))

(def offerables
  (->> blueprints
       vals
       (mapcat :blueprint/offerables)
       (types/key-by :offerable/id)))

(def offerable-id->order
  (->> blueprints
       vals
       (mapcat :blueprint/offerables)
       (map :offerable/id)
       (map-indexed (fn [index offerable-id] [offerable-id index]))
       (into {})))

(def offerable-id->blueprint
  (->> blueprints
       vals
       (mapcat (fn [blueprint]
                 (->> (:blueprint/offerables blueprint)
                      (map (fn [offerable]
                             [(:offerable/id offerable) blueprint])))))
       (into {})))

(defn lot-placement
  [lot]
  (if (biome/water? (:lot/elevation lot))
    :placement/water
    :placement/land))

(defn blueprint-stock
  [improvement-type resource]
  (->> (:blueprint/stocks (blueprints improvement-type))
       (some (fn [stock]
               (when (= resource (:stock/resource stock))
                 stock)))))

(defn stock-decay
  [improvement-type resource]
  (:stock/decay (blueprint-stock improvement-type resource)))

(defn stock-regrowth
  [improvement-type resource]
  (:stock/regrowth (blueprint-stock improvement-type resource)))

(defn regrowing-stock-resources
  [improvement-type]
  (->> (:blueprint/stocks (blueprints improvement-type))
       (filter :stock/regrowth)
       (map :stock/resource)))

(def regrowing-improvement-types
  (->> (vals blueprints)
       (filter (fn [blueprint]
                 (some :stock/regrowth (:blueprint/stocks blueprint))))
       (map :blueprint/id)
       set))

(defn improvement-environment
  [improvement-type]
  (->> (:blueprint/offerables (blueprints improvement-type))
       (some :offerable/environment)))

(defn stock-capacity
  "##Inf when the blueprint sets no capacity"
  [improvement-type resource]
  (or (:stock/capacity (blueprint-stock improvement-type resource))
      ##Inf))

(defn stock-role
  [improvement-type resource]
  (:stock/role (blueprint-stock improvement-type resource)))

(defn placeable?
  [improvement-type lot]
  (contains? (:blueprint/placements (blueprints improvement-type))
             (lot-placement lot)))

(defn offer-active?
  "Var-less offers are always active; offers with vars are active once an amount is set."
  [offer]
  (or (some? (:offer/amount offer))
      (empty? (:offerable/var (offerables (:offer/type offer))))))

(def citizen-attributes
  {:citizen/physical-stress {:citizen-attribute/icon "😰"
                         :citizen-attribute/label "physical stress"}
   :citizen/mental-stress {:citizen-attribute/icon "🤯"
                       :citizen-attribute/label "mental stress"}
   :citizen/skill.intellect {:citizen-attribute/icon "🧠"
                         :citizen-attribute/label "intellect"}
   :citizen/skill.fitness {:citizen-attribute/icon "💪"
                       :citizen-attribute/label "fitness"}
   :citizen/skill.social {:citizen-attribute/icon "🗣️"
                      :citizen-attribute/label "social"}})

(def skill->talent
  {:citizen/skill.intellect :citizen/talent.intellect
   :citizen/skill.fitness :citizen/talent.fitness
   :citizen/skill.social :citizen/talent.social})

(defn resolve-effect-amount
  [offer [_direction _target amount]]
  (if (keyword? amount)
    ;; offerables currently have at most one var, so the offer's amount is its value
    (or (:offer/amount offer) 0)
    amount))

(defn effect-sum
  [offer direction target]
  (->> (:offerable/effects (offerables (:offer/type offer)))
       (filter (fn [[effect-direction effect-target _]]
                 (and (= direction effect-direction)
                      (= target effect-target))))
       (map (fn [effect]
              (resolve-effect-amount offer effect)))
       (reduce + 0)))

(defn shelter-offer?
  [offer]
  (pos? (effect-sum offer :effect.direction/to-citizen :resource/shelter)))

(defn offer-category
  [offer]
  (let [offerable (offerables (:offer/type offer))
        direction-targets (->> (:offerable/effects offerable)
                               (map (fn [[direction target _amount]]
                                      [direction target]))
                               set)]
    (cond
      ;; before food-sale: a job can pay citizens in food
      (contains? direction-targets [:effect.direction/from-citizen :resource/time])
      :offer.category/time
      (contains? direction-targets [:effect.direction/to-citizen :resource/food])
      :offer.category/food-sale
      :else
      :offer.category/other)))

(defn offer-exchange-resource
  "The non-money resource an offer trades (food for a farm job, shelter for a rental, ...)"
  [offerable]
  (->> (:offerable/effects offerable)
       (keep (fn [[direction target _amount]]
               (when (and (contains? #{:effect.direction/from-actor
                                       :effect.direction/to-actor
                                       :effect.direction/to-citizen} direction)
                          (contains? types/resources target)
                          (not= :resource/money target))
                 target)))
       first))
