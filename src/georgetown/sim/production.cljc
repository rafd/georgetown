(ns georgetown.sim.production
  (:require
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.environment :as environment]
    [georgetown.sim.time :as time]
    [georgetown.sim.types :as types]))

(def factor-labels
  {;; worker skills x the offerable's skill weights
   :factor/skill "Skill"
   ;; long-term fertility from annual mean temperature x moisture (humus, leaching, frozen ground)
   :factor/soil "Soil"
   ;; today's lot temperature (season + elevation) vs the crop's growing range
   :factor/temperature "Temperature"
   ;; lot rain; too dry = no growth, too wet = waterlogged
   :factor/moisture "Moisture"
   ;; today's day length (latitude + season)
   :factor/sun "Sun"
   ;; steepness to neighbour lots; steep = thin soil, hard to work
   :factor/slope "Slope"
   ;; flat land next to water (river/coast silt) gets the full value, other land less
   :factor/alluvial "Alluvial"
   ;; wild food from heat x water (law of the minimum), less under warm wet canopy, plus fishing on the coast
   :factor/wild "Wild food"
   ;; wild stock seasonal capacity: today's warmth vs the warmest time of year, with a floor
   :factor/season "Season"
   ;; shore fishing needs water next to land
   :factor/shore "Shore"
   ;; wild stock seasonal capacity (shore) and boat catch: yearly peak of wild fish, on a day set by the lot seed
   :factor/fish-run "Fish run"
   ;; wild stock / the lot's yearly peak capacity
   :factor/stock "Stock"})

(defn skill-productivity [citizen weights]
  (if (seq weights)
    (->> weights
         (map (fn [[skill weight]]
                (* (get citizen skill 0.0) weight)))
         (reduce +))
    1.0))

(defn island-lot-site
  "for when all island lots are in memory (client); the sim queries its db instead"
  [island lot]
  (environment/site {:site/latitude (:island/latitude island)
                     :site/lot lot
                     :site/neighbour-lots (environment/neighbour-lots
                                            (environment/lots-by-position (:island/lots island))
                                            lot)}))

(defn output-factors
  "ordered [[factor-kw value] ...] that scale an offer's produced goods (not money);
   skill and stock are omitted when nil; site + day are needed only for offerables with an environment"
  [{:production/keys [offerable skill site day stock]}]
  (cond-> []
    skill
    (conj [:factor/skill skill])
    (:offerable/environment offerable)
    (into (environment/environment-factors (:offerable/environment offerable) site day))
    stock
    (conj [:factor/stock stock])))

(defn stock-fill [amount capacity]
  (if (pos? capacity)
    (-> (/ amount capacity)
        (max 0.0)
        (min 1.0))
    0.0))

;; higher = closer to linear; lower = full yield until the stock is nearly gone
(def harvest-softness 0.3)

(defn stock-harvest-factor
  "saturating: 1.0 at full stock, 0.0 when empty"
  [fill]
  (/ (* fill (+ 1 harvest-softness))
     (+ fill harvest-softness)))

(defn wild-stock-harvest-factor
  "nil for improvement types without a regrowing stock"
  [{:keys [improvement-type stock-amount site]}]
  (when (seq (blueprints/regrowing-stock-resources improvement-type))
    (stock-harvest-factor
      (stock-fill stock-amount
                  (environment/wild-stock-capacity (blueprints/improvement-environment improvement-type) site)))))

(defn expected-wild-yield-factor
  "site richness x stock, without skill; nil for improvement types without a regrowing stock"
  [{:keys [improvement-type site] :as params}]
  (when-let [stock-factor (wild-stock-harvest-factor params)]
    (* stock-factor
       (environment/combined-factor
         (environment/environment-factors (blueprints/improvement-environment improvement-type) site 0)))))

(defn output-factor [params]
  (environment/combined-factor (output-factors params)))

(defn produced-effect? [[direction target _amount]]
  (and (contains? #{:effect.direction/to-citizen
                    :effect.direction/to-actor
                    :effect.direction/to-self}
                  direction)
       (contains? types/resources target)
       (not= :resource/money target)))

(defn output-breakdown
  "per worker-shift"
  [{:production/keys [offer offerable] :as params}]
  (let [factors (output-factors params)
        factor (environment/combined-factor factors)]
    {:production/factors factors
     :production/factor factor
     :production/outputs (->> (:offerable/effects offerable)
                              (filter produced-effect?)
                              (map (fn [[_direction target _amount :as effect]]
                                     (let [base-amount (blueprints/resolve-effect-amount offer effect)]
                                       {:output/resource target
                                        :output/base-amount base-amount
                                        :output/amount (* base-amount factor)}))))}))

(defn monthly-environment-factors
  "12 combined environment factors (no skill), for forecasts"
  [offerable site]
  (when-let [environment-type (:offerable/environment offerable)]
    (->> (environment/monthly-factors environment-type site)
         (map (fn [[_month factors]]
                (environment/combined-factor factors))))))

(defn current-day [island]
  (time/epoch->day-of-year (:island/epoch island)))

(rcf/tests
  "skill-productivity"
  (skill-productivity {:citizen/skill.fitness 0.5} {:citizen/skill.fitness 1.0}) := 0.5
  (skill-productivity {} {}) := 1.0

  "breakdown product matches output"
  (let [offerable (blueprints/offerables :offer/farm.job)
        lot {:lot/elevation 0.1
             :lot/moisture 0.4}
        site (environment/site {:site/latitude 30.0
                                :site/lot lot
                                :site/neighbour-lots [lot]})
        params {:production/offer {}
                :production/offerable offerable
                :production/skill 0.8
                :production/site site
                :production/day 172}
        {:production/keys [factors factor outputs]} (output-breakdown params)]
    [(= :factor/skill (ffirst factors))
     (= factor (output-factor params))
     (map :output/resource outputs)
     (= (:output/amount (first outputs))
        (* (:output/base-amount (first outputs)) factor))])
  := [true true [:resource/food] true]

  "stock harvest factor: full at full stock, nothing when empty, above linear between"
  [(stock-harvest-factor 1.0)
   (stock-harvest-factor 0.0)
   (> (stock-harvest-factor 0.5) 0.5)]
  := [1.0 0.0 true]

  "offerable without environment: only skill"
  (output-factors {:production/offerable (blueprints/offerables :offer/fish-farm.job)
                   :production/skill 0.5})
  := [[:factor/skill 0.5]])
