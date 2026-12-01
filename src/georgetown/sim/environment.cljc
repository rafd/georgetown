(ns georgetown.sim.environment
  (:require
    [hyperfiddle.rcf :as rcf]
    [georgetown.sim.biome :as biome]
    [georgetown.sim.climate :as climate]
    [georgetown.sim.time :as time]))

(defn piecewise-linear
  "points are [x y] with increasing x; flat outside the first and last point"
  [points value]
  (let [[first-x first-y] (first points)
        [last-x last-y] (last points)]
    (cond
      (<= value first-x)
      first-y
      (>= value last-x)
      last-y
      :else
      (->> (partition 2 1 points)
           (some (fn [[[x0 y0] [x1 y1]]]
                   (when (<= x0 value x1)
                     (+ y0 (* (- y1 y0)
                              (/ (- value x0) (- x1 x0)))))))))))

;; terrain

(def neighbour-offsets
  [[-1 0] [1 0] [0 -1] [0 1]])

(defn lots-by-position [lots]
  (->> lots
       (map (fn [lot]
              [[(:lot/x lot) (:lot/y lot)] lot]))
       (into {})))

(defn neighbour-lots [lots-by-position {:lot/keys [x y]}]
  (->> neighbour-offsets
       (keep (fn [[delta-x delta-y]]
               (get lots-by-position [(+ x delta-x) (+ y delta-y)])))))

(defn lot-distance-squared
  "0 when either lot is unknown"
  [from to]
  (if (and from
           to)
    (let [delta-x (- (:lot/x from) (:lot/x to))
          delta-y (- (:lot/y from) (:lot/y to))]
      (+ (* delta-x delta-x)
         (* delta-y delta-y)))
    0))

(defn lot-distance
  "straight-line distance; 0 when either lot is unknown"
  [from to]
  (Math/sqrt (lot-distance-squared from to)))

(defn slope
  "max elevation difference to a neighbour lot (1.0 = 4000 m)"
  [lot neighbour-lots]
  (->> neighbour-lots
       (map (fn [neighbour]
              (Math/abs (double (- (:lot/elevation lot) (:lot/elevation neighbour))))))
       (reduce max 0.0)))

(defn coastal? [neighbour-lots]
  (boolean (some (fn [neighbour]
                   (biome/water? (:lot/elevation neighbour)))
                 neighbour-lots)))

(defn shore?
  "water lot next to land"
  [lot neighbour-lots]
  (and (biome/water? (:lot/elevation lot))
       (boolean (some (fn [neighbour]
                        (not (biome/water? (:lot/elevation neighbour))))
                      neighbour-lots))))

;; site = season-independent properties of a lot

(defn site
  [{:site/keys [latitude lot neighbour-lots]}]
  (let [elevation (:lot/elevation lot)
        moisture (:lot/moisture lot)
        mean-temperature (climate/lot-mean-temperature latitude elevation)]
    {:site/latitude latitude
     :site/elevation elevation
     :site/moisture moisture
     :site/mean-temperature mean-temperature
     :site/water? (biome/water? elevation)
     :site/slope (slope lot neighbour-lots)
     :site/coastal? (coastal? neighbour-lots)
     :site/shore? (shore? lot neighbour-lots)
     :site/seed (:lot/seed lot)}))

;; sites do not change during play (only latitude + lot terrain);
;; opportunity to cache
(defn island-sites
  "lot id -> site"
  [island lots]
  (let [latitude (:island/latitude island)
        by-position (lots-by-position lots)]
    (->> lots
         (map (fn [lot]
                [(:lot/id lot)
                 (site {:site/latitude latitude
                        :site/lot lot
                        :site/neighbour-lots (neighbour-lots by-position lot)})]))
         (into {}))))

;; factors

(defmulti environment-factors
  "returns ordered [[factor-kw value] ...]"
  (fn [environment _site _day]
    environment))

(defn combined-factor [factors]
  (->> factors
       (map second)
       (reduce * 1.0)))

(defn monthly-factors
  "for forecasts; 12 entries of [month factors]"
  [environment site]
  (->> (range 12)
       (map (fn [month]
              [month (environment-factors environment site (time/mid-month-day-of-year month))]))))

(defn annual-mean-factor [environment site]
  (let [monthly (->> (monthly-factors environment site)
                     (map (fn [[_month factors]]
                            (combined-factor factors))))]
    (/ (reduce + monthly)
       (count monthly))))

;; crops
;; each factor is at most 1.0, so the best lot gives the full base output

;; soil = what climate gives over a long time (zonal soil)
;; annual mean C -> fertility; cold = frozen / slow humus, hot = fast weathering
(def soil-temperature-curve
  [[1 0.2] [8 0.5] [12 1.0] [20 1.0] [27 0.7]])

;; moisture -> fertility; dry = thin / salty, wet = rain washes nutrients out
(def soil-leaching-curve
  [[0.0 0.7] [0.2 1.0] [0.4 1.0] [1.0 0.6]])

(defn soil-fertility [mean-temperature moisture]
  (* (piecewise-linear soil-temperature-curve mean-temperature)
     (piecewise-linear soil-leaching-curve moisture)))

;; degrees C -> factor
(def crop-temperature-curve
  [[5 0.0] [15 1.0] [27 1.0] [38 0.0]])

;; moisture -> factor; very wet = waterlogged
(def crop-moisture-curve
  [[0.0 0.0] [0.15 1.0] [0.75 1.0] [1.0 0.6]])

;; sun hours -> factor
(def crop-full-sun-hours 13.2)
(def crop-minimum-sun-factor 0.3)

;; slope -> factor; land slope median ~0.1, p90 ~0.28
(def crop-slope-curve
  [[0.05 1.0] [0.4 0.3]])

;; flat land next to water is best; other land gets less
(def alluvial-max-slope 0.05)
(def non-alluvial-factor 0.85)

(defn crop-sun-factor [latitude day]
  (-> (/ (climate/sun-hours latitude day) crop-full-sun-hours)
      (max crop-minimum-sun-factor)
      (min 1.0)))

(defn alluvial-factor [{:site/keys [slope coastal?]}]
  (if (and coastal?
           (<= slope alluvial-max-slope))
    1.0
    non-alluvial-factor))

(defmethod environment-factors :environment/crops
  [_ {:site/keys [latitude elevation moisture mean-temperature slope water?] :as site} day]
  [[:factor/soil (if water?
                   0.0
                   (soil-fertility mean-temperature moisture))]
   [:factor/temperature (piecewise-linear crop-temperature-curve
                                          (climate/lot-temperature latitude day elevation))]
   [:factor/moisture (piecewise-linear crop-moisture-curve moisture)]
   [:factor/sun (crop-sun-factor latitude day)]
   [:factor/slope (piecewise-linear crop-slope-curve slope)]
   [:factor/alluvial (alluvial-factor site)]])

;; wild food (foraging, hunting, fishing)
;; land: law of the minimum on heat and water (as Miami NPP model),
;; times the edible part (closed warm canopy = most growth is wood;
;; open land feeds grazers, which hunters eat)

;; degrees C -> factor
(def wild-warmth-curve
  [[-5 0.0] [20 1.0]])

(def wild-dry-moisture 0.05)
(def wild-moisture-steepness 4.0)

(defn wild-warmth [temperature]
  (piecewise-linear wild-warmth-curve temperature))

(defn wild-wetness [moisture]
  (let [saturation (fn [value]
                     (- 1 (Math/exp (* (- wild-moisture-steepness)
                                       (- value wild-dry-moisture)))))]
    (-> (/ (saturation moisture)
           (saturation 1.0))
        (max 0.0)
        (min 1.0))))

(defn smoothstep [edge-0 edge-1 value]
  (let [position (-> (/ (- value edge-0) (- edge-1 edge-0))
                     (max 0.0)
                     (min 1.0))]
    (* position position (- 3 (* 2 position)))))

(def wild-canopy-penalty 0.35)

(defn wild-edible-fraction [mean-temperature moisture]
  (let [warm (piecewise-linear [[15 0.0] [25 1.0]] mean-temperature)
        canopy (* warm (smoothstep 0.6 0.9 moisture))]
    (- 1 (* wild-canopy-penalty canopy))))

;; min, not product: cold and dry together are not penalized twice
(defn wild-land-yield [mean-temperature moisture]
  (* (min (wild-warmth mean-temperature)
          (wild-wetness moisture))
     (wild-edible-fraction mean-temperature moisture)))

;; coastal foragers had the highest densities (fish, shellfish)
(def wild-coast-yield 0.5)

(defn wild-yield [{:site/keys [mean-temperature moisture coastal? water?]}]
  (if water?
    0.0
    (let [land (wild-land-yield mean-temperature moisture)]
      (if coastal?
        (- 1 (* (- 1 land) (- 1 wild-coast-yield)))
        land))))

;; worst-month share of peak; winter hunting, roots and nuts
(def wild-minimum-season-factor 0.3)

;; current warmth relative to the lot's warmest month; tropics barely change
(defn wild-season-factor [{:site/keys [latitude elevation]} day]
  (let [warmest (wild-warmth (climate/lot-warmest-temperature latitude elevation))]
    (if (pos? warmest)
      (-> (/ (wild-warmth (climate/lot-temperature latitude day elevation))
             warmest)
          (max wild-minimum-season-factor)
          (min 1.0))
      wild-minimum-season-factor)))

(defmethod environment-factors :environment/wild
  [_ site _day]
  [[:factor/wild (wild-yield site)]])

;; lot seed

;; a phase on a circle, so mod has no seam;
;; to use as a magnitude, read via cosine (rotation 0.5 = anti-correlated)
(defn rotate-seed [seed turns]
  (mod (+ seed turns) 1.0))

;; wild fishing: fish runs (spawning, migration) peak once a year,
;; on a day set by the lot seed (neighbours peak at similar times)

(def fish-run-rotation 0.0)

;; higher = shorter peak
(def fish-run-sharpness 3)

;; absolute latitude -> off-season share of peak; tropical seas change little
(def fish-run-floor-curve
  [[0 0.4] [45 0.1]])

(defn fish-run-peak-day [seed]
  (* (rotate-seed seed fish-run-rotation) time/days-per-year))

(defn fish-run-factor [{:site/keys [seed latitude]} day]
  (let [floor (piecewise-linear fish-run-floor-curve (abs latitude))
        angle (/ (* 2 Math/PI (- day (fish-run-peak-day seed)))
                 time/days-per-year)
        shape (Math/pow (/ (+ 1 (Math/cos angle)) 2) fish-run-sharpness)]
    (+ floor (* (- 1 floor) shape))))

;; shore fishing (citizens): shellfish and fish near land
(defmethod environment-factors :environment/wild-water
  [_ {:site/keys [shore?]} _day]
  [[:factor/shore (if shore? 1.0 0.0)]])

;; boats: any water
(defmethod environment-factors :environment/open-water
  [_ site day]
  [[:factor/fish-run (fish-run-factor site day)]])

;; materials

;; stone: rock outcrops on steep and high land; beaches give sand
(def quarry-slope-curve
  [[0.0 0.3] [0.3 1.0]])

(def quarry-elevation-curve
  [[0.0 0.5] [0.5 1.0]])

(def quarry-sand-factor 0.6)

(defmethod environment-factors :environment/quarry
  [_ {:site/keys [slope elevation coastal? water?]} _day]
  [[:factor/rock (cond
                   water? 0.0
                   coastal? (max quarry-sand-factor
                                 (piecewise-linear quarry-slope-curve slope))
                   :else (piecewise-linear quarry-slope-curve slope))]
   [:factor/elevation (piecewise-linear quarry-elevation-curve elevation)]])

;; wood: trees need warmth and water, as wild growth does
(defmethod environment-factors :environment/forest
  [_ {:site/keys [mean-temperature moisture water?]} _day]
  [[:factor/forest (if water?
                     0.0
                     (min (wild-warmth mean-temperature)
                          (wild-wetness moisture)))]])

;; ore: sparse deposits, set by the lot seed (neighbours share deposits)
(def ore-rotation 0.37)
(def ore-deposit-edge-0 0.85)
(def ore-deposit-edge-1 0.97)

(def ore-elevation-curve
  [[0.0 0.4] [0.5 1.0]])

(defn ore-deposit [seed]
  (let [closeness (/ (+ 1 (Math/cos (* 2 Math/PI (rotate-seed seed ore-rotation))))
                     2)]
    (smoothstep ore-deposit-edge-0 ore-deposit-edge-1 closeness)))

(defmethod environment-factors :environment/ore
  [_ {:site/keys [seed elevation water?]} _day]
  [[:factor/deposit (if water?
                      0.0
                      (ore-deposit seed))]
   [:factor/elevation (piecewise-linear ore-elevation-curve elevation)]])

;; wild stock: foraging and shore fishing take from a lot's stock;
;; the stock moves toward a seasonal capacity, so it regrows in season and dies back off-season

(def wild-stock-base-capacity 200.0)

(defn wild-stock-capacity
  "the yearly peak; richer sites hold more; wild environment factors do not depend on the day"
  [environment site]
  (* wild-stock-base-capacity
     (combined-factor (environment-factors environment site 0))))

(defmulti stock-season-factors
  "returns ordered [[factor-kw value] ...] that scale a wild stock's capacity for the day"
  (fn [environment _site _day]
    environment))

(defmethod stock-season-factors :environment/wild
  [_ site day]
  [[:factor/season (wild-season-factor site day)]])

(defmethod stock-season-factors :environment/wild-water
  [_ site day]
  [[:factor/fish-run (fish-run-factor site day)]])

(defn seasonal-wild-stock-capacity
  [environment site day]
  (* (wild-stock-capacity environment site)
     (combined-factor (stock-season-factors environment site day))))

(defn wild-stock-change
  "linear toward the seasonal capacity; negative above it"
  [{:keys [environment site day rate amount]}]
  (* rate
     (- (seasonal-wild-stock-capacity environment site day)
        amount)))

(rcf/tests
  "lot-distance"
  (lot-distance {:lot/x 1 :lot/y 2} {:lot/x 4 :lot/y 6}) := 5.0
  (lot-distance nil {:lot/x 4 :lot/y 0}) := 0.0
  (lot-distance-squared {:lot/x 1 :lot/y 2} {:lot/x 4 :lot/y 0}) := 13

  "piecewise-linear"
  (piecewise-linear crop-temperature-curve 0) := 0.0
  (piecewise-linear crop-temperature-curve 10) := 0.5
  (piecewise-linear crop-temperature-curve 20) := 1.0
  (piecewise-linear crop-moisture-curve 2) := 0.6

  "site from neighbours"
  (let [lots [{:lot/id 1 :lot/x 0 :lot/y 0 :lot/elevation 0.0 :lot/moisture 1.0}
              {:lot/id 2 :lot/x 1 :lot/y 0 :lot/elevation 0.01 :lot/moisture 0.3}
              {:lot/id 3 :lot/x 2 :lot/y 0 :lot/elevation 0.04 :lot/moisture 0.3}]
        sites (island-sites {:island/latitude 10.0} lots)]
    [(:site/coastal? (sites 2))
     (:site/coastal? (sites 3))
     (:site/water? (sites 1))
     (alluvial-factor (sites 2))
     (alluvial-factor (sites 3))
     (:site/shore? (sites 1))
     (:site/shore? (sites 2))])
  := [true false true 1.0 non-alluvial-factor true false]

  "wild-water: only shore water"
  (let [lot-site (fn [elevation neighbour-elevation]
                   (site {:site/latitude 10.0
                          :site/lot {:lot/elevation elevation
                                     :lot/moisture 1.0
                                     :lot/seed 0.5}
                          :site/neighbour-lots [{:lot/elevation neighbour-elevation
                                                 :lot/moisture 1.0}]}))]
    [(annual-mean-factor :environment/wild-water (lot-site 0.0 0.0))
     (pos? (annual-mean-factor :environment/wild-water (lot-site 0.0 0.1)))])
  := [0.0 true]

  "soil: temperate + medium moisture is best"
  (soil-fertility 15 0.3) := 1.0
  (< (soil-fertility 25 0.95) 0.5) := true
  (< (soil-fertility 3 0.5) 0.3) := true

  "temperate medium-moisture land beats hot wet land"
  (let [flat-site (fn [elevation moisture]
                    (let [lot {:lot/elevation elevation
                               :lot/moisture moisture}]
                      (site {:site/latitude 10.0
                             :site/lot lot
                             :site/neighbour-lots [lot lot lot lot]})))]
    (> (annual-mean-factor :environment/crops (flat-site 0.3 0.3))
       (* 1.5 (annual-mean-factor :environment/crops (flat-site 0.01 0.95)))))
  := true

  "wild: deserts give nothing, rainforest less than savanna, coast adds fishing"
  (wild-land-yield 25 0.05) := 0.0
  (< (wild-land-yield 26 0.9) (wild-land-yield 25 0.45)) := true
  (< (wild-land-yield 0 0.5) 0.25) := true
  (wild-yield {:site/mean-temperature 25
               :site/moisture 0.05
               :site/coastal? true
               :site/water? false})
  := wild-coast-yield

  "wild: winter has less, but never below the floor"
  (let [site {:site/latitude 40.0
              :site/elevation 0.1}]
    [(wild-season-factor site 202)
     (wild-season-factor site 20)])
  := [1.0 wild-minimum-season-factor]

  "wild stock: capacity follows the site and season; the stock moves toward it"
  (let [site {:site/mean-temperature 25
              :site/moisture 0.05
              :site/coastal? true
              :site/water? false
              :site/latitude 40.0
              :site/elevation 0.1}
        change (fn [day amount]
                 (wild-stock-change {:environment :environment/wild
                                     :site site
                                     :day day
                                     :rate 0.1
                                     :amount amount}))
        capacity (* wild-stock-base-capacity wild-coast-yield)]
    [(wild-stock-capacity :environment/wild site)
     (seasonal-wild-stock-capacity :environment/wild site 202)
     (seasonal-wild-stock-capacity :environment/wild site 20)
     (change 202 0.0)
     (change 202 capacity)
     (neg? (change 20 capacity))])
  := [(* wild-stock-base-capacity wild-coast-yield)
      (* wild-stock-base-capacity wild-coast-yield)
      (* wild-stock-base-capacity wild-coast-yield wild-minimum-season-factor)
      (* 0.1 wild-stock-base-capacity wild-coast-yield)
      0.0
      true]

  "fish run: full at the peak day, floor half a year later"
  (let [site {:site/seed 0.5
              :site/latitude 45.0}
        peak-day (fish-run-peak-day 0.5)]
    [(fish-run-factor site peak-day)
     (fish-run-factor site (+ peak-day (/ time/days-per-year 2)))])
  := [1.0 0.1]

  "fish run: different seeds peak on different days"
  (let [peak-factor (fn [seed day]
                      (fish-run-factor {:site/seed seed
                                        :site/latitude 45.0}
                                       day))]
    (> (peak-factor 0.1 (fish-run-peak-day 0.1))
       (peak-factor 0.6 (fish-run-peak-day 0.1))))
  := true

  "fish run: tropical seas change less"
  (let [trough-factor (fn [latitude]
                        (fish-run-factor {:site/seed 0.0
                                          :site/latitude latitude}
                                         (/ time/days-per-year 2)))]
    (> (trough-factor 0.0) (trough-factor -40.0)))
  := true

  "ore: deposits only near the deposit phase"
  (ore-deposit (- 1.0 ore-rotation)) := 1.0
  (ore-deposit (- 0.5 ore-rotation)) := 0.0

  "quarry: steep land beats flat land"
  (> (combined-factor (environment-factors :environment/quarry
                                           {:site/slope 0.3
                                            :site/elevation 0.3}
                                           0))
     (combined-factor (environment-factors :environment/quarry
                                           {:site/slope 0.0
                                            :site/elevation 0.3}
                                           0)))
  := true

  "rotate-seed wraps"
  (rotate-seed 0.75 0.5) := 0.25

  "factors are at most 1.0"
  (->> (for [environment [:environment/crops
                          :environment/wild
                          :environment/wild-water
                          :environment/open-water
                          :environment/quarry
                          :environment/forest
                          :environment/ore]
             latitude [-60 -30 0 30 60]
             moisture [0.0 0.3 1.0]
             elevation [0.0 0.01 0.3 0.8]
             seed [0.0 0.3 0.99]
             day (range 0 365 30)
             :let [lot {:lot/elevation elevation
                        :lot/moisture moisture
                        :lot/seed seed}]]
         (environment-factors environment
                              (site {:site/latitude latitude
                                     :site/lot lot
                                     :site/neighbour-lots [lot]})
                              day))
       (mapcat (fn [factors]
                 (map second factors)))
       (every? (fn [value]
                 (<= 0.0 value 1.0))))
  := true)
