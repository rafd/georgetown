(ns georgetown.sim.types)

(defn key-by [f coll]
  (->> coll
       (map (juxt f identity))
       (into {})))

(def resources
  (->> [{:resource/id :resource/citizen
         :resource/icon "👤"
         :resource/label "citizen"
         :resource/unit-label "citizen"
         :resource/description "The island's citizens"}
        {:resource/id :resource/joy
         :resource/icon "😀"
         :resource/label "joy"
         :resource/unit-label "joy"
         :resource/description "The island's citizens' happiness"}
        {:resource/id :resource/time
         :resource/icon "⏱️"
         :resource/label "time"
         :resource/unit-label "shift"
         :resource/description "A shift; 4 shifts in a day (morning, afternoon, evening, night)"}

        {:resource/id :resource/food
         :resource/icon "🥕"
         :resource/label "food"
         :resource/unit-label "meal"
         :resource/description "1 meal for 1 person"}
        {:resource/id :resource/shelter
         :resource/icon "🛌"
         :resource/label "shelter"
         :resource/unit-label "night"
         :resource/description "1 day of shelter for 1 person"}
        {:resource/id :resource/money
         :resource/icon "💰"
         :resource/label "money"
         :resource/unit-label "dollar"
         :resource/description "currency, exchanged for other goods"}
        {:resource/id :resource/labour
         :resource/icon "👷"
         :resource/label "labour"
         :resource/unit-label "hour"
         :resource/description "1 shift of job time by 1 person"}
        {:resource/id :resource/work
         :resource/icon "🛠"
         :resource/label "work"
         :resource/unit-label "unit"
         :resource/description "Output of job time, scaled by productivity; services use it"}
        {:resource/id :resource/wild-food
         :resource/icon "🌿"
         :resource/label "wild food"
         :resource/unit-label "meal"
         :resource/description "Food in the wild; foraging and fishing take it, it regrows by season"}
        {:resource/id :resource/stone
         :resource/icon "🪨"
         :resource/label "stone"
         :resource/unit-label "tonne"
         :resource/description "Sand, gravel and stone aggregates; used in construction"}
        {:resource/id :resource/ore
         :resource/icon "⛓️"
         :resource/label "ore"
         :resource/unit-label "tonne"
         :resource/description "Iron and steel; used in construction"}
        {:resource/id :resource/wood
         :resource/icon "🪵"
         :resource/label "wood"
         :resource/unit-label "tonne"
         :resource/description "Timber; used in construction"}]
       (key-by :resource/id)))

(def Resource
  (into [:enum] (keys resources)))

(def CitizenAttribute
  [:enum
   :citizen/physical-stress
   :citizen/mental-stress
   :citizen/skill.intellect
   :citizen/skill.fitness
   :citizen/skill.social])

(def VarId [:qualified-keyword {:namespace :var}])

(def PosInt pos-int?)

(def material-resources
  #{:resource/stone
    :resource/ore
    :resource/wood})

(def ImprovementStatus
  [:enum
   :improvement.status/construction
   :improvement.status/active
   :improvement.status/demolition])

(def BlueprintCategory
  [:enum
   :category/housing
   :category/food
   :category/materials
   :category/leisure
   :category/civic
   :category/wild])

(def NonNegInt nat-int?)

(def Blueprint
  [:map {:closed true}
   [:blueprint/id [:qualified-keyword {:namespace :improvement.type}]]
   [:blueprint/label :string]
   [:blueprint/icon :string]
   [:blueprint/description :string]
   [:blueprint/user-buildable? :boolean]
   [:blueprint/placements [:set [:enum :placement/land :placement/water]]]
   [:blueprint/category BlueprintCategory]
   ;; money paid up front; producers of materials cost money only, so actors can bootstrap
   [:blueprint/price {:optional true} NonNegInt]
   ;; absent = built instantly (homesteads, wild)
   [:blueprint/construction {:optional true}
    [:map {:closed true}
     [:construction/work PosInt]
     [:construction/crew PosInt]
     [:construction/materials [:map-of (into [:enum] material-resources) PosInt]]]]
   [:blueprint/stocks {:optional true}
    [:vector
     [:map {:closed true}
      [:stock/resource Resource]
      [:stock/decay {:optional true} [:double {:min 0 :max 1}]]
      [:stock/capacity {:optional true} [:double {:min 0}]]
      ;; per-tick share of the gap to the site's capacity that regrows (see environment/wild-stock-capacity)
      [:stock/regrowth {:optional true} [:double {:min 0 :max 1}]]
      ;; logistics moves an actor's goods output -> storage -> input
      [:stock/role {:optional true} [:enum :stock.role/output :stock.role/storage :stock.role/input]]]]]
   [:blueprint/offerables
    [:vector
     [:and
      [:map {:closed true}
       [:offerable/id [:qualified-keyword {:namespace :offer}]]
       [:offerable/label :string]
       [:offerable/icon :string]
       [:offerable/capacity {:optional true} PosInt]
       ;; the improvement status in which the offer exists; absent = active
       [:offerable/status {:optional true} ImprovementStatus]
       [:offerable/time-shifts [:set [:enum
                                      :time-shift/morning
                                      :time-shift/afternoon
                                      :time-shift/evening
                                      :time-shift/night]]]
       ;; lot climate + terrain scale produced goods; absent = skill only
       ;; value is the dispatch key of environment/environment-factors (the factor model),
       ;; so jobs on the same lot can react differently (crops vs wild gathering, crop types)
       [:offerable/environment {:optional true} [:enum :environment/crops :environment/wild :environment/wild-water :environment/open-water
                                                    :environment/quarry :environment/forest :environment/ore]]
       ;; jobs have weights per skill
       ;; when combined with the skills of a specific citizen, they determine the productivity
       ;; also affect the rate at which citizen skills are improved (along with citizen talent for that skill)
       [:offerable/skill-productivity-weights {:optional true}
        [:map-of
         [:enum :citizen/skill.intellect :citizen/skill.social :citizen/skill.fitness]
         [:double {:min 0 :max 1}]]]
       ;; how much this offer satisfies each citizen activity preference (contributes to joy)
       [:offerable/activity-weights
        [:map-of
         [:enum
          :citizen/preference.spiritual-activity
          :citizen/preference.social-activity
          :citizen/preference.physical-activity
          :citizen/preference.intellectual-activity]
         [:double {:min 0 :max 1}]]]
       [:offerable/var
        [:vector
         [:map {:closed true}
          [:var/id VarId]
          [:var/label :string]
          [:var/unit [:tuple [:enum :/] Resource Resource]]]]]
       [:offerable/effects
        [:vector
         [:tuple
          [:enum
           :effect.direction/from-citizen
           :effect.direction/to-citizen
           :effect.direction/from-actor
           :effect.direction/to-actor
           :effect.direction/from-self
           :effect.direction/to-self]
          [:or Resource CitizenAttribute]
          [:or number? VarId]]]]]
      [:fn {:error/message "effect refers to a var not declared in :offerable/var"}
       (fn [{:offerable/keys [var effects]}]
         (let [declared-var-ids (->> var
                                     (map :var/id)
                                     set)]
           (->> effects
                (map (fn [[_direction _target amount]] amount))
                (filter keyword?)
                (every? declared-var-ids))))]]]]])
