(ns georgetown.client.ui.common
  (:require
    [clojure.string :as string]
    [bloom.commons.fontawesome :as fa]
    [georgetown.sim.blueprints :as blueprints]
    [georgetown.sim.types :as types]
    [georgetown.client.state :as state]))

(defn pie [opts percent]
  [:svg (-> opts
            (assoc :height 20 :width 20 :view-box "0 0 20 20")
            (dissoc :bg-color :fg-color))
   [:circle {:cx 10
             :cy 10
             :r 10
             :fill (or (:bg-color opts) "black")}]
   [:circle {:cx 10
             :cy 10
             :r 5
             :fill "transparent"
             :stroke (or (:fg-color opts) "white")
             :stroke-width 10
             :transform "rotate(-90) translate(-20)"
             :stroke-dasharray (str (* 31.4 percent) " 31.4")}]])

(defn progress-bar
  [{:keys [fraction color]}]
  [:div {:tw "h-1 w-full bg-gray-300 rounded overflow-hidden"}
   [:div {:tw "h-full"
          :style {:width (str (* 100 (-> fraction (max 0) (min 1))) "%")
                  :background-color (or color "#d97706")}}]])

(defn format [n fraction-digits]
  (when n
    (.toLocaleString
      n
      "en-US"
      #js {:minimumFractionDigits fraction-digits
           :maximumFractionDigits fraction-digits})))

(defn citizen-display-name
  [citizen]
  (or (:citizen/name citizen)
      (subs (str (:citizen/id citizen)) 0 8)))

(defn raw-icons
  [icons]
  (into [:<>]
        (interpose [:span {:style {:font-size "0.6em"}} " / "]
                   (for [icon icons]
                     ^{:key icon}
                     [:span {:style {:font-size "0.65em"}}
                      icon]))))

(defn label-with-info
  [label description]
  [:div {:tw "flex items-center gap-1"
         :title description}
   label
   [fa/fa-info-circle-solid {:tw "w-0.75em w-0.75em text-gray-400"}]])

(def shift-positions
  [[:time-shift/morning [4 10]]
   [:time-shift/afternoon [10 4]]
   [:time-shift/evening [16 10]]
   [:time-shift/night [10 16]]])

(defn shift-indicator
  [shifts]
  [:svg {:width "1em"
         :height "1em"
         :view-box "0 0 20 20"}
   [:title (->> shift-positions
                (map first)
                (filter shifts)
                (map name)
                (string/join ", "))]
   (for [[shift [x y]] shift-positions]
     ^{:key shift}
     [:circle {:cx x
               :cy y
               :r 3.5
               :fill (if (contains? shifts shift)
                       "black"
                       "#ddd")}])])

(defn last-activity-view
  [activity]
  (if-let [offerable (blueprints/offerables activity)]
    (let [blueprint (blueprints/offerable-id->blueprint activity)]
      [:span {:title (str (:blueprint/label blueprint) ": " (:offerable/label offerable))}
       (:blueprint/icon blueprint) (:offerable/icon offerable)])
    [:span {:tw "text-gray-400"
            :title "most recent activity"}
     (if (= :activity/idle activity)
       "idle"
       "—")]))

(defn resource-icon
  [resource-id]
  (when resource-id
    (let [resource (types/resources resource-id)]
      [:span {:title (name resource-id)}
       (:resource/icon resource)])))

(defn resource-icons
  [resource-ids]
  [raw-icons
   (for [resource-id resource-ids]
     [resource-icon resource-id])])

(defn value
  [v]
  [:span {:tw "tabular-nums"
          :style {:font-size "0.65em"}}
   v])

(defn value-with-icon
  [v icon?s]
  [:div {:tw "inline-flex items-center gap-1"}
   [value v]
   [raw-icons (if (list? icon?s)
                icon?s
                (list icon?s))]])

(defn resource-amount
  [amount sig-figs resource-id?s]
  [value-with-icon
   (if amount
     (format amount sig-figs)
     "?")
   [resource-icons
    (if (list? resource-id?s)
      resource-id?s
      (list resource-id?s))]])

(defn resource-amount-of-max
  [amount max-amount sig-figs resource-id]
  [value-with-icon
   (str (format amount sig-figs) " / " (format max-amount 0))
   [resource-icons (list resource-id)]])

(defn button [opts & content]
  [:button (assoc opts
             :tw "bg-gray-500 text-white px-1 inline-flex items-center whitespace-nowrap disabled:opacity-50 disabled:cursor-not-allowed")
   (into [:<>]
         content)])

(defn login-button []
  [button {:on-click (fn []
                       ;; temporary authentication method
                       (let [email (js/prompt "Enter a long random string (but save it somewhere if you want to log back in).")]
                         (-> (state/exec! :command/alpha.authenticate-user!
                                          {:email (str email "@example.com")
                                           :url js/location.pathname})
                             (.then
                               (fn [response]
                                 (set! js/window.location (:url response))))
                             (.catch
                               (fn []
                                 (js/alert "Something went wrong.")))))

                       #_(let [email (js/prompt "Enter your email:")]
                         (-> (state/exec! :command/authenticate-user!
                                          {:email email
                                           :url js/location.pathname})
                             (.then
                               (fn []
                                 (js/alert "Check your email for a login link.")))
                             (.catch
                               (fn []
                                 (js/alert "Something went wrong."))))))}
   "Log In to Play"])

(defn join-island-button
  [island-id]
  [button {:on-click (fn []
                       (state/exec! :command/immigrate!
                                    {:island-id island-id}))}
   "Join this Island"])
