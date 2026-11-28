(ns georgetown.client.ui.app
  (:require
    [bloom.commons.pages :as pages]
    [georgetown.client.ui.toasts :as toasts]))

(defn app-view []
  [:<>
   [pages/current-page-view]
   [toasts/toasts-view]])
