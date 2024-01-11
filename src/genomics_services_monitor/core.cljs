(ns ^:figwheel-hooks genomics-services-monitor.core
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require [clojure.set]
            [reagent.core :as r] 
            [reagent.dom :as rdom]
            [reagent.dom.server]
            [cljs-http.client :as http]
            [cljs.core.async :refer [<! timeout]]
            [ag-grid-react :as ag-grid]
            [ag-charts-react :as ag-chart]
            [cljs.pprint :refer [pprint]]))

(defonce db (r/atom {:services {}}))

(def app-version "v0.1.0")

(def refresh-rate-ms 10000)

(def accounts ["analysis" "covid19.analysis" "sequence"])

(defn load-services
  "Load services from the data directory, and update the db atom with the results.
   This function is called once on page load, and then every refresh-rate-ms milliseconds."
  []
  (go
    (while true
      (doseq [account accounts]
        (let [response (<! (http/get (str "data/" account "_services.json")))]
          (if (vector? (:body response))
            (swap! db assoc-in [:services (keyword account)] (:body response)))))
        (<! (timeout refresh-rate-ms)))))


(defn get-selected-rows
  "Given an AG-Grid selectionChanged event e, get the selected rows from the ag-grid table."
  [e]
  (map #(js->clj (.-data %) :keywordize-keys true)
       (-> e
           .-api
           .getSelectedNodes)))


(defn service-selected
  "Given an AG-Grid selectionChanged event e, get the selected service_id and account
   from the ag-grid table. Update the db atom with the selected service_id."
  [e]
  (let [currently-service-id (:service_id (first (get-selected-rows e)))
        currently-selected-service-account (:account (first (get-selected-rows e)))]
    (swap! db assoc :selected-service-id currently-service-id)))

(defn debug-view []
  (let [current-debug (:debug-view @db)
        toggle-debug #(swap! db assoc :debug-view (not current-debug))]
    [:div
     [:button {:on-click toggle-debug} "Toggle Debug View"]
     [:div.debug {:style {:background-color "#CDCDCD" :display (if (:debug-view @db) "block" "none")}}
      [:pre [:code {:style {:font-family "monospace" }}
             (with-out-str (pprint (select-keys @db [:debug-view :selected-run-id])))]]]]))


(defn header
  "Header component."
  []
  [:header {:style {:display "grid"
                    :grid-template-columns "repeat(2, 1fr)"
                    :align-items "center"
                    :height "48px"}}
   [:div {:style {:display "grid"
                  :grid-template-columns "repeat(2, 1fr)"
                  :align-items "center"}}
    [:h1 {:style {:font-family "Arial" :color "#004a87" :margin "0px"}} "Genomics Services Monitor"][:p {:style {:font-family "Arial" :color "grey" :justify-self "start"}} app-version]]
   [:div {:style {:display "grid" :align-self "center" :justify-self "end"}}
    [:img {:src (str "images/bccdc_logo.svg") :height "48px"}]]])


(defn services-table
  "Services table component."
  []
  (let [services (flatten (vals (:services @db)))
        active-state-style (fn [params] (if (not (= "active" (. params -value))) (clj->js {:backgroundColor "#e6675e"}) (clj->js {:backgroundColor "#6ade8a"})))
        row-data services]
    [:div {:class "ag-theme-balham"
           :style {}}
     [:> ag-grid/AgGridReact
      {:rowData row-data
       :pagination false
       :rowSelection "single"
       :enableCellTextSelection true
       :onFirstDataRendered #(-> % .-api .sizeColumnsToFit)
       :onSelectionChanged service-selected
       }
      [:> ag-grid/AgGridColumn {:field "service_name" :headerName "Service Name" :minWidth 180 :resizable true :filter "agTextColumnFilter" :floatingFilter true :checkboxSelection true :sortable true :sort "inc"}]
      [:> ag-grid/AgGridColumn {:field "account" :headerName "Account" :minWidth 180 :resizable true :filter "agTextColumnFilter" :floatingFilter true :sortable true}]
      [:> ag-grid/AgGridColumn {:field "active_state" :headerName "Service Status" :minWidth 180 :resizable true :filter "agTextColumnFilter" :floatingFilter true :sortable true :cellStyle active-state-style}]
      [:> ag-grid/AgGridColumn {:field "timestamp_started" :headerName "Timestamp Started" :minWidth 180 :resizable true :filter "agTextColumnFilter" :floatingFilter true :sortable true}]
      [:> ag-grid/AgGridColumn {:field "timestamp_checked" :headerName "Timestamp Last Checked" :minWidth 180 :resizable true :filter "agTextColumnFilter" :floatingFilter true :sortable true}]
      [:> ag-grid/AgGridColumn {:field "timestamp_last_active" :headerName "Timestamp Last Active" :minWidth 180 :resizable true :filter "agTextColumnFilter" :floatingFilter true :sortable true}]
      ]]))


(defn root []
  [:div {:style {:display "grid"
                 :grid-template-columns "1fr"
                 :grid-gap "4px 4px"
                 :height "100%"}} 
   [header]
   [:div {:style {:display "grid"
                  :grid-template-columns "1fr"
                  :grid-template-rows "1fr"
                  :gap "4px"
                  :height "800px"}}
    [:div {:style {:display "grid"
                   :grid-column "1"
                   :grid-row "1"}}
     [services-table]]]
   #_[debug-view]
   ])

(defn render
  "Render the app component inside the 'app' div."
  []
  (rdom/render [root] (js/document.getElementById "app")))


(defn ^:after-load re-render
  "Re-render the site when the source code is updated."
  []
  ;; The `:after-load` metadata causes this function to be called
  ;; after figwheel hot-reloads code.
  ;; This function is called implicitly by its annotation.
  (render))


(defn main
  "Main entrypoint."
  []
  (re-render)
  (load-services))

(set! (.-onload js/window) main)

(comment

  )
