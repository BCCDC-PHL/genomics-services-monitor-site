(ns ^:figwheel-hooks genomics-services-monitor.core
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require [clojure.string :as str]
            [clojure.set]
            [reagent.core :as r] 
            [reagent.dom :as rdom]
            [reagent.dom.server]
            [cljs-http.client :as http]
            [cljs.core.async :refer [<! timeout]]
            [ag-grid-react :as ag-grid]
            [ag-charts-react :as ag-chart]
            [cljs.pprint :refer [pprint]]))


(defonce db (r/atom {:services-by-account {}
                     :logs-by-service-by-account {}}))

(def app-version "v0.1.0")

(def refresh-rate-ms 10000)

(def palette {:red    "#e6675e"
              :yellow "#f5d76e"
              :green  "#6ade8a"
              :grey   "#919191"})


(def accounts ["analysis" "covid19.analysis" "sequence"])


(defn clj->json
  "Convert a Clojure data structure to a JSON string."
  [ds]
  (.stringify js/JSON (clj->js ds) nil 2))


(defn load-services
  "Load services from the data directory, and update the db atom with the results.
   This function is called once on page load, and then every refresh-rate-ms milliseconds."
  []
  (go
    (while true
      (doseq [account accounts]
        (let [response (<! (http/get (str "data/" account "_services.json")))]
          (if (vector? (:body response))
            (swap! db assoc-in [:services-by-account (keyword account)] (:body response)))))
        (<! (timeout refresh-rate-ms)))))


(defn get-service-log
  "Given a service_id, get the log for that service."
  [account service-name]
  (go
    (let [account (name account)
          service-name (name service-name)
          response (<! (http/get (str "data/logs/" account "/" service-name "_log.json")))]
      (if (vector? (:body response))
        (->> (:body response)
             (map #(js->clj % :keywordize-keys true))
             (swap! db assoc-in [:logs-by-service-by-account (keyword account) (keyword service-name)]))))))

(defn load-logs
  "Load logs from the data directory, and update the db atom with the results.
   This function is called once on page load, and then every refresh-rate-ms milliseconds."
  []
  (go
    (while true
      (let [accounts (keys (get-in @db [:logs-by-service-by-account]))]
        (doseq [account accounts]
          (let [services (keys (get-in @db [:logs-by-service-by-account account]))]
            (doseq [service-name services]
              (get-service-log account service-name)))))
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
  (let [currently-service-name (:service_name (first (get-selected-rows e)))
        currently-selected-service-account (:account (first (get-selected-rows e)))]
    (swap! db assoc :selected-service-name currently-service-name)
    (swap! db assoc :selected-service-account currently-selected-service-account)
    (get-service-log currently-selected-service-account currently-service-name)))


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
  (let [services (flatten (vals (:services-by-account @db)))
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

  
(defn make-colored-tag-html-string
  "Render a tag as a coloured token to an html string.

   content is the string content of the token.
   color-by-tag is a map of tag (string) -> color (hex string)
   default-color is the color to use if the tag is not in color-by-tag,
   also a hex string.

   Returns an html string."
  [content color-by-tag default-color]
  (let [color (get color-by-tag content default-color)
        content (str content)]
    (str "<span "
         "style=\"background-color: " color "; "
         "padding: 2px; "
         "border-radius: 4px; "
         "margin-right: 4px\">"
         content
         "</span>")))


(defn cell-renderer-level
  "Render a log-level as a coloured tags to an html string"
  [params]
  (let [level (.-value params)
        color-for-tag {"DEBUG"    (get palette :grey)
                       "INFO"     (get palette :green)
                       "WARNING"  (get palette :yellow)
                       "ERROR"    (get palette :red)
                       "CRITICAL" (get palette :red)}]
    (make-colored-tag-html-string level color-for-tag (get palette :grey))))
    

(defn make-github-url
  [org-name repo-name branch-name directory-name file-name line-num]
  (str "<a href=\""
       "https://github.com/"
       org-name "/"
       repo-name "/"
       "blob/"
       branch-name "/"
       directory-name "/"
       file-name
       "#L" line-num "\" "
       "target=\"_blank\">"
       line-num
       "</a>"))


(defn cell-renderer-line-num
  "Render a line number as a coloured tags to an html string"
  [params]
  (let [line-num (js->clj (.-value params))
        _ (js/console.log line-num)
        row-data (js->clj (.-data params) :keywordize-keys true)
        currently-selected-service-name (:selected-service-name @db)
        service-name-with-underscores (str/replace currently-selected-service-name #"-" "_")
        module-filename (str (get-in row-data [:module]) ".py")]
    (make-github-url
     "BCCDC-PHL" currently-selected-service-name "main"
     service-name-with-underscores module-filename line-num)))


(defn log-selected
  "Given an AG-Grid selectionChanged event e, get the selected log from the ag-grid table.
   Update the db atom with the selected log."
  [e]
  (let [currently-selected-log (first (get-selected-rows e))
        currently-selected-message (get-in currently-selected-log [:message] {})]
    (swap! db assoc :current-message currently-selected-message)))


(defn logs-table
  "Logs table component."
  []
  (let [currently-selected-service-name (keyword (:selected-service-name @db))
        currently-selected-service-account (keyword (:selected-service-account @db))
        currently-selected-service-logs (get-in @db [:logs-by-service-by-account currently-selected-service-account currently-selected-service-name])
        row-data (->> currently-selected-service-logs
                      (map #(assoc % :event_type (get-in % [:message :event_type] "unknown"))))]
    [:div {:class "ag-theme-balham"
           :style {}}
     [:> ag-grid/AgGridReact
      {:rowData row-data
       :pagination false
       :rowSelection "single"
       :enableCellTextSelection true
       :onFirstDataRendered #(-> % .-api .sizeColumnsToFit)
       :onSelectionChanged log-selected
       }
      [:> ag-grid/AgGridColumn {:field "timestamp"
                                :headerName "Timestamp"
                                :minWidth 180
                                :resizable true
                                :filter "agTextColumnFilter"
                                :floatingFilter true
                                :sortable true
                                :checkboxSelection true
                                :sort "desc" }]
      [:> ag-grid/AgGridColumn {:field "level"
                                :headerName "Level"
                                :minWidth 120
                                :resizable true
                                :filter "agTextColumnFilter"
                                :floatingFilter true
                                :sortable true
                                :cellRenderer cell-renderer-level}]
      [:> ag-grid/AgGridColumn {:field "module"
                                :headerName "Module"
                                :minWidth 120
                                :resizable true
                                :filter "agTextColumnFilter"
                                :floatingFilter true
                                :sortable true}]
      [:> ag-grid/AgGridColumn {:field "function_name"
                                :headerName "Function"
                                :minWidth 180
                                :resizable true
                                :filter "agTextColumnFilter"
                                :floatingFilter true
                                :sortable true}]
      [:> ag-grid/AgGridColumn {:field "line_num"
                                :headerName "Line Number"
                                :minWidth 96
                                :resizable true
                                :filter "agNumberColumnFilter"
                                :floatingFilter true
                                :sortable true
                                :cellRenderer cell-renderer-line-num}]
      [:> ag-grid/AgGridColumn {:field "event_type"
                                :headerName "Event Type"
                                :minWidth 180
                                :resizable true
                                :filter "agTextColumnFilter"
                                :floatingFilter true
                                :sortable true}]
      ]]))


(defn message-view
  "Message view component."
  [message]
  (let [formatted-message (clj->json message)]
    [:textarea {:style {:width "100%"
                        :height "100%"
                        :overflow-x "scroll"
                        :overflow-y "scroll"
                        :font-family "monospace"
                        :font-size "14px"
                        :resize "vertical"
                        :spellcheck "false"}
                :value formatted-message}]))


(defn root []
  [:div {:style {:display "grid"
                 :grid-template-columns "1fr"
                 :grid-gap "4px 4px"
                 :height "100%"}} 
   [header]
   [:div {:style {:display "grid"
                  :grid-template-columns "1fr"
                  :grid-template-rows "1fr 1fr"
                  :gap "4px"
                  :height "800px"}}
    [:div {:style {:display "grid"
                   :grid-column "1"
                   :grid-row "1"
                   :overflow "auto"
                   :resize "vertical"}}
     [services-table]]
    [:div {:style {:display "grid"
                   :grid-column "1"
                   :grid-row "2"}}
     [:div {:style {:display "grid"
                    :grid-template-columns "1fr 1fr"
                    :grid-gap "4px 4px"}}
      [:div {:style {:display "grid"
                     :grid-column "1"
                     :grid-row "1"}}
         [logs-table]]
      [:div {:style {:display "grid"
                    :grid-column "2"
                    :grid-row "1"}}
       [message-view (get-in @db [:current-message] {})]]]]]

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
  (load-services)
  (load-logs))

(set! (.-onload js/window) main)

(comment

  )
