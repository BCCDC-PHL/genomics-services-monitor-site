(ns genomics-services-monitor.core
  (:require [clojure.string :as str]
            [reagent.core :as r]
            [reagent.dom.client :as rdomc]
            [ag-grid-community :refer [ModuleRegistry AllCommunityModule]]
            [ag-grid-react :as ag-grid]
            [goog.crypt]
            [goog.crypt.Md5]))


(defonce db (r/atom {:refresh-rate-ms 10000
                     :max-time-since-last-checked-seconds 300
                     :max-time-since-last-active-seconds 300
                     :current-time-ms (.getTime (js/Date.))
                     :accounts []
                     :services-by-account {}
                     :logs-by-service-by-account {}}))

(comment 
  @db
  (tap> @db)
  )


(def app-version "v0.3.0")

(def palette {:red    "#e6675e"
              :yellow "#f5d76e"
              :green  "#6ade8a"
              :grey   "#919191"})


;;
;; Helper Functions
;;

(defn clj->json
  "Convert a Clojure data structure to a JSON string."
  [ds]
  (.stringify js/JSON (clj->js ds) nil 2))

(defn md5-hash [s]
  (goog.crypt/byteArrayToHex
   (let [md5 (goog.crypt.Md5.)]
     (.update md5 (goog.crypt/stringToUtf8ByteArray s))
     (.digest md5))))

(defn sleep [ms]
  (js/Promise. (fn [resolve] (js/setTimeout resolve ms))))

(defn ^:async fetch-json [url]
  (try
    (let [response (await (js/fetch url))]
      (when (.-ok response)
        (js->clj (await (.json response)) :keywordize-keys true)))
    (catch :default e
      (js/console.error "fetch-json failed:" url e)
      nil)))

(defn ^:async load-config
  "Load configuration from data/config.json (falling back to data/config_template.json) and update the db atom."
  []
  (when-let [config (or (await (fetch-json "data/config.json"))
                        (await (fetch-json "data/config_template.json")))]
    (let [{:keys [accounts
                  refresh_rate_ms
                  max_time_since_last_checked_seconds
                  max_time_since_last_active_seconds]} config]
      (swap! db (fn [state]
                  (cond-> state
                    accounts (assoc :accounts accounts)
                    refresh_rate_ms (assoc :refresh-rate-ms refresh_rate_ms)
                    max_time_since_last_checked_seconds (assoc :max-time-since-last-checked-seconds max_time_since_last_checked_seconds)
                    max_time_since_last_active_seconds (assoc :max-time-since-last-active-seconds max_time_since_last_active_seconds))))))

(defn ^:async load-services
  "Load services from the data directory, and update the db atom with the results.
   This function is called once on page load, and then every refresh-rate-ms milliseconds."
  []
  (while true
    (swap! db assoc :current-time-ms (.getTime (js/Date.)))
    (let [accounts (:accounts @db)
          refresh-rate-ms (:refresh-rate-ms @db)]
      (doseq [account accounts]
        (let [data (await (fetch-json (str "data/" account "_services.json")))]
          (when (vector? data)
            (swap! db assoc-in [:services-by-account (keyword account)] data))))
      (await (sleep refresh-rate-ms)))))


(defn ^:async get-service-log
  "Given a service_id, get the log for that service."
  [account service-name]
  (let [account (name account)
        service-name (name service-name)
        data (await (fetch-json (str "data/logs/" account "/" service-name "_log.json")))]
    (when (vector? data)
      (swap! db assoc-in [:logs-by-service-by-account (keyword account) (keyword service-name)] data))))

(defn ^:async load-logs
  "Load logs from the data directory, and update the db atom with the results.
   This function is called once on page load, and then every refresh-rate-ms milliseconds."
  []
  (while true
    (let [accounts (keys (get-in @db [:logs-by-service-by-account]))
          refresh-rate-ms (:refresh-rate-ms @db)]
      (doseq [account accounts]
        (let [services (keys (get-in @db [:logs-by-service-by-account account]))]
          (doseq [service-name services]
            (await (get-service-log account service-name)))))
      (await (sleep refresh-rate-ms)))))


(defn get-selected-rows
  "Given an AG-Grid selectionChanged event e, get the selected rows from the ag-grid table."
  [e]
  (map #(js->clj (.-data %) :keywordize-keys true)
       (-> e
           .-selectedNodes)))


(defn service-selected
  "Given an AG-Grid selectionChanged event e, get the selected service_id and account
   from the ag-grid table. Update the db atom with the selected service_id."
  [e]
  (when (not= "rowDataChanged" (.-source e))
    (let [selected-row (first (get-selected-rows e))
          currently-selected-service-name (:service_name selected-row)
          currently-selected-service-account (:account selected-row)]
      (when (and currently-selected-service-name currently-selected-service-account)
        (swap! db assoc
               :selected-service-name currently-selected-service-name
               :selected-service-account currently-selected-service-account
               :current-message {})
        (get-service-log currently-selected-service-account currently-selected-service-name)))))

;;
;; UI Code
;;

(def ag-grid-react (r/adapt-react-class ag-grid/AgGridReact))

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
    [:img {:src "images/logo.svg" :height "48px"}]]])


(defn active-state-style 
  [params]
  (cond (= "active" (. params -value)) 
        (clj->js {:backgroundColor (palette :green)})

        (= "inactive" (. params -value))
        (clj->js {:backgroundColor (palette :red)})

        (= "unknown" (. params -value))
        (clj->js {:backgroundColor (palette :yellow)})

        :else (clj->js {:backgroundColor (palette :grey)})))

(defn parse-timestamp
  "Parse a timestamp string in 'YYYY-MM-DD HH:mm:ss' format into a js/Date.
   Interprets the timestamp as local time."
  [ts-str]
  (js/Date. (str/replace ts-str #" " "T")))

(defn timestamp-stale?
  "Returns true if ts-str is more than max-age-seconds behind :current-time-ms in db.
   Returns nil if current-time-ms is not yet set or ts-str is nil."
  [ts-str max-age-seconds]
  (when-let [current-time-ms (:current-time-ms @db)]
    (when ts-str
      (let [age-seconds (/ (- current-time-ms (.getTime (parse-timestamp ts-str))) 1000)]
        (> age-seconds max-age-seconds)))))

(defn timestamp-checked-style
  [params]
  (if (timestamp-stale? (.-value params) (:max-time-since-last-checked-seconds @db))
    (clj->js {:backgroundColor (palette :red)})
    (clj->js {})))

(defn timestamp-last-active-style
  [params]
  (if (timestamp-stale? (.-value params) (:max-time-since-last-active-seconds @db))
    (clj->js {:backgroundColor (palette :red)})
    (clj->js {})))

(def services-table-column-defs
  [{:field "service_name" 
    :headerName "Service Name" 
    :minWidth 180 
    :resizable true 
    :filter "agTextColumnFilter" 
    :floatingFilter true  
    :sortable true}
   {:field "account" 
    :headerName "Account" 
    :minWidth 180 
    :resizable true 
    :filter "agTextColumnFilter" 
    :floatingFilter true 
    :sortable true 
    :sort "asc"}
   {:field "active_state" 
    :headerName "Service Status" 
    :minWidth 180 
    :resizable true 
    :filter "agTextColumnFilter" 
    :floatingFilter true 
    :sortable true 
    :cellStyle active-state-style}
   {:field "timestamp_started" 
    :headerName "Timestamp Started" 
    :minWidth 180 
    :resizable true 
    :filter "agTextColumnFilter" 
    :floatingFilter true 
    :sortable true}
   {:field "timestamp_checked" 
    :headerName "Timestamp Last Checked" 
    :minWidth 180 
    :resizable true 
    :filter "agTextColumnFilter" 
    :floatingFilter true 
    :sortable true 
    :cellStyle timestamp-checked-style}
   {:field "timestamp_last_active" 
    :headerName "Timestamp Last Active" 
    :minWidth 180 
    :resizable true 
    :filter "agTextColumnFilter" 
    :floatingFilter true 
    :sortable true 
    :cellStyle timestamp-last-active-style}])

(defn resolve-active-state
  "If timestamp_checked is stale, replace active_state with 'unknown'."
  [service]
  (if (timestamp-stale? (:timestamp_checked service) (:max-time-since-last-checked-seconds @db))
    (assoc service :active_state "unknown")
    service))

(defn services-table
  "Services table component."
  []
  (let [services (flatten (vals @(r/cursor db [:services-by-account])))
        column-defs-js (clj->js services-table-column-defs)
        row-data (map resolve-active-state services)]
    [:div {:class "ag-theme-balham"
           :style {}}
     [ag-grid-react
      {:rowData row-data
       :columnDefs column-defs-js
       :pagination false
       :theme      "legacy"
       :rowSelection {:mode "singleRow" :checkboxes true}
       :enableCellTextSelection true
       :getRowId (fn [params] (let [^js data (.-data params)] 
                                (str (.-account data) ":" (.-service_name data))))
       :onFirstDataRendered #(-> % .-api .sizeColumnsToFit)
       :onSelectionChanged service-selected}]]))

  
(defn make-colored-tag-html-component
  "Render a tag as a coloured token to a reagent component.

   content is the string content of the token.
   color-by-tag is a map of tag (string) -> color (hex string)
   default-color is the color to use if the tag is not in color-by-tag,
   also a hex string.

   Returns a reagent component."
  [content color-by-tag default-color]
  (let [color (get color-by-tag content default-color)
        content (str content)]
    [:span {:style {:background-color color
                     :padding "2px"
                     :border-radius "4px"
                     :margin-right "4px"}}
      content]))


(defn cell-renderer-level
  "React cell renderer for log level - renders a colored tag."
  [params]
  (let [level (.-value params)
        color-for-tag {"DEBUG"    (get palette :grey)
                       "INFO"     (get palette :green)
                       "WARNING"  (get palette :yellow)
                       "ERROR"    (get palette :red)
                       "CRITICAL" (get palette :red)}]
    (r/as-element (make-colored-tag-html-component level color-for-tag (get palette :grey)))))


(defn cell-renderer-line-num
  "React cell renderer for line number - renders a GitHub link."
  [params]
  (let [line-num (.-value params)
        ^js row-data (.-data params)
        currently-selected-service-name (get @db :selected-service-name "")
        service-name-with-underscores (str/replace currently-selected-service-name #"-" "_")
        module-filename (str (.-module row-data) ".py")
        url (str "https://github.com/BCCDC-PHL/"
                 currently-selected-service-name
                 "/blob/main/"
                 service-name-with-underscores "/"
                 module-filename
                 "#L" line-num)]
    (r/as-element [:a {:href url :target "_blank" :rel "noopener noreferrer"} line-num])))


(defn log-selected
  "Given an AG-Grid selectionChanged event e, get the selected log from the ag-grid table.
   Update the db atom with the selected log."
  [e]
  (when (not= "rowDataChanged" (.-source e))
    (let [currently-selected-log (first (get-selected-rows e))
          currently-selected-message (get-in currently-selected-log [:message] {})]
      (swap! db assoc :current-message currently-selected-message))))


(def logs-table-column-defs
  [{:field "timestamp"
    :headerName "Timestamp"
    :minWidth 180
    :resizable true
    :filter "agTextColumnFilter"
    :floatingFilter true
    :sortable true
    :sort "desc"}
   {:field "level"
    :headerName "Level"
    :minWidth 120
    :resizable true
    :filter "agTextColumnFilter"
    :floatingFilter true
    :sortable true
    :cellRenderer cell-renderer-level}
   {:field "module"
    :headerName "Module"
    :minWidth 120
    :resizable true
    :filter "agTextColumnFilter"
    :floatingFilter true
    :sortable true}
  {:field "function_name"
   :headerName "Function"
   :minWidth 180
   :resizable true
   :filter "agTextColumnFilter"
   :floatingFilter true
   :sortable true}
  {:field "line_num"
   :headerName "Line Number"
   :minWidth 96
   :resizable true
   :filter "agNumberColumnFilter"
   :floatingFilter true
   :sortable true
   :cellRenderer cell-renderer-line-num}
  {:field "event_type"
   :headerName "Event Type"
   :minWidth 180
   :resizable true
   :filter "agTextColumnFilter"
   :floatingFilter true
   :sortable true}])


(defn logs-table
  "Logs table component."
  []
  (let [column-defs-js (clj->js logs-table-column-defs)
        currently-selected-service-name (keyword @(r/cursor db [:selected-service-name]))
        currently-selected-service-account (keyword @(r/cursor db [:selected-service-account]))
        currently-selected-service-logs @(r/cursor db [:logs-by-service-by-account currently-selected-service-account currently-selected-service-name])
        row-data (->> currently-selected-service-logs
                      (map #(assoc % :event_type (get-in % [:message :event_type] "unknown"))))]
    [:div {:class "ag-theme-balham"
           :style {}}
     [ag-grid-react
      {:rowData row-data
       :columnDefs column-defs-js
       :pagination false
       :theme      "legacy"
       :rowSelection {:mode "singleRow" :checkboxes true}
       :enableCellTextSelection true
       :getRowId (fn [params]
                   (let [^js d (.-data params)
                         message (.-message d)
                         message-str (str (js->clj message))
                         message-md5 (md5-hash message-str)]
                     (str (.-timestamp d) "-" message-md5)))
       :onFirstDataRendered #(-> % .-api .sizeColumnsToFit)
       :onSelectionChanged log-selected}]]))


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
                :value formatted-message
                :read-only true}]))


(defn app []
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

(defonce root
  (rdomc/create-root (.getElementById js/document "app")))

(defn render
  "Render the app into the root app div."
  []
  (rdomc/render root [app]))

(defn ^:dev/after-load re-render
  "Hot-reload hook called by shadow-cljs after code changes.
  Re-renders from root so that new component definitions take effect.
  State is preserved because it lives in `defonce` app state db atom."
  []
  (render))

(defn ^:async ^:export init!
  "Exported entry point called by shadow-cljs on page load."
  []
  (.registerModules ModuleRegistry #js [AllCommunityModule])
  (await (load-config))
  (load-services)
  (load-logs)
  (render))

(comment

  )
