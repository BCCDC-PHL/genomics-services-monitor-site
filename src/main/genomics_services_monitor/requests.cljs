(ns genomics-services-monitor.requests
  "Loading JSON data files, with every request's progress recorded in the
  app db so the UI can show what's loading and what went wrong.

  Each request is stored under [:requests url] as a map:

    {:status      :loading | :ok | :missing | :error
     :refreshing? true                        ; re-fetching; :status is the last result
     :label       \"Services for account X\"  ; human-readable, for messages
     :message     \"File not found (HTTP 404)\" ; set when :status is :error
     :optional?   true                        ; a 404 is expected, not an error
     :tags        {:kind :services :account \"X\"} ; for filtering
     :fetched-at  1765700000000               ; when it last succeeded (ms), kept on failure
     :retry       (fn [] ...)}                ; re-runs the same request

  `:missing` is an optional file that wasn't there. It isn't shown as an
  error.

  Most files on this site are polled. `:loading` only covers the first
  load of a URL; later fetches keep the previous result and set
  `:refreshing?`, so tables and the error banner don't flicker on every
  poll. A dismissed error stays dismissed while the same URL keeps
  failing, and is shown again if it fails after recovering.")

(def timeout-ms
  "Give up on a request after this long."
  30000)

(defn http-error-message
  "A short, human-readable explanation of a failed HTTP status."
  [status]
  (case status
    404 "File not found (HTTP 404)"
    403 "Access denied (HTTP 403)"
    (if (>= status 500)
      (str "Server error (HTTP " status ")")
      (str "Request failed (HTTP " status ")"))))

(defn exception-message
  "A short, human-readable explanation of an exception thrown while
  fetching or parsing. Handles both raw JS errors (as thrown by `await`)
  and an ExceptionInfo wrapping one as its cause."
  [e]
  (let [^js err (or (ex-cause e) e)]
    (case (.-name err)
      "TimeoutError" (str "Timed out after " (/ timeout-ms 1000) " seconds")
      "SyntaxError" "File is not valid JSON"
      "TypeError" "Could not reach the server"
      (or (ex-message e) (.-message err) (str err)))))

(defn- http-result*
  "Classify an HTTP status alone."
  [status optional?]
  (cond
    (<= 200 status 299) {:status :ok}
    (and optional? (= 404 status)) {:status :missing}
    :else {:status :error :message (http-error-message status)}))

(defn html-content-type?
  "True if a Content-Type header value says the body is an HTML page."
  [content-type]
  (boolean (some->> content-type (re-find #"(?i)^\s*text/html"))))

(defn http-result
  "Classify an HTTP status as a request result (minus any body handling).
  Some servers (including the shadow-cljs dev server) answer a request
  for a missing file with an HTML page and a 200, so an HTML response is
  treated as a 404."
  ([status optional?]
   (http-result status nil optional?))
  ([status content-type optional?]
   (http-result* (if (and (<= 200 status 299) (html-content-type? content-type)) 404 status)
                 optional?)))

(defn check-body
  "Returns nil if `body` passes `valid?` (or there's no `valid?`), otherwise
  an error result."
  [body valid?]
  (when (and valid? (not (valid? body)))
    {:status :error :message "File has an unexpected format"}))

(defn start-request
  "The request map for `url` as a fetch begins, given the `previous` one
  (nil on the first fetch)."
  [previous {:keys [label optional? tags retry]}]
  (let [base (assoc previous
                    :label label
                    :optional? optional?
                    :tags tags
                    :retry retry)]
    (if (or (nil? (:status previous)) (= :loading (:status previous)))
      (assoc base :status :loading)
      (assoc base :refreshing? true))))

(defn finish-request
  "The request map once a fetch has produced `result`."
  [request result]
  (cond-> (-> request
              (dissoc :message :refreshing?)
              (merge result))
    (not= :error (:status result)) (dissoc :dismissed?)))

(defonce local-source
  ;; When set (by the demo build), a function of a URL that returns
  ;; {:status 200 :body data} or {:status 404}, used in place of fetching.
  (atom nil))

(defn ^:async get-json
  "GET `url` and parse it as JSON. Returns {:http (see http-result)
  :body data}, with :body only when the request succeeded. Throws on
  network and parsing errors."
  [url optional?]
  (if-let [source @local-source]
    (let [{:keys [status body]} (source url)]
      {:http (http-result status "application/json" optional?)
       :body body})
    (let [^js response (await (js/fetch url #js {:signal (js/AbortSignal.timeout timeout-ms)
                                                 :cache "no-cache"}))
          http (http-result (.-status response)
                            (.. response -headers (get "Content-Type"))
                            optional?)]
      (if (= :ok (:status http))
        {:http http
         :body (js->clj (await (.json response)) :keywordize-keys true)}
        {:http http}))))

(defn ^:async fetch-json!
  "GET `url`, parse it as JSON (keywordizing keys) and call `on-success`
  with the result. Progress and any failure are recorded in `db` under
  [:requests url]; nothing is thrown. Returns a promise that resolves to
  the request's result map once it has finished.

  Options:
    :label      human-readable name of what's being loaded (required)
    :on-success (fn [body]) called with the parsed data
    :valid?     predicate the parsed data must satisfy
    :optional?  true if a 404 just means there's no data
    :tags       extra data to store on the request, for filtering"
  [db url {:keys [on-success valid? optional?] :as opts}]
  (swap! db update-in [:requests url] start-request
         (assoc opts :retry #(fetch-json! db url opts)))
  (let [result
        (try
          (let [{:keys [http body]} (await (get-json url optional?))]
            (if (not= :ok (:status http))
              http
              (or (check-body body valid?)
                  (do (when on-success (on-success body))
                      {:status :ok :fetched-at (js/Date.now)}))))
          (catch :default e
            {:status :error :message (exception-message e) :exception e}))
        previous-status (get-in @db [:requests url :status])]
    ;; Log each failure once, not on every poll.
    (when (and (= :error (:status result)) (not= :error previous-status))
      (js/console.error "Failed to load" url (or (:exception result) (:message result))))
    (swap! db update-in [:requests url] finish-request (dissoc result :exception))
    (dissoc result :exception)))

;; Queries over the request map

(defn errors
  "Failed requests that haven't been dismissed, as [url request] pairs."
  [db-state]
  (->> (:requests db-state)
       (filter (fn [[_ r]] (and (= :error (:status r)) (not (:dismissed? r)))))
       (sort-by (comp :label second))))

(defn- tag-matches?
  "A tag value may be a set, meaning \"any of these\"."
  [request-tags [k v]]
  (if (set? v)
    (contains? v (get request-tags k))
    (= v (get request-tags k))))

(defn matching
  "Requests whose :tags contain all of `tags`."
  [db-state tags]
  (filter (fn [r] (every? #(tag-matches? (:tags r) %) tags))
          (vals (:requests db-state))))

(defn loading?
  "True if any request whose :tags contain all of `tags` is loading for the
  first time."
  [db-state tags]
  (boolean (some #(= :loading (:status %)) (matching db-state tags))))

(defn request-status
  "The :status of the request for `url`, or nil if it hasn't been made."
  [db-state url]
  (get-in db-state [:requests url :status]))

(defn dismiss
  "Hide a failed request's error message."
  [db-state url]
  (assoc-in db-state [:requests url :dismissed?] true))
