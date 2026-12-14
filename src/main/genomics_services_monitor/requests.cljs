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
  failing, and is shown again if it fails after recovering."
  (:require [clojure.string :as str]))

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
  ;; The data is already parsed, whatever the file's format.
  (atom nil))

(defn parse-jsonl
  "The values in JSON Lines `text`, keywordized. Lines that aren't valid
  JSON are skipped: the last line may be cut short if it's read while
  it's being written."
  [text]
  (into []
        (keep (fn [line]
                (when-not (str/blank? line)
                  (try (js->clj (js/JSON.parse line) :keywordize-keys true)
                       (catch :default _ nil)))))
        (str/split-lines text)))

(defn ^:async get-data
  "GET `url` and parse it as `format` (:json or :jsonl). Returns {:http
  (see http-result) :body data}, with :body only when the request
  succeeded. Throws on network and parsing errors."
  [url format optional?]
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
         :body (if (= :jsonl format)
                 (parse-jsonl (await (.text response)))
                 (js->clj (await (.json response)) :keywordize-keys true))}
        {:http http}))))

(defn ^:async fetch-json!
  "GET `url`, parse it as JSON (keywordizing keys) and call `on-success`
  with the result. Progress and any failure are recorded in `db` under
  [:requests url]; nothing is thrown. Returns a promise that resolves to
  the request's result map once it has finished.

  Options:
    :label      human-readable name of what's being loaded (required)
    :format     :json (the default) or :jsonl (JSON Lines: a vector of
                the values on each line)
    :fallback-url, :fallback-format
                where to look if there's nothing at `url` (a 404), e.g.
                for a file an earlier version of the collector wrote in
                another format; the request is still recorded under `url`
    :on-success (fn [body]) called with the parsed data
    :valid?     predicate the parsed data must satisfy
    :optional?  true if a 404 just means there's no data
    :tags       extra data to store on the request, for filtering"
  [db url {:keys [on-success valid? optional? format fallback-url fallback-format] :as opts}]
  (swap! db update-in [:requests url] start-request
         (assoc opts :retry #(fetch-json! db url opts)))
  (let [result
        (try
          (let [response (await (get-data url (or format :json) (or optional? (some? fallback-url))))
                {:keys [http body]} (if (and fallback-url (= :missing (get-in response [:http :status])))
                                      (await (get-data fallback-url (or fallback-format :json) optional?))
                                      response)]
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
