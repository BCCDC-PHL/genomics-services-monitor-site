(ns genomics-services-monitor.core-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [clojure.string :as str]
            [genomics-services-monitor.components :as c]
            [genomics-services-monitor.core :as core]))

(defn ms [ts] (.getTime (core/parse-timestamp ts)))

(deftest timestamp-stale?-test
  (let [now (ms "2026-01-01 12:00:00")]
    (is (true? (core/timestamp-stale? now "2026-01-01 11:54:59" 300)))
    (is (false? (core/timestamp-stale? now "2026-01-01 11:56:00" 300)))
    (testing "missing or unparseable values aren't stale"
      (is (nil? (core/timestamp-stale? now nil 300)))
      (is (nil? (core/timestamp-stale? nil "2026-01-01 11:00:00" 300)))
      (is (nil? (core/timestamp-stale? now "not a date" 300))))))

(deftest config-from-json-test
  (is (= {:accounts ["analysis"]
          :refresh-rate-ms 5000
          :max-time-since-last-checked-seconds 60
          :max-time-since-last-active-seconds 120}
         (core/config-from-json {:accounts ["analysis"]
                                 :refresh_rate_ms 5000
                                 :max_time_since_last_checked_seconds 60
                                 :max_time_since_last_active_seconds 120})))
  (testing "missing or bad values are left out, so defaults apply"
    (is (= {} (core/config-from-json {:refresh_rate_ms 0 :accounts "analysis"})))))

(deftest service-row-test
  (let [db-state {:current-time-ms (ms "2026-01-01 12:00:00")
                  :max-time-since-last-checked-seconds 300
                  :max-time-since-last-active-seconds 300}
        fresh {:account "a" :service_name "s" :active_state "active"
               :timestamp_checked "2026-01-01 11:59:00"
               :timestamp_last_active "2026-01-01 11:00:00"}]
    (testing "fresh check keeps the reported state"
      (let [row (core/service-row db-state fresh)]
        (is (= "active" (:active_state row)))
        (is (= "a:s" (:row_id row)))
        (is (false? (:timestamp_checked_stale row)))
        (is (true? (:timestamp_last_active_stale row)))))
    (testing "stale check makes the state unknown"
      (let [row (core/service-row db-state (assoc fresh :timestamp_checked "2026-01-01 11:00:00"))]
        (is (= "unknown" (:active_state row)))
        (is (true? (:timestamp_checked_stale row)))))))

(deftest services-row-data-test
  (testing "only configured accounts are shown"
    (is (= ["s1"]
           (map :service_name
                (core/services-row-data {:accounts ["a"]
                                         :services-by-account {"a" [{:account "a" :service_name "s1"}]
                                                               "b" [{:account "b" :service_name "s2"}]}}))))))

(deftest source-url-test
  (is (= "https://github.com/BCCDC-PHL/my-service/blob/main/my_service/core.py#L42"
         (core/source-url "my-service" "core" 42)))
  (is (nil? (core/source-url nil "core" 42))))

(deftest logs-row-data-test
  (let [db-state {:selected-service-account "a"
                  :selected-service-name "svc"
                  :logs-by-service-by-account
                  {"a" {"svc" [{:timestamp "t1" :module "m" :line_num 3
                                :message {:event_type "started"}}
                               {:timestamp "t2" :module "m" :line_num 4 :message {}}]}}}
        [r1 r2] (core/logs-row-data db-state)]
    (is (= "started" (:event_type r1)))
    (is (= "unknown" (:event_type r2)))
    (is (not= (:row_id r1) (:row_id r2)))
    (is (= "https://github.com/BCCDC-PHL/svc/blob/main/svc/m.py#L3" (:source_url r1)))))

(deftest no-rows-message-test
  (is (= "Select a service to see its log" (core/logs-no-rows-message {})))
  (is (= "No log file found for svc"
         (core/logs-no-rows-message {:selected-service-account "a"
                                     :selected-service-name "svc"
                                     :requests {"data/logs/a/svc_log.json" {:status :missing}}})))
  (is (= "No accounts are configured in data/config.json"
         (core/services-no-rows-message {:accounts []
                                         :requests {"data/config.json" {:status :ok}}})))
  (is (= "The site configuration couldn't be loaded (see the message above)"
         (core/services-no-rows-message {:requests {"data/config.json" {:status :error}}})))
  (is (= "Services couldn't be loaded (see the message above)"
         (core/services-no-rows-message {:accounts ["a"]
                                         :requests {"data/config.json" {:status :ok}
                                                    "data/a_services.json" {:status :error :tags {:kind :services}}}}))))

(deftest event-type-test
  (is (= "started" (core/event-type {:message {:event_type "started"}})))
  (is (= "unknown" (core/event-type {:message {:foo 1}})))
  (testing "plain-string messages have no event type"
    (is (nil? (core/event-type {:message "hello"})))))

(deftest extra-fields-test
  (testing "only non-standard fields, sorted by name"
    (is (= [[:exception "Traceback..."] [:run_id "R1"]]
           (core/extra-fields {:timestamp "t" :level "ERROR" :module "m" :function_name "f"
                               :line_num 1 :message {} :run_id "R1" :exception "Traceback..."}))))
  (testing "older-style entries have none"
    (is (empty? (core/extra-fields {:timestamp "t" :level "INFO" :module "m" :function_name "f"
                                    :line_num 1 :message {:event_type "x"}}))))
  (is (empty? (core/extra-fields nil))))

(deftest selected-log-entry-test
  (let [entry {:timestamp "t1" :message {:event_type "a"}}
        db-state {:selected-service-account "a"
                  :selected-service-name "svc"
                  :logs-by-service-by-account {"a" {"svc" [entry {:timestamp "t2" :message "b"}]}}}]
    (is (= entry (core/selected-log-entry (assoc db-state :selected-log-row-id (core/log-row-id entry)))))
    (is (nil? (core/selected-log-entry db-state)))
    (testing "an entry that has dropped out of the log"
      (is (nil? (core/selected-log-entry (assoc db-state :selected-log-row-id "gone")))))))

(deftest collector-ran-ms-test
  (is (= (ms "2026-01-01 12:00:05")
         (core/collector-ran-ms [{:timestamp_checked "2026-01-01 12:00:00"}
                                 {:timestamp_checked "2026-01-01 12:00:05"}
                                 {:timestamp_checked nil}
                                 {:timestamp_checked "garbage"}])))
  (is (nil? (core/collector-ran-ms []))))

(deftest data-freshness-test
  (let [db-state {:accounts ["a" "b"]
                  :refresh-rate-ms 10000
                  :max-time-since-last-checked-seconds 300
                  :requests {"data/a_services.json" {:fetched-at 2000}
                             "data/b_services.json" {:fetched-at 1000}}
                  :services-by-account {"a" [{:timestamp_checked "2026-01-01 12:00:00"}]
                                        "b" [{:timestamp_checked "2026-01-01 11:00:00"}]}}
        f (core/data-freshness db-state)]
    (testing "the oldest account counts"
      (is (= 1000 (:fetched-ms f)))
      (is (= (ms "2026-01-01 11:00:00") (:collector-ms f))))
    (is (= 30000 (:max-fetch-age-ms f)))
    (is (= 300000 (:max-collector-age-ms f)))
    (testing "until every account has loaded, there's no time to show"
      (is (nil? (:fetched-ms (core/data-freshness (assoc-in db-state [:requests "data/b_services.json"] {:status :loading}))))))))

(deftest format-age-test
  (is (= "0 s" (c/format-age -500)))
  (is (= "59 s" (c/format-age 59999)))
  (is (= "1 min" (c/format-age 60000)))
  (is (= "2 h" (c/format-age (* 2.5 3600000))))
  (is (= "3 d" (c/format-age (* 3 86400000)))))

(deftest active-state-style-test
  (let [color (fn [state] (some-> (c/active-state-style #js {:value state}) .-backgroundColor))]
    (is (= (:green c/palette) (color "active")))
    (is (= (:red c/palette) (color "failed")))
    (is (= (:red c/palette) (color "inactive")))
    (is (= (:blue c/palette) (color "activating")))
    (is (= (:yellow c/palette) (color "unknown")))))

(deftest flag-style-test
  (let [style (c/flag-style "stale")
        color #(some-> (style #js {:data %}) .-backgroundColor)]
    (is (= (c/palette :red) (color #js {:stale true})))
    (testing "an unflagged cell clears its background, since ag-grid ignores a nil style"
      (is (= "" (color #js {:stale false})))
      (is (= "" (color #js {}))))))

(deftest check-error-message-test
  (let [service {:check_error "Failed to connect to bus"
                 :timestamp_check_failed "2026-01-01 12:03:00"
                 :timestamp_checked "2026-01-01 12:00:00"}]
    (testing "a recent failure: the state shown is the last known one"
      (is (= (str "The collector couldn't check this service (last tried 2026-01-01 12:03:00):\n"
                  "Failed to connect to bus\n\n"
                  "Showing its state from the last successful check, at 2026-01-01 12:00:00.")
             (core/check-error-message service false))))
    (testing "once stale, the state is unknown"
      (is (str/ends-with? (core/check-error-message service true)
                          "Its state is unknown: it was last checked successfully at 2026-01-01 12:00:00.")))
    (testing "never checked successfully"
      (is (str/ends-with? (core/check-error-message (dissoc service :timestamp_checked) true)
                          "It hasn't been checked successfully yet.")))
    (testing "no error, no message"
      (is (nil? (core/check-error-message (dissoc service :check_error) false)))
      (is (nil? (core/check-error-message (assoc service :check_error "") false))))))

(deftest service-row-check-error-test
  (let [db-state {:current-time-ms (ms "2026-01-01 12:04:00")
                  :max-time-since-last-checked-seconds 300
                  :max-time-since-last-active-seconds 300}
        row (core/service-row db-state {:account "a" :service_name "s" :active_state "active"
                                        :timestamp_checked "2026-01-01 12:00:00"
                                        :check_error "boom"})]
    (testing "within the staleness window the last known state is kept"
      (is (= "active" (:active_state row)))
      (is (str/includes? (:check_error_message row) "boom")))
    (is (nil? (:check_error_message (core/service-row db-state {:account "a" :service_name "s"}))))))

(deftest bytes->mb-test
  (is (= 1.5 (core/bytes->mb (* 1.5 1024 1024))))
  (is (= 1024 (core/bytes->mb (* 1024 1024 1024))))
  (is (nil? (core/bytes->mb nil))))

(deftest resource-usage-description-test
  (is (= "Added up from /proc over 3 processes (42 threads). Memory is PSS; CPU is since the previous check."
         (core/resource-usage-description {:memory_bytes 1 :num_processes 3 :tasks 42 :metrics_source "procfs"} false)))
  (is (= "Reported by systemd (7 tasks). CPU is since the previous check."
         (core/resource-usage-description {:memory_bytes 1 :tasks 7 :metrics_source "systemd"} false)))
  (testing "stale figures say so"
    (is (str/ends-with? (core/resource-usage-description {:memory_bytes 1 :num_processes 1 :metrics_source "procfs"} true)
                        "may be out of date.")))
  (testing "not running: no figures, no description"
    (is (nil? (core/resource-usage-description {:memory_bytes nil} false)))))

(deftest service-row-resource-usage-test
  (let [row (core/service-row {:current-time-ms (ms "2026-01-01 12:00:30")
                               :max-time-since-last-checked-seconds 300
                               :max-time-since-last-active-seconds 300}
                              {:account "a" :service_name "s" :active_state "active"
                               :timestamp_checked "2026-01-01 12:00:00"
                               :memory_bytes (* 1100 1024 1024) :cpu_percent 12.5
                               :num_processes 2 :tasks 40 :metrics_source "procfs"})]
    (is (= 1100 (:memory_mb row)))
    (is (= 12.5 (:cpu_percent row)))
    (is (str/starts-with? (:resource_usage_description row) "Added up from /proc over 2 processes"))))
