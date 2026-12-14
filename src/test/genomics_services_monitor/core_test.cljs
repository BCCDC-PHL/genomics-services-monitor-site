(ns genomics-services-monitor.core-test
  (:require [cljs.test :refer-macros [deftest is testing]]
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
