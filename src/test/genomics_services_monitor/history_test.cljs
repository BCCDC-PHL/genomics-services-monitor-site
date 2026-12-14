(ns genomics-services-monitor.history-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [genomics-services-monitor.history :as history]))

(defn ms [ts] (history/timestamp-ms ts))

(def now (ms "2026-01-01 12:00:00"))

(defn sample [ts & {:as fields}]
  (merge {:timestamp ts} fields))

(deftest in-window-test
  (let [samples [(sample "2026-01-01 11:30:00")
                 (sample "2026-01-01 10:59:59")
                 (sample "2026-01-01 11:00:00")
                 (sample "not a time")]]
    (testing "only samples in the window, oldest first, with :time"
      (is (= [(ms "2026-01-01 11:00:00") (ms "2026-01-01 11:30:00")]
             (map :time (history/in-window samples now 1)))))))

(deftest typical-interval-ms-test
  (is (= 60000 (history/typical-interval-ms [0 60000 120000 180000 900000])))
  (is (nil? (history/typical-interval-ms [0]))))

(deftest with-gaps-test
  (testing "a gap of more than three typical intervals gets a break"
    (let [points (map (fn [t] {:time t :v 1}) [0 60000 120000 180000 900000 960000])
          result (history/with-gaps points)]
      (is (= 7 (count result)))
      (is (= {:time 180001} (nth result 4)))))
  (testing "regular samples are left alone"
    (let [points (map (fn [t] {:time t}) [0 60000 120000])]
      (is (= (vec points) (history/with-gaps points)))))
  (is (= [] (history/with-gaps []))))

(deftest service-points-test
  (let [samples [(sample "2026-01-01 11:58:00" :memory_bytes (* 1.5 1024 1024) :cpu_percent 10.0)
                 (sample "2026-01-01 11:59:00" :memory_bytes nil :cpu_percent nil)]]
    (is (= [{:time (ms "2026-01-01 11:58:00") :memory_mb 1.5 :cpu_percent 10.0}
            {:time (ms "2026-01-01 11:59:00") :memory_mb nil :cpu_percent nil}]
           (history/service-points samples now 1)))))

(deftest restart-times-test
  (let [samples [(sample "2026-01-01 11:57:00" :main_pid 10)
                 (sample "2026-01-01 11:58:00" :main_pid 10)
                 (sample "2026-01-01 11:59:00" :main_pid 22)
                 (sample "2026-01-01 11:59:30" :main_pid nil)]]
    (is (= [(ms "2026-01-01 11:59:00")] (history/restart-times samples now 1)))))

(deftest host-points-test
  (let [gib (* 1024 1024 1024)
        [p] (history/host-points [(sample "2026-01-01 11:59:00"
                                          :memory_total_bytes (* 64 gib)
                                          :memory_available_bytes (* 16 gib)
                                          :swap_total_bytes (* 8 gib)
                                          :swap_free_bytes (* 7.5 gib)
                                          :cpu_percent 42.0
                                          :load_1 4.0
                                          :cpus 16)]
                                 now 1)]
    (is (= {:time (ms "2026-01-01 11:59:00")
            :memory_used_gb 48
            :memory_total_gb 64
            :swap_used_gb 0.5
            :cpu_percent 42.0
            :load_percent 25}
           p)))
  (testing "no swap configured"
    (is (nil? (:swap_used_gb (first (history/host-points [(sample "2026-01-01 11:59:00"
                                                                  :swap_total_bytes 0 :swap_free_bytes 0)]
                                                         now 1))))))
  (is (= 16 (history/latest-cpus [(sample "2026-01-01 11:00:00" :cpus 8)
                                  (sample "2026-01-01 11:59:00" :cpus 16)]))))
