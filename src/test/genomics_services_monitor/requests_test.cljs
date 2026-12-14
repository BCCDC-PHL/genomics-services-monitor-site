(ns genomics-services-monitor.requests-test
  (:require [cljs.test :refer-macros [deftest is testing async]]
            [genomics-services-monitor.requests :as requests]))

(deftest http-result-test
  (testing "2xx is ok"
    (is (= {:status :ok} (requests/http-result 200 false))))
  (testing "a 404 on an optional file is just missing data"
    (is (= {:status :missing} (requests/http-result 404 true))))
  (testing "a 404 on a required file is an error"
    (is (= {:status :error :message "File not found (HTTP 404)"}
           (requests/http-result 404 false))))
  (testing "optional only excuses 404s"
    (is (= :error (:status (requests/http-result 500 true))))
    (is (= "Server error (HTTP 503)" (:message (requests/http-result 503 false))))
    (is (= "Request failed (HTTP 418)" (:message (requests/http-result 418 false))))))

(deftest html-response-test
  (testing "an HTML page served in place of a missing file counts as a 404"
    (is (= {:status :missing} (requests/http-result 200 "text/html; charset=utf-8" true)))
    (is (= "File not found (HTTP 404)" (:message (requests/http-result 200 "text/html" false)))))
  (testing "JSON responses are fine"
    (is (= {:status :ok} (requests/http-result 200 "application/json" false)))))

(deftest exception-message-test
  (let [wrap (fn [name msg]
               (let [e (js/Error. msg)]
                 (set! (.-name e) name)
                 (ex-info "Promise error" {:error :promise-error} e)))]
    (is (= "File is not valid JSON" (requests/exception-message (wrap "SyntaxError" "Unexpected token"))))
    (is (= "Could not reach the server" (requests/exception-message (wrap "TypeError" "Failed to fetch"))))
    (is (= "Timed out after 30 seconds" (requests/exception-message (wrap "TimeoutError" "signal timed out"))))
    (testing "plain errors fall back to their message"
      (is (= "boom" (requests/exception-message (js/Error. "boom")))))))

(deftest check-body-test
  (is (nil? (requests/check-body [1 2] sequential?)))
  (is (nil? (requests/check-body "anything" nil)))
  (is (= :error (:status (requests/check-body {:a 1} sequential?)))))

(def db-state
  {:requests {"a.json" {:status :error :label "B thing" :message "x"}
              "b.json" {:status :error :label "A thing" :message "y" :dismissed? true}
              "c.json" {:status :error :label "A other" :message "z"}
              "d.json" {:status :loading :tags {:kind :services :account "R1"}}
              "e.json" {:status :ok :tags {:kind :services :account "R2"}}
              "f.json" {:status :missing}}})

(deftest errors-test
  (testing "undismissed errors only, sorted by label"
    (is (= ["c.json" "a.json"] (map first (requests/errors db-state)))))
  (testing "dismiss hides an error"
    (is (= ["c.json"] (map first (requests/errors (requests/dismiss db-state "a.json")))))))

(deftest start-and-finish-request-test
  (testing "the first fetch of a url is loading"
    (is (= :loading (:status (requests/start-request nil {:label "x"})))))
  (testing "a refresh keeps the last result"
    (let [r (requests/start-request {:status :error :message "m" :dismissed? true} {:label "x"})]
      (is (= :error (:status r)))
      (is (:refreshing? r))
      (is (:dismissed? r))))
  (testing "a dismissed error stays dismissed while it keeps failing"
    (let [r (requests/finish-request {:status :error :dismissed? true :refreshing? true}
                                     {:status :error :message "again"})]
      (is (:dismissed? r))
      (is (not (:refreshing? r)))))
  (testing "recovering clears the message and the dismissal"
    (let [r (requests/finish-request {:status :error :message "m" :dismissed? true}
                                     {:status :ok})]
      (is (= {:status :ok} r)))))

(deftest loading?-test
  (is (requests/loading? db-state {:kind :services}))
  (is (requests/loading? db-state {:kind :services :account #{"R1" "R2"}}))
  (is (not (requests/loading? db-state {:kind :services :account #{"R2"}})))
  (is (not (requests/loading? db-state {:kind :log}))))

(deftest local-source-test
  (async done
    (let [db (atom {})
          loaded (atom nil)]
      (reset! requests/local-source (fn [url]
                                      (case url
                                        "data/a.json" {:status 200 :body [{:x 1}]}
                                        {:status 404})))
      (-> (js/Promise.all
           #js [(requests/fetch-json! db "data/a.json" {:label "a" :valid? sequential?
                                                        :on-success #(reset! loaded %)})
                (requests/fetch-json! db "data/b.json" {:label "b" :optional? true})])
          (.then (fn [[a b]]
                   (is (= :ok (:status a)))
                   (is (= [{:x 1}] @loaded))
                   (is (= {:status :missing} b))
                   (is (= :ok (get-in @db [:requests "data/a.json" :status])))))
          (.finally (fn []
                      (reset! requests/local-source nil)
                      (done)))))))

(deftest parse-jsonl-test
  (testing "one value per line, keywordized"
    (is (= [{:a 1} {:a 2}] (requests/parse-jsonl "{\"a\":1}\n{\"a\":2}\n"))))
  (testing "blank lines and a line cut short are skipped"
    (is (= [{:a 1} {:a 2}] (requests/parse-jsonl "{\"a\":1}\n\n{\"a\":2}\n{\"a\":"))))
  (testing "an empty file has no values"
    (is (= [] (requests/parse-jsonl "")))))
