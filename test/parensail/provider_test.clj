(ns parensail.provider-test
  (:require [clojure.data.json :as json]
            [clojure.pprint :refer [pprint]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.provider :as provider]
            [support.http :refer [api-key complete error-of respond sse with-provider]]
            [support.turns :refer [prompt protocols text-turn]]))

(deftest requests-use-the-endpoint-credential-and-effort-of-their-protocol
  (let [expected {:openai-chat ["POST /v1/chat/completions" "authorization" (str "Bearer " api-key)
                                [:reasoning_effort] "high"]
                  :openai-responses ["POST /v1/responses" "authorization" (str "Bearer " api-key)
                                     [:reasoning :effort] "high"]
                  :anthropic-messages ["POST /v1/messages" "x-api-key" api-key
                                       [:output_config :effort] "high"]}]
    (doseq [[protocol [target header credential effort-path effort]] expected]
      (testing protocol
        (with-provider protocol (repeat (apply sse (text-turn protocol)))
          (fn [connection requests]
            (complete connection prompt :effort effort)
            (complete connection prompt)
            (let [[with-effort without-effort] @requests]
              (is (= target (:target with-effort)))
              (is (= credential (get-in with-effort [:headers header])))
              (is (= "model-a" (get-in with-effort [:body :model])))
              (is (= effort (get-in with-effort (into [:body] effort-path))))
              (is (not (contains? (:body without-effort) (first effort-path)))))))))))

(deftest a-limit-of-the-output-is-sent-and-its-refusal-can-be-told-from-others
  (doseq [[protocol key end] [[:openai-chat :max_tokens {:choices [{:delta {:content "It"} :finish_reason "length"}]}]
                              [:openai-responses :max_output_tokens {:type "response.incomplete" :response {:incomplete_details {:reason "max_output_tokens"}}}]
                              [:anthropic-messages :max_tokens {:type "message_delta" :delta {:stop_reason "max_tokens"}}]]]
    (testing protocol
      (with-provider protocol [(sse end)]
        (fn [connection requests]
          (is (:output-limit? (ex-data (error-of #(complete connection prompt :output-limit 500)))))
          (is (= 500 (get-in (first @requests) [:body key]))))))))

(deftest http-errors-report-the-status-and-message-without-the-credential
  (doseq [[body message] [[(json/write-str {:error {:message (str "Bad key " api-key)}}) ": Bad key [redacted]"]
                          [(json/write-str [{:error {:message "Bad key"}}]) ": Bad key"]
                          [(json/write-str {:error "Bad key"}) ": Bad key"]
                          ["<html>" ""]]]
    (with-provider :openai-chat [(respond 401 {} body) (respond 401 {} body)]
      (fn [connection _]
        (doseq [request [#(complete connection prompt) #(provider/models connection)]
                :let [error (error-of request)]]
          (is (= (str "The provider refused the sign-in. Check its API key (HTTP 401)" message) (ex-message error)))
          (is (= 401 (:status (ex-data error)))))))))

(deftest a-redirect-does-not-receive-the-credential
  (doseq [protocol protocols]
    (with-provider protocol [(respond 307 {"Location" "/elsewhere"} "") (apply sse (text-turn protocol))]
      (fn [connection requests]
        (is (thrown-with-msg? Exception #"HTTP 307" (complete connection prompt)))
        (is (= 1 (count @requests)))))))

(deftest credentials-require-a-local-or-encrypted-endpoint
  (let [connect #(provider/connect {:protocol :openai-chat :base-url % :api-key api-key})]
    (doseq [url [nil "" "gateway.example.org/v1" "http://gateway.example.org/v1" "http://localhost.example.org/v1"
                 "ftp://localhost/v1" "https://user:hunter2@example.org/v1" "https://user:hunter2@bad host/v1"
                 "https://example.org/v1?key=hunter2" "https://example.org/v1#hunter2"]
            :let [error (error-of #(connect url))]]
      (testing url
        (is (some? error))
        (is (not (str/includes? (str (ex-message error)) "hunter2")))))
    (doseq [url ["https://example.org/v1" "http://localhost:1/v1" "http://127.0.0.1:1/v1" "http://[::1]:1/v1"]]
      (is (map? (connect url))))))

(deftest a-connection-or-its-errors-never-show-the-credential
  (let [options {:protocol :openai-chat :base-url "https://example.org/v1"}
        connection (provider/connect (assoc options :api-key api-key))]
    (is (not (str/includes? (str (pr-str connection) (with-out-str (pprint connection))) api-key)))
    (let [error (error-of #(provider/connect (assoc options :api-key (str api-key "\n"))))]
      (is (some? error))
      (is (not (str/includes? (pr-str (Throwable->map error)) api-key)))))
  (is (thrown-with-msg? Exception #"Unknown provider protocol"
                        (provider/connect {:protocol :other :base-url "https://example.org/v1"}))))

(deftest a-local-provider-needs-no-credential
  (doseq [protocol protocols, key [nil ""]]
    (with-provider protocol [(apply sse (text-turn protocol))]
      (fn [{:keys [base-url]} requests]
        (complete (provider/connect {:protocol protocol :base-url base-url :api-key key}) prompt)
        (is (not-any? #{"authorization" "x-api-key"} (keys (:headers (first @requests)))))))))

(deftest model-lists-include-every-page
  (with-provider :anthropic-messages
    [(respond 200 {} (json/write-str {:data [{:id "c"} {:id "b/1"}] :has_more true :last_id "b/1"}))
     (respond 200 {} (json/write-str {:data [{:id "a"}] :has_more false :last_id "a"}))]
    (fn [connection requests]
      (is (= ["a" "b/1" "c"] (provider/models connection)))
      (is (= ["GET /v1/models" "GET /v1/models?after_id=b%2F1"] (map :target @requests)))
      (is (= [api-key api-key] (map #(get-in % [:headers "x-api-key"]) @requests))))))

(deftest each-model-uses-the-protocol-of-the-first-route-that-matches-it
  (with-provider :openai-chat
    (into [(respond 200 {} (json/write-str {:data [{:id "claude-a"} {:id "gpt-a"}]}))]
          (map #(apply sse (text-turn %)))
          [:anthropic-messages :openai-responses :openai-chat :openai-chat :openai-chat])
    (fn [{:keys [base-url]} requests]
      (let [connection (provider/connect {:protocol :openai-chat :base-url base-url :api-key api-key
                                          :routes [{:models "claude-old" :protocol :openai-chat}
                                                   {:models "claude-*" :protocol :anthropic-messages}
                                                   {:models "*/gpt.*" :protocol :openai-responses :base-url (str base-url "/alternate/")}]})]
        (is (= ["claude-a" "gpt-a"] (provider/models connection)))
        (doseq [model ["claude-a" "openai/gpt.a" "claude-old" "my-claude-a" "openai/gpt-a"]]
          (complete connection prompt :model model)
          (is (= model (get-in (peek @requests) [:body :model]))))
        (is (= ["GET /v1/models" "POST /v1/messages" "POST /v1/alternate/responses"
                "POST /v1/chat/completions" "POST /v1/chat/completions" "POST /v1/chat/completions"]
               (map :target @requests)))
        (is (= [nil api-key nil nil nil nil] (map #(get-in % [:headers "x-api-key"]) @requests)))
        (is (not (contains? (:headers (first @requests)) "anthropic-version")))))))

(deftest persistent-reasoning-needs-the-responses-protocol
  (with-provider :openai-chat
    (repeat (respond 200 {} (json/write-str {:models [{:slug "a" :supported_reasoning_levels [{:effort "persistent"}]}
                                                      {:slug "b" :supported_reasoning_levels [{:effort "persistent"}]}]})))
    (fn [{:keys [base-url]} _]
      (let [connection (provider/connect {:protocol :openai-chat :base-url base-url :routes [{:models "a" :protocol :openai-responses}]})]
        (is (= ["a"] (keep #(when (:persistent? %) (:id %)) (provider/catalog connection))))
        (is (provider/persistent? connection "a"))
        (is (not (provider/persistent? connection "b")))))))

(deftest a-route-renews-the-sign-in-of-its-service
  (with-provider :openai-chat
    [(respond 401 {} "{}") (apply sse (text-turn :anthropic-messages))]
    (fn [{:keys [base-url]} requests]
      (complete (provider/connect {:protocol :openai-chat :base-url base-url :retry-waits []
                                   :sign-in {:token (constantly "old") :renew! {"old" "new"}}
                                   :routes [{:models "claude-*" :protocol :anthropic-messages}]})
                prompt :model "claude-a")
      (is (= ["old" "new"] (map #(get-in % [:headers "x-api-key"]) @requests))))))

(deftest a-route-cannot-send-the-key-to-another-host
  (let [connect (fn [route] (provider/connect {:protocol :openai-chat :base-url "https://example.org/v1" :api-key api-key
                                               :routes [(merge {:models "claude-*" :protocol :anthropic-messages} route)]}))]
    (is (connect {:base-url "https://EXAMPLE.org:443/anthropic/v1"}))
    (doseq [base-url ["https://example.net/v1" "https://example.org:8443/v1" "https://example.org.evil.net/v1" "http://localhost/v1"]]
      (is (thrown-with-msg? Exception #"another host" (connect {:base-url base-url})) base-url))
    (is (thrown-with-msg? Exception #"claude-\*.*:other" (connect {:protocol :other})))))

(deftest an-extended-model-list-has-the-levels-that-each-model-accepts-and-which-can-persist
  (with-provider :openai-chat
    [(respond 200 {} (json/write-str {:models [{:slug "b" :context_window 272000
                                                :supported_reasoning_levels [{:effort "low"} {:effort "max"} {:effort "ultra"} {:effort "persistent"}]}
                                               {:slug "a" :context_window 200000 :supported_reasoning_levels []}]}))
     (respond 200 {} (json/write-str {:data [{:id "a"}]}))]
    (fn [{:keys [base-url]} requests]
      (let [connection (provider/connect {:protocol :openai-chat :base-url base-url :list "/models?client_version=" :api-key api-key
                                          :routes [{:models "b" :protocol :openai-responses}]})]
        (is (= [{:id "a" :context-window 200000 :efforts []}
                {:id "b" :context-window 272000 :efforts ["low" "max"] :persistent? true}]
               (provider/catalog connection)))
        (is (= "GET /v1/models?client_version=" (:target (first @requests))))
        (is (= [{:id "a"}] (provider/catalog connection)) "a service that does not know the parameter")))))

;; The fields of GET /v1/models at platform.claude.com/docs/en/api/models/list.
(deftest the-input-limit-of-an-anthropic-model-is-its-window
  (let [entry (fn [id input] {:id id :type "model" :display_name id :created_at "2026-09-21T00:00:00Z" :lifecycle "active" :line "opus"
                              :max_input_tokens input :max_tokens 128000 :deprecated_at nil :retires_at nil
                              :capabilities {:batch {:supported true} :thinking {:supported true :types {:adaptive {:supported true}}}}})]
    (with-provider :anthropic-messages
      [(respond 200 {} (json/write-str {:data [(entry "claude-opus-5-5" 1000000) (entry "claude-unknown" nil)]
                                        :first_id "claude-opus-5-5" :has_more false :last_id "claude-unknown"}))]
      (fn [connection _]
        (is (= [{:id "claude-opus-5-5" :context-window 1000000} {:id "claude-unknown"}] (provider/catalog connection)))))))

(deftest the-catalog-reports-only-context-windows-that-the-endpoint-states
  (let [entries [{:id "window" :context_window 200000 :max_tokens 8192}
                 {:id "length" :context_length 131072}
                 {:id "max-length" :max_context_length 32768}
                 {:id "served-length" :max_model_len 4096}
                 {:id "narrow-route" :context_length 1000000 :top_provider {:context_length 262144}}
                 {:id "route-only" :context_length nil :top_provider {:context_length 65536}}
                 {:id "output-only" :max_tokens 8192 :max_completion_tokens 8192 :top_provider {:max_completion_tokens 8192}}
                 {:id "input-only" :max_input_tokens 200000}
                 {:id "malformed" :context_window "128k" :context_length 0 :max_context_length -1
                  :max_model_len 4096.5 :top_provider "none"}
                 {:id "overflow" :context_window 9223372036854775808N}
                 {:id "bare"}]]
    (with-provider :openai-chat (repeat (respond 200 {} (json/write-str {:data entries})))
      (fn [connection _]
        (is (= [{:id "bare"}
                {:id "input-only" :context-window 200000}
                {:id "length" :context-window 131072}
                {:id "malformed"}
                {:id "max-length" :context-window 32768}
                {:id "narrow-route" :context-window 262144}
                {:id "output-only"}
                {:id "overflow"}
                {:id "route-only" :context-window 65536}
                {:id "served-length" :context-window 4096}
                {:id "window" :context-window 200000}]
               (provider/catalog connection)))
        (is (= (sort (map :id entries)) (provider/models connection)))))))

(deftest the-catalog-merges-repeated-models-across-pages-and-drops-unusable-ids
  (let [pages [(respond 200 {} (json/write-str {:data [{:id "b" :context_window 200000} {:id "c"} {:id ""} {:id nil} {:id 7}]
                                                :has_more true :last_id "c"}))
               (respond 200 {} (json/write-str {:data [{:id "b" :context_window 100000} {:id "c" :context_window 50000}
                                                       {:id "a"} "d"]
                                                :has_more false}))]]
    (with-provider :anthropic-messages (concat pages pages)
      (fn [{:keys [base-url]} requests]
        (let [connection (provider/connect {:protocol :anthropic-messages :base-url base-url :list "/models?order=top"})]
          (is (= [{:id "a"} {:id "b" :context-window 100000} {:id "c" :context-window 50000}]
                 (provider/catalog connection)))
          (is (= ["a" "b" "c"] (provider/models connection)))
          (is (= ["GET /v1/models?order=top" "GET /v1/models?order=top&after_id=c"] (map :target (take 2 @requests)))))))))

(deftest a-reply-that-is-not-a-model-list-is-an-error-and-not-an-empty-list
  (doseq [body ["<html>" "{}" "[]" "{\"data\":{}}"]]
    (with-provider :openai-chat [(respond 200 {} body)]
      (fn [connection _]
        (is (thrown? Exception (provider/models connection)))))))
