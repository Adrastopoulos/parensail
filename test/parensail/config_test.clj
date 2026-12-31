(ns parensail.config-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.config :as config])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- read-edn [text]
  (let [file (File/createTempFile "parensail-config" ".edn")]
    (try
      (spit file text)
      (config/read-config (.getPath file))
      (finally (.delete file)))))

(deftest a-broken-settings-file-is-named-with-the-line-and-without-its-content
  (doseq [[text line] [["{:provider :l\n :providers {:l {:model \"sk-1\"}\n" 2]
                       ["{:provider :l\n :key 1sk-1 :model \"m\"}" 2]
                       ["{:provider :l :model \"sk-1\" :full}" 1]
                       ["" nil]
                       [":model \"sk-1\"" nil]]]
    (let [file (File/createTempFile "parensail-config" ".edn")]
      (try
        (spit file text)
        (let [error (try (config/read-config (str file)) nil (catch Exception e e))]
          (is (str/includes? (ex-message error) (str file)))
          (is (= (some-> line str) (second (re-find #"line (\d+)" (ex-message error)))) text)
          (is (not (str/includes? (pr-str (Throwable->map error)) "sk-1"))))
        (finally (.delete file))))))

(deftest an-error-about-the-service-names-the-settings-file-in-use
  (let [problem (fn [config file]
                  (try (config/connection-options (config/settings config {:config file} {}) {}) nil
                       (catch clojure.lang.ExceptionInfo e (ex-message e))))
        keyless {:provider :a :providers {:a {:base-url "http://localhost:1/v1" :api-key-env "NO_KEY"}}}]
    (is (str/includes? (problem {} "/work/own.edn") "`parensail --config '/work/own.edn' setup` asks for one, or name it in /work/own.edn"))
    (is (str/includes? (problem keyless "/work/own.edn") "`parensail --config '/work/own.edn' setup`"))
    (is (str/includes? (problem keyless (str (config/default-file))) "`parensail setup`"))))

(deftest credentials-for-the-environment-endpoint-never-follow-a-profile-switch
  (let [env {"PARENSAIL_API_KEY" "env-only" "PARENSAIL_BASE_URL" "https://example.org/v1"
             "PARENSAIL_MODEL" "env-model" "OTHER_KEY" "other-only"}
        settings {:provider :b
                  :providers {:a {:base-url "http://localhost:9000/v1"}
                              :b {:base-url "https://example.net/v1" :protocol :anthropic-messages
                                  :api-key-env "OTHER_KEY"}}}
        profile #(config/settings settings % env)
        connection #(config/connection-options (profile %) env)]
    (is (= "env-only" (:api-key (connection {}))))
    (is (= "https://example.org/v1" (:base-url (connection {}))))
    (is (= "https://example.net/v1" (get-in (config/settings settings {} {}) [:profile :base-url])))
    (is (nil? (:api-key (connection {:provider "a"}))))
    (is (= "other-only" (:api-key (connection {:provider "b"}))))
    (is (= :anthropic-messages (:protocol (connection {:provider "b"}))))
    (is (= "chosen" (:model (profile {:model "chosen"}))))
    (is (thrown? Exception (connection {:provider "missing"})))
    (is (thrown? Exception (config/connection-options (profile {:provider "b"}) {})))))

(deftest a-context-window-belongs-to-one-exact-model-of-the-active-provider
  (let [config (read-edn (pr-str {:provider :a :model "shared"
                                  :context-windows {"shared" 100000 "vendor/top" 50000}
                                  :providers {:a {:base-url "http://localhost:1/v1" :context-windows {"shared" 32768}}
                                              :b {:base-url "http://localhost:2/v1" :context-windows {"only-b" 8192}}}}))
        window (fn [provider model]
                 (config/context-window (config/settings config {:provider provider} {}) model))]
    (is (= 32768 (window "a" "shared")))
    (is (= 100000 (window "b" "shared")))
    (is (= 50000 (window "a" "vendor/top")))
    (is (= 8192 (window "b" "only-b")))
    (doseq [model ["only-b" "top" "shared-latest" "SHARED" :shared "" nil]]
      (is (nil? (window "a" model)) (pr-str model)))
    (is (nil? (config/context-window (config/settings {} {} {}) "shared")))))

(deftest malformed-context-windows-are-rejected-in-every-provider
  (doseq [windows ["nil" "128000" "[\"m\" 128000]" "{:m 128000}" "{m 128000}" "{\"m\" 0}" "{\"m\" -1}"
                   "{\"m\" 128000.0}" "{\"m\" \"128k\"}" "{\"m\" nil}" "{\"m\" 9223372036854775808}"]
          config [(str "{:context-windows " windows "}")
                  (str "{:provider :a :providers {:a {} :b {:context-windows " windows "}}}")]]
    (testing config
      (is (thrown-with-msg? Exception #":context-windows" (read-edn config)))))
  (is (= {:context-windows {}} (read-edn "{:context-windows {}}"))))

(deftest malformed-routes-and-lists-name-their-service
  (let [routes [{:models "claude-*" :protocol :anthropic-messages}]
        config #(read-edn (pr-str {:provider :gateway :providers {:gateway {:base-url "http://localhost:1/v1" :routes %}}}))]
    (doseq [list ["models" "" :models "//other.test/models" "/../models" "/models#more" "/bad path"]]
      (is (thrown-with-msg? Exception #":list of :a" (read-edn (pr-str {:providers {:a {:list list}}}))) (pr-str list)))
    (is (= routes (:routes (config/connection-options (config/settings (config routes) {} {}) {}))))
    (doseq [routes [{} ["claude-*"] [{}] [{:models "claude-*"}] [{:models "" :protocol :openai-chat}]
                    [{:models ["a"] :protocol :openai-chat}] [{:models "a" :protocol "openai-chat"}]
                    [{:models "a" :protocol :openai-chat :base-url nil}] [{:models "a" :protocol :openai-chat :url "x"}]]]
      (is (thrown-with-msg? Exception #":routes of :gateway" (config routes)) (pr-str routes)))))

(deftest a-retired-endpoint-never-silently-routes-requests-to-the-default
  (let [settings {:provider :a :providers {:a {:base-url "https://example.org/v1" :responses-url "https://example.org/other"}
                                           :b {:base-url "https://example.org/v2"}}}]
    (is (thrown-with-msg? Exception #":responses-url.*:a.*:routes" (config/connection-options (config/settings settings {} {}) {})))
    (is (= "https://example.org/v2" (:base-url (config/connection-options (config/settings settings {:provider "b"} {}) {}))))))

(deftest a-price-belongs-to-one-model-and-the-profile-comes-first
  (let [settings (read-edn "{:prices {\"m\" {:input 4 :output 20}} :providers {:a {:prices {\"m\" {:input 1 :output 2 :cache-read 0.1}}}}}")]
    (is (= {:input 4 :output 20} (config/price settings "m")))
    (is (= 1 (:input (config/price (assoc settings :profile (get-in settings [:providers :a])) "m"))))
    (is (nil? (config/price settings "other"))))
  (doseq [price ["5" "{:input 4}" "{:input 4 :output -1}" "{:input 4 :output 1 :cached 2}"]]
    (is (thrown-with-msg? Exception #":prices" (read-edn (str "{:prices {\"m\" " price "}}"))))))

(deftest imported-service-profiles-keep-disabled-servers-out-and-local-overrides-win
  (let [file (File/createTempFile "parensail-services" ".json")
        load! #(read-edn (pr-str {:mcp-file (str file) :mcp {:local {:command "own"}}}))]
    (try
      (spit file (str "{\"mcpServers\":{\"local\":{\"command\":\"other\"},\"off\":{\"enabled\":false},"
                      "\"remote\":{\"url\":\"https://example.org/mcp\",\"headers\":{\"X-API\":\"!printf value\"},"
                      "\"oauth\":{\"clientId\":\"registered\",\"callbackPort\":8131,\"scope\":\"read\"}}}}"))
      (is (= {:local {:command "own"}
              :remote {:url "https://example.org/mcp" :headers {"X-API" "printf value"}
                       :oauth {:client-id "registered" :port 8131 :scope "read"}}}
             (:mcp (load!))))
      (spit file "{\"mcpServers\":{\"remote\":{\"url\":\"https://example.org/mcp\",\"headers\":{\"A\":\"touch foo\"}}}}")
      (is (thrown-with-msg? Exception #"!command" (load!)))
      (finally (.delete file)))))

(deftest an-imported-file-takes-its-variables-from-the-file-beside-it
  (let [dir (.toFile (Files/createTempDirectory "parensail-services" (make-array FileAttribute 0)))
        file (io/file dir "mcp.json")
        env (io/file dir ".env")
        secret (fn [text]
                 (spit env text)
                 (get-in (read-edn (pr-str {:mcp-file (str file)})) [:mcp :remote :oauth]))]
    (try
      (spit file (str "{\"mcpServers\":{\"remote\":{\"url\":\"https://${PARENSAIL_TEST_HOST:-example.org}/mcp\","
                      "\"oauth\":{\"clientSecret\":\"${PARENSAIL_TEST_SECRET}\"}}}}"))
      (doseq [line ["PARENSAIL_TEST_SECRET=s$1=" "export PARENSAIL_TEST_SECRET='s$1='" "# note\nPARENSAIL_TEST_SECRET = \"s$1=\" # note"]]
        (is (= {:client-secret "s$1="} (secret line))))
      (is (= {:client-secret-env "PARENSAIL_TEST_SECRET"} (secret "OTHER=1")) "the sign-in names the variable that is missing")
      (let [{:keys [mcp private-files]} (read-edn (pr-str {:mcp-file (str file)}))]
        (is (= "https://example.org/mcp" (get-in mcp [:remote :url])))
        (is (some #{env} private-files) "the sandbox cannot read the secrets"))
      (finally (run! io/delete-file (reverse (file-seq dir)))))))

(deftest discovery-home-is-absolute-and-optional
  (let [home (.getAbsoluteFile (io/file "synthetic-home"))
        env {"HOME" (str home)}
        fallback (io/file (System/getProperty "user.home"))]
    (is (= home (:user-home (config/settings {} {} env))))
    (doseq [env [{} {"HOME" "relative"} {"HOME" ""}]]
      (is (= fallback (:user-home (config/settings {} {} env)))))))
