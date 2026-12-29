(ns parensail.setup-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.config :as config]
            [support.http :as http]
            [parensail.setup :as setup])
  (:import [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(deftest a-new-person-gets-from-a-wrong-key-to-settings-that-work
  (let [dir (.toFile (Files/createTempDirectory "setup" (make-array FileAttribute 0)))
        file (io/file dir "parensail" "config.edn")
        models (http/respond 200 {} "{\"data\":[{\"id\":\"old-1\",\"created\":1},{\"id\":\"new-2\",\"created\":2}]}")]
    (try
      (http/with-provider :openai-chat [(http/respond 401 {} "{}") (http/respond 401 {} "{}") models]
        (fn [{:keys [base-url]} requests]
          (with-redefs [config/default-file (constantly file)]
            (is (setup/needed? nil {}))
            (let [shown (with-out-str
                          (with-in-str (str/join "\n" ["address" base-url "sk-wrong" "address" base-url "sk-right" "1" ""])
                            (setup/run! {})))
                  key-file (io/file dir "parensail" "other.key")
                  {:keys [private-files] :as config} (config/read-config (str file))
                  settings (config/settings config {} {})]
              (is (not (setup/needed? nil {})))
              (is (= "new-2" (:model settings)))
              (is (= {:base-url base-url :protocol :openai-chat :api-key "sk-right"} (config/connection-options settings {})))
              (is (= "Bearer sk-right" (get-in @requests [2 :headers "authorization"])))
              (is (not (str/includes? (str shown (slurp file)) "sk-")))
              ;; The sandbox must never open a directory with these.
              (is (= [(str file) (str key-file)] (mapv str private-files)))
              (is (= #{"rw-------"} (into #{} (map #(PosixFilePermissions/toString (Files/getPosixFilePermissions (.toPath ^java.io.File %) (make-array LinkOption 0))))
                                          [file key-file])))))))
      (finally (run! io/delete-file (reverse (file-seq dir)))))))

(deftest a-service-that-speaks-only-the-protocol-of-anthropic-is-recognized
  (let [dir (.toFile (Files/createTempDirectory "setup" (make-array FileAttribute 0)))
        file (io/file dir "config.edn")]
    (try
      (http/with-provider :anthropic-messages [(http/respond 401 {} "{}") (http/respond 200 {} "{\"data\":[{\"id\":\"m\",\"created_at\":\"2026-01-01\"}]}")]
        (fn [{:keys [base-url]} requests]
          (with-redefs [config/default-file (constantly file)]
            (with-out-str (with-in-str (str/join "\n" ["address" base-url "sk-right" "1" ""]) (setup/run! {})))
            (is (= :anthropic-messages (get-in (config/settings (config/read-config (str file)) {} {}) [:profile :protocol])))
            (is (= "sk-right" (get-in @requests [1 :headers "x-api-key"]))))))
      (finally (run! io/delete-file (reverse (file-seq dir)))))))
