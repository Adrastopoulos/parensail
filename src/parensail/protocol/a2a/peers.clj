(ns parensail.protocol.a2a.peers
  "Where the open chats of this computer listen, and who may send to them. Each
  open chat has a private file with its address and its secret. From the secret
  every other chat makes a token that names it as the sender. A program that is
  not Parensail has a directory of its own beside these files, and finds there
  the address of each chat with its own token."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.agent.delegate :as delegate]
            [parensail.session.history :as history])
  (:import [java.io File]
           [java.lang ProcessHandle]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest SecureRandom]
           [java.util Base64]
           [javax.crypto Mac]
           [javax.crypto.spec SecretKeySpec]))

(defn- utf-8 ^bytes [^String text] (.getBytes text StandardCharsets/UTF_8))

(defn- base64 [^bytes data] (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) data))

(defn secret [] (base64 (let [data (byte-array 32)] (.nextBytes (SecureRandom.) data) data)))

(defn token
  "What a caller shows to the chat with this secret."
  [secret caller]
  (let [mac (doto (Mac/getInstance "HmacSHA256") (.init (SecretKeySpec. (utf-8 secret) "HmacSHA256")))]
    (str caller "." (base64 (.doFinal mac (utf-8 caller))))))

(defn caller
  "Who shows this token, or nil if the chat with this secret did not give it."
  [secret shown]
  (when-let [[_ name] (re-matches #"([A-Za-z0-9_-]{1,64})\.[A-Za-z0-9_-]+" (str shown))]
    (when (MessageDigest/isEqual (utf-8 (token secret name)) (utf-8 shown)) name)))

(defn- directory ^File [settings] (io/file (history/shared-directory settings) "peers"))

(defn- programs [settings]
  (filter #(and (.isDirectory ^File %) (re-matches #"[A-Za-z0-9_-]{1,64}" (File/.getName %))) (.listFiles (directory settings))))

(defn- write! [dir id value]
  (history/write-private! dir (str id ".json") (utf-8 (json/write-str value))))

(defn publish! [settings {:keys [id url secret workspace]}]
  (history/shared-directory! settings)
  (let [pid (.pid (ProcessHandle/current))]
    (write! (directory settings) id {:id id :url url :secret secret :workspace workspace :pid pid :started (delegate/started pid)}))
  (doseq [^File program (programs settings)]
    (write! program id {:id id :url url :token (token secret (.getName program)) :workspace workspace})))

(defn withdraw! [settings id]
  (doseq [dir (cons (directory settings) (programs settings))] (io/delete-file (io/file dir (str id ".json")) true)))

(defn open-chats
  "The chats that are open now, except one."
  [settings id]
  (for [^File file (.listFiles (directory settings))
        :when (str/ends-with? (.getName file) ".json")
        :let [{:keys [pid started] :as peer} (try (json/read-str (slurp file) :key-fn keyword) (catch Exception _ nil))]
        ;; A crash leaves the file, and another process can get the number.
        :when (and (:id peer) (not= id (:id peer)) started (= started (delegate/started pid)))]
    peer))

(defn find-chat
  "The open chat with this ID, with the token of the chat that calls it."
  [settings from id]
  (when-let [peer (some #(when (= id (:id %)) %) (open-chats settings from))]
    (assoc peer :token (token (:secret peer) from))))
