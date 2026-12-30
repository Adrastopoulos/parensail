(ns parensail.protocol.workspace
  "The desktop's end of a private connection. A bridge owns no chats, even those it opens."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [parensail.config :as config]
            [parensail.platform.program :as program]
            [parensail.protocol.a2a.peers :as peers]
            [parensail.protocol.desktop :as desktop]
            [parensail.security.sandbox :as sandbox]
            [parensail.session.history :as history]
            [parensail.workspace.process :as process])
  (:import [java.io BufferedReader IOException Writer]
           [java.lang ProcessBuilder$Redirect]
           [java.util.concurrent TimeUnit]))

(defn- summary [settings {:keys [id workspace]}]
  (let [reply (peers/desktop! settings id "summary" {})]
    (if (and (map? reply) (= id (:id reply)))
      reply
      {:id id :title "Open in another client" :workspace (str workspace) :attachable false
       :state (if (= :closed reply) "silent" "unknown")})))

(defn- chats [settings]
  (let [open (vec (peers/open-chats settings nil))
        active (into #{} (map :id) open)
        queries (mapv #(future (summary settings %)) open)]
    (into (mapv deref queries)
          (comp (remove #(or (nil? (:workspace %)) (active (:id %))))
                (map #(assoc (select-keys % [:id :title :workspace]) :attachable false :state "saved")))
          (history/all-recent settings))))

(def ^:private start-limit-ms "How long a chat can take to open." 30000)
(def ^:private ready-limit-ms "How long an open chat can take until clients reach it." 10000)

(defn- owner-command
  "Keeps the trusted application's working directory and class path. Project code and the
  desktop client supply neither the JVM command nor any of its options."
  ^java.util.List []
  (let [props (for [k ["parensail.clojure" "parensail.deps" "parensail.worker-cache"]
                    :let [v (System/getProperty k)] :when v]
                (str "-D" k "=" v))]
    (into [(str (io/file (System/getProperty "java.home") "bin" "java"))
           "--enable-native-access=ALL-UNNAMED" "-XX:+UseSerialGC" "-Xms64m"]
          (concat props ["-cp" (System/getProperty "java.class.path") "clojure.main" "-m" "parensail.session.owner"]))))

(defn- abandon!
  "Ends an owner that was not told to keep its chat, so nobody has reached that chat."
  [^Process owner ^Writer out]
  ;; The end of its input ends it, and it then removes its own temporary files.
  (try (.close out) (catch IOException _ nil))
  (-> (.onExit owner) (.completeOnTimeout nil 5 TimeUnit/SECONDS) .join)
  (when (.isAlive owner) (process/terminate! owner)))

(defn- not-open [cause]
  (ex-info "The chat did not open. Check the workspace, model settings and any other owner." {} cause))

(defn- start!
  "Opens a chat in a process of its own and returns its ID. See `parensail.session.owner`
  for what the two say to each other. Until \"keep\" is sent, a failure ends the process.
  After that the chat can have work of others, so nothing here ends it."
  [file workspace resume]
  (let [owner (program/converse! (doto (ProcessBuilder. (owner-command)) (.redirectError ProcessBuilder$Redirect/DISCARD)))
        ^BufferedReader in (io/reader (.getInputStream owner) :encoding "UTF-8")
        ^Writer out (io/writer (.getOutputStream owner) :encoding "UTF-8")
        tell! (fn [line] (.write out (str line "\n")) (.flush out))
        id (try
             (tell! (json/write-str {:workspace workspace :resume resume :file file}))
             (let [id (process/bounded start-limit-ms #(.readLine in) ::late)]
               (when (= ::late id) (throw (ex-info "The chat did not open in time, so its start was ended. Try it again." {})))
               (when-not (and (string? id) (parse-uuid id) (or (nil? resume) (= id resume))) (throw (not-open nil)))
               (tell! "keep")
               id)
             (catch Throwable e
               (abandon! owner out)
               (throw (if (instance? IOException e) (not-open e) e))))]
    (.close out)
    ;; Only the thread that reads closes the reader, because a close waits for the read.
    (let [ready (process/bounded ready-limit-ms #(with-open [in in] (.readLine in)) ::late)]
      (cond (= id ready) id
            (= ::late ready) (throw (ex-info "The chat did not answer in time. Refresh the list before opening another one." {}))
            :else (throw (not-open nil))))))

(defn- open! [settings file workspace chat]
  (let [folder (sandbox/workspace workspace)]
    (history/check-mount! settings folder)
    (when (and chat (not (:local? (history/locate (assoc settings :workspace folder) chat))))
      (throw (ex-info "This chat belongs to a different workspace." {})))
    (let [existing (when chat (some #(when (= (:id %) chat) %) (peers/open-chats settings nil)))
          id (if existing chat (start! file folder chat))]
      (summary settings {:id id :workspace folder}))))

(defn- view! [settings id generation cursor]
  (let [reply (peers/desktop! settings id "view" {:generation generation :cursor cursor})]
    (when-not (map? reply)
      (throw (ex-info "The live chat is unavailable. Refresh the list to find its owner." {})))
    (:view reply)))

(defn- act! [settings chat op fields]
  (let [result (peers/desktop! settings chat op fields)]
    (when-not (boolean? (:done result))
      (throw (ex-info "The chat did not confirm this request. Check its state before repeating it." {})))
    (:done result)))

(defn serve! [opts]
  (let [file (some-> (:config opts) config/settings-file .getCanonicalPath)
        settings (config/read-config file)]
    (desktop/serve! {:list! #(chats settings)
                     :open! (partial open! settings file)
                     :view! (partial view! settings)
                     :act! (partial act! settings)})))
