(ns integration.start-test
  "The start of the terminal application as a person sees it: real processes, a virtual
  terminal and a local model."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.security.sandbox :as sandbox]
            [parensail.server :as server]
            [parensail.ui.glass :as glass]
            [support.http :as http])
  (:import [com.sun.net.httpserver HttpExchange]
           [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent LinkedBlockingQueue]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(defn- answer [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- model
  "Gives these answers to prompts. The terminal also asks for the list of models."
  [answers]
  (let [left (atom answers)]
    (repeat (fn [^HttpExchange exchange]
              ((if (= "GET" (.getRequestMethod exchange))
                 (http/respond 200 {} "{\"data\":[]}")
                 (ffirst (swap-vals! left rest)))
               exchange)))))

(defn- plain [text] (str/replace (str text) #"\033\[[0-9;]*m" ""))

(defn- with-app
  "Runs the application. Calls opened! with a function that types, as soon as there is a
  terminal. Then calls f with that function, one that waits until the screen has a text,
  and the future of the application."
  [settings answers opened! f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "start" (make-array FileAttribute 0))))
        workspace (doto (io/file root "work") .mkdir)
        settings (merge {:workspace (str workspace) :state-dir (io/file root "state") :guidance-dir (io/file root "none")
                         :model "m" :save? true :interactive? true}
                        settings)
        screens (LinkedBlockingQueue.)
        ;; A change of the screen is an event, so nothing here has to look again and again.
        shows! (fn [text]
                 (loop [seen []]
                   (let [{:keys [frame starting]} (.take screens)
                         shown (plain (str/join "\n" (cons starting (:rows frame))))]
                     (if (str/includes? shown text) (conj seen shown) (recur (conj seen shown))))))]
    (try
      (http/with-provider :openai-chat (model answers)
        (fn [connection _]
          (with-open [term (LineDisciplineTerminal. "test" "xterm-256color" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
            (.setSize term (Size. 100 30))
            (let [current (promise)
                  type! #(glass/typed! @current %)
                  connect (fn [options]
                            (let [opened (assoc (glass/open term options) :close! (constantly nil))]
                              (add-watch (:state opened) ::screen (fn [_ _ _ now] (.put screens (select-keys now [:frame :starting]))))
                              (deliver current opened)
                              opened))
                  start! glass/start!]
              (with-redefs [glass/connect connect
                            glass/start! (fn [& args] (apply start! args) (opened! type!))]
                (let [running (future (server/run (assoc settings :connection connection)))]
                  (f type! shows! running)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest what-is-typed-before-the-interface-opens-is-not-lost
  (with-app {} [(answer "Early answer.")] (fn [type!] (type! "Earl") (type! "y question\r"))
    (fn [type! shows! running]
      (let [seen (shows! "Early answer.")]
        (is (some #(str/includes? % "Starting… program loaded") seen))
        (is (some #(str/includes? % "Early question") seen))
        (is (not (str/includes? (peek seen) "Starting…"))))
      (type! "(exit)\r")
      (is (str/includes? (str @running) "--resume")))))

(deftest a-person-can-leave-while-the-live-process-does-not-start
  (let [process (promise)]
    (with-redefs [sandbox/launch-image (fn []
                                         (let [silent (.start (ProcessBuilder. ["sleep" "600"]))]
                                           (deliver process silent)
                                           silent))]
      (with-app {} [] (fn [_])
        (fn [type! shows! running]
          (shows! "Starting…")
          @process
          (type! "\003")
          (is (nil? @running))
          (is (not (.isAlive ^Process @process))))))))
