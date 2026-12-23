(ns parensail.commands
  (:require [clojure.string :as str])
  (:import [java.time Duration Instant ZoneId]
           [java.time.format DateTimeFormatter]))

(def ^:private common
  [["Session"
    [["/help [NAME]" "List commands or explain one command"]
     ["/status" "Show workspace, model, permissions and activity"]
     ["/stop" "Cancel work and clear queued messages"]
     ["/exit" "Close the session"]]]
   ["Access"
    [["/tools" "List available REPL functions"]
     ["/read PATH" "Grant read access and restart the REPL"]
     ["/permissions [workspace|auto|ask|reset]" "Auto blocks ungranted host actions without interrupting work"]]]])

(def ^:private chat
  [["Models"
    [["/model [ID]" "Show or change the model"]
     ["/models" "List available models"]]]
   ["Conversation"
    [["/new" "Start a new conversation"]
     ["/resume [ID]" "List or reopen workspace sessions"]
     ["/continue" "Continue interrupted work"]
     ["/reload" "Restart the installed runtime and resume"]]]
   ["Work"
    [["/persist TIME GOAL" "Work unattended until finished or the time limit (e.g. 2h)"]
     ["/jobs" "Show reviewer status"]]]
   ["REPL"
    [["/repl FORM" "Evaluate Clojure directly"]
     ["/last" "Inspect the last cell and result"]]]])

(defn- groups [direct?]
  (if direct? common (into common chat)))

(defn entries [direct?]
  (into [] (mapcat second) (groups direct?)))

(defn- name-of [[usage]] (first (str/split usage #" ")))

(defn help [direct? topic]
  (if (str/blank? topic)
    (str/join "\n"
              (cons "/help NAME for usage and description"
                    (for [[label items] (groups direct?)]
                      (format "%-14s %s" (str label ":") (str/join "  " (map name-of items))))))
    (let [command (str "/" (str/replace-first (str/trim topic) #"^/" ""))]
      (if-let [[usage description] (some #(when (= command (name-of %)) %) (entries direct?))]
        (str usage "  " description)
        (str "Unknown command: " command ". Use /help.")))))

(defn parse [input]
  (let [line (str/trim input)]
    (cond
      (#{"exit" "quit" "/exit" "/quit"} line) ["/exit"]
      (str/starts-with? line "/") (str/split line #"\s+" 2)
      :else [nil input])))

(defn duration [value]
  (let [[_ digits unit] (when value (re-matches #"([1-9][0-9]{0,4})([smh])" value))
        seconds (when digits (* (parse-long digits) ({"s" 1 "m" 60 "h" 3600} unit)))]
    (when-not (and seconds (<= seconds 86400))
      (throw (ex-info "Use a duration from 1s to 24h, for example 30m or 8h." {})))
    (Duration/ofSeconds seconds)))

(defn- command-completions [direct? command pending]
  (let [options (cond-> (entries direct?)
                  pending (conj ["/allow" "Allow a request"] ["/deny" "Deny a request"]))
        matches (filter #(str/starts-with? (name-of %) command) options)
        detailed? (<= (count matches) 4)]
    (for [entry matches]
      [(name-of entry) (when detailed? (second entry))])))

(defn completions [direct? input {:keys [models recent pending]}]
  (when (and (str/starts-with? input "/") (not (str/includes? input "\n")))
    (let [[command arg] (str/split input #"\s+" 2)]
      (if (nil? arg)
        (command-completions direct? command pending)
        (when-not (str/includes? arg " ")
          (let [values (case command
                         "/model" (when-not direct? (models))
                         "/resume" (when-not direct? (map #(subs (:id %) 0 8) (recent)))
                         "/permissions" ["workspace" "auto" "ask" "reset"]
                         ("/allow" "/deny") (when pending [(str pending)])
                         nil)]
            (for [v values :when (and (string? v) (str/starts-with? v arg))] [v nil])))))))

(def ^:private date-format
  (.withZone (DateTimeFormatter/ofPattern "MMM d HH:mm") (ZoneId/systemDefault)))

(defn sessions [items]
  (if (seq items)
    (str/join "\n" (for [{:keys [id title updated-at interrupted?]} items]
                     (str (subs id 0 8) "  " (.format date-format (Instant/ofEpochMilli updated-at))
                          "  " (when interrupted? "[interrupted] ") title)))
    "No saved sessions in this workspace."))
