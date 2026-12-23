(ns parensail.commands
  (:require [clojure.string :as str])
  (:import [java.time Duration Instant ZoneId]
           [java.time.format DateTimeFormatter]))

(def ^:private common
  [["Session"
    [["/help [NAME]" "List commands or explain one command"]
     ["/status" "Show workspace, model, permissions and activity"]
     ["/stop" "Cancel current and queued work, keeping this session"]
     ["/exit" "Close this session and return to the shell"]]]
   ["Access"
    [["/tools" "List available REPL functions"]
     ["/read PATH" "Grant read access and restart the REPL"]
     ["/permissions [workspace|auto|ask|reset]" "Auto blocks ungranted host actions without interrupting work"]]]])

(def ^:private chat
  [["Models"
    [["/model [ID]" "Show or change the model"]
     ["/models" "List available models"]
     ["/effort [LEVEL]" "Show or set reasoning effort for subsequent turns"]]]
   ["Chat"
    [["/new" "Start a new conversation"]
     ["/resume [ID]" "List or reopen workspace sessions"]
     ["/continue" "Continue interrupted work"]
     ["/reload" "Restart the installed runtime and resume"]]]
   ["Work"
    [["/persist TIME GOAL" "Work unattended until finished or the time limit (e.g. 2h)"]
     ["/queue [MESSAGE]" "List pending work or send a separate follow-up after this turn"]
     ["/jobs" "Show reviewer status"]
     ["/diff [PATH]" "Show tracked edits and new files, or inspect one file"]]]
   ["Context"
    [["/context" "Show loaded instructions, message counts and context limits"]
     ["/skills [NAME]" "List available skills or inspect one locally"]]]
   ["REPL"
    [["/repl FORM" "Evaluate Clojure directly"]
     ["/trace [quiet|compact|full]" "Change live detail, or press Ctrl+T to cycle"]
     ["/last [N]" "Expand the latest cell (Ctrl+O) or the last N cells, up to 20"]]]])

(defn- groups [direct?]
  (if direct? common (into common chat)))

(defn entries [direct?]
  (into [] (mapcat second) (groups direct?)))

(defn- name-of [[usage]] (first (str/split usage #" ")))

(defn help [direct? topic]
  (cond
    (str/blank? topic)
    (str/join "\n" (for [[label items] (groups direct?)]
                     (format "%-9s %s" label (str/join "  " (map name-of items)))))
    (= topic "keys")
    (str "Tab             Complete selection\n"
         "Alt+Enter       New line\n"
         "Ctrl+R          Search history\n"
         "Ctrl+C          Interrupt\n"
         "Ctrl+D          Exit on empty input"
         (when-not direct?
           (str "\nCtrl+O          Expand latest cell\n"
                "Ctrl+T          Cycle trace detail\n"
                "Alt+Y / N / A   Allow once, deny, allow exact request for session\n"
                "Enter           Steer active work; /queue waits for a new turn")))
    :else
    (let [command (str "/" (str/replace-first (str/trim topic) #"^/" ""))]
      (if-let [[usage description] (some #(when (= command (name-of %)) %) (entries direct?))]
        (str usage "  " description)
        (str "Unknown command: " command)))))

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
        matches (filter #(str/starts-with? (name-of %) command) options)]
    (for [entry matches] [(name-of entry) (second entry)])))

(defn- file-options [query files]
  (let [part (str/lower-case query)]
    (->> (files)
         (filter #(str/includes? (str/lower-case %) part))
         (take 100)
         (sort-by (juxt #(not (str/starts-with? (str/lower-case %) part)) count))
         (map (fn [path] [(str "@" (if (str/includes? path " ") (pr-str path) path)) nil])))))

(defn completions [direct? input {:keys [models recent pending skills files]}]
  (if-let [[_ query] (when (and files (not direct?) (not (str/starts-with? input "/")))
                       (re-find #"(?:^|\s)@([^\s@]*)$" input))]
    (file-options query files)
    (when (and (str/starts-with? input "/") (not (str/includes? input "\n")))
      (let [[command arg] (str/split input #"\s+" 2)]
        (if (nil? arg)
          (command-completions direct? command pending)
          (when-not (str/includes? arg " ")
            (let [values (case command
                           "/model" (when-not direct? (models))
                           "/help" (cons "keys" (map #(subs (name-of %) 1) (entries direct?)))
                           "/effort" (when-not direct? ["default" "low" "medium" "high" "xhigh"])
                           "/trace" (when-not direct? ["quiet" "compact" "full"])
                           "/skills" (when-not direct? (keys skills))
                           "/resume" (when-not direct? (map #(subs (:id %) 0 8) (recent)))
                           "/permissions" ["workspace" "auto" "ask" "reset"]
                           ("/allow" "/deny") (when pending [(str pending)])
                           nil)]
              (for [v values :when (and (string? v) (str/starts-with? v arg))] [v nil]))))))))

(def ^:private date-format
  (.withZone (DateTimeFormatter/ofPattern "MMM d HH:mm") (ZoneId/systemDefault)))

(defn sessions [items]
  (if (seq items)
    (str/join "\n" (for [{:keys [id title updated-at interrupted?]} items]
                     (str (subs id 0 8) "  " (.format date-format (Instant/ofEpochMilli updated-at))
                          "  " (when interrupted? "[interrupted] ") title)))
    "No saved sessions in this workspace."))
