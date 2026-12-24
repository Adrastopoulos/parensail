(ns parensail.commands
  (:require [clojure.string :as str])
  (:import [java.time Duration Instant ZoneId]
           [java.time.format DateTimeFormatter]
           [java.util.regex Pattern]))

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
     ["/resume [ID or title]" "List or filter workspace sessions; arrows select, Enter opens"]
     ["/fork" "Branch this conversation with a fresh REPL and independent history"]
     ["/continue" "Continue interrupted work"]
     ["/reload" "Restart the installed runtime and resume"]]]
   ["Work"
    [["/persist TIME GOAL" "Work unattended until finished or the time limit (e.g. 2h)"]
     ["/queue [MESSAGE]" "List pending work or send a separate follow-up after this turn"]
     ["/jobs" "Show reviewer status"]
     ["/diff [PATH]" "Show tracked edits and new files, or inspect one file"]]]
   ["Context"
    [["/context" "Show loaded instructions, message counts and context limits"]
     ["/recall [#N] [TEXT]" "Search this conversation, read #N, or search before #N"]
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

(defn mention
  "Active trailing file reference, with the UTF-16 offset of @. Quote paths
  containing spaces; a closing quote or unquoted whitespace ends completion."
  [line]
  (when (and (str/includes? line "@") (not (str/starts-with? (str/triml line) "/")))
    (let [m (re-matcher #"(?:^|\s)(@)(?:\"((?:[^\"\\\r\n]|\\[\"\\])*+)|([^\s@\"\\]*))\z" line)]
      (when (.find m)
        {:start (.start m 1)
         :query (or (.group m 3) (str/replace (.group m 2) #"\\([\"\\])" "$1"))}))))

(defn- reference [path]
  [(str "@" (if (re-find #"[\s@\"\\]" path) (pr-str path) path)) nil])

(defn- ranked-files [^String query paths]
  ;; Preserve catalog order within ranks, retaining at most one menu per rank.
  (let [flags (bit-or Pattern/LITERAL Pattern/CASE_INSENSITIVE Pattern/UNICODE_CASE)
        matcher (re-matcher (Pattern/compile query flags) "")
        ranks (vec (repeatedly 4 #(java.util.ArrayList.)))
        n (count query)]
    (doseq [^String path paths
            :when (.find (.reset matcher path))]
      (let [rank (cond
                   (= n (count path)) 0
                   (and (= n (- (count path) (inc (.lastIndexOf path "/"))))
                        (.regionMatches path true (- (count path) n) query 0 n)) 1
                   (zero? (.start matcher)) 2
                   :else 3)
            ^java.util.ArrayList bucket (nth ranks rank)]
        (when (< (.size bucket) 100) (.add bucket path))))
    (mapcat identity ranks)))

(defn- file-options [query files]
  (let [paths (files)]
    (into [] (comp (take 100) (map reference))
          (if (empty? query) paths (ranked-files query paths)))))

(def ^:private date-format
  (.withZone (DateTimeFormatter/ofPattern "MMM d HH:mm") (ZoneId/systemDefault)))

(defn- session-description [{:keys [title updated-at interrupted?]}]
  (str (.format date-format (Instant/ofEpochMilli updated-at))
       "  " (when interrupted? "[interrupted] ") title))

(defn matching-sessions
  "An ID prefix wins over a coincidental title. Never choose between matches."
  [items query]
  (let [part (.toLowerCase (str/trim query) java.util.Locale/ROOT)]
    (cond
      (empty? part) items
      (re-matches #"[0-9a-f]{8}(?:-[0-9a-f]{0,4}){0,3}(?:-[0-9a-f]{0,12})?" part)
      (filter #(str/starts-with? (:id %) part) items)
      :else
      (or (when (re-matches #"[0-9a-f]{1,7}" part)
            (seq (filter #(str/starts-with? (:id %) part) items)))
          (filter #(str/includes? (.toLowerCase ^String (:title %) java.util.Locale/ROOT) part) items)))))

(defn completions [direct? input {:keys [models recent pending skills files]}]
  (if-let [{:keys [query]} (when (and files (not direct?)) (mention input))]
    (file-options query files)
    (when (and (str/starts-with? input "/") (not (str/includes? input "\n")))
      (let [[command arg] (str/split input #"\s+" 2)]
        (cond
          (nil? arg) (command-completions direct? command pending)
          (= command "/resume")
          (when (and recent (not direct?))
            (for [item (matching-sessions (recent) arg)]
              [(:id item) (session-description item)]))
          (not (str/includes? arg " "))
          (let [values (case command
                         "/model" (when-not direct? (models))
                         "/help" (cons "keys" (map #(subs (name-of %) 1) (entries direct?)))
                         "/effort" (when-not direct? ["default" "low" "medium" "high" "xhigh"])
                         "/trace" (when-not direct? ["quiet" "compact" "full"])
                         "/skills" (when-not direct? (keys skills))
                         "/permissions" ["workspace" "auto" "ask" "reset"]
                         ("/allow" "/deny") (when pending [(str pending)])
                         nil)]
            (for [v values :when (and (string? v) (str/starts-with? v arg))] [v nil])))))))

(defn sessions [items]
  (if (seq items)
    (str/join "\n" (for [item items]
                     (str (subs (:id item) 0 8) "  " (session-description item))))
    "No saved sessions in this workspace."))
