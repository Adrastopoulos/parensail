(ns parensail.security.rules
  "Permission rules such as Bash(git push *), WebFetch(domain:example.org), WebSearch,
  mcp__server__tool and Edit(//directory/**). They are written and compared as those of
  Claude Code: https://code.claude.com/docs/en/permissions"
  (:require [clojure.string :as str]
            [parensail.workspace.command-line :as command-line])
  (:import [java.net URI]
           [java.util.regex Pattern]))

;; Shell lines

(def ^:private pieces
  #"(?s)'[^']*'|\"(?:\\.|[^\"\\])*\"|\\.|(?:[0-9]?>&[0-9]|(?:[0-9&]?>>?) ?/dev/null)(?![^\s;|&])|&&|\|\|?&?|[;&\n]|\$[('\"]|[<>]\(|(?<![^\s;|&(])#|[`(){}<>]|[^'\"\\;&|\n$`(){}<>#0-9]+|.")

(def ^:private keywords #{"if" "then" "else" "elif" "fi" "for" "while" "until" "do" "done" "case" "esac" "function" "select" "!" "[["})

(defn commands
  "The commands of a shell line as :parts, for example two for `make && make install`.
  :whole? is false when the line has more than commands in a row, such as a redirection
  to a file, a substitution or a comment. Then only its own text can allow it."
  [line]
  (let [{:keys [parts part whole? open?]}
        (reduce (fn [{:keys [part] :as found} ^String piece]
                  (let [cut #(-> found (update :parts conj part) (assoc :part ""))]
                    (cond
                      (re-matches #"&&|\|\|?&?|[;&\n]" piece) (assoc (cut) :open? (boolean (re-matches #"&&|\|\|?&?" piece)))
                      (re-matches #"\$[('\"]|[<>]\(|[`(){}<>#]" piece) (assoc (cut) :whole? false)
                      ;; A substitution within a text also runs commands.
                      (and (str/starts-with? piece "\"") (re-find #"(?<!\\)(?:`|\$\()" piece))
                      (-> found (update :part str piece) (assoc :whole? false)
                          (update :parts into (:parts (commands (str/replace (subs piece 1 (dec (count piece))) #"\\([\"`$])" "$1")))))
                      ;; A quote that nothing closes.
                      (#{"'" "\"" "\\"} piece) (assoc found :whole? false)
                      :else (update found :part str piece))))
                {:parts [] :part "" :whole? true} (re-seq pieces (str/replace line "\\\n" " ")))
        parts (into [] (comp (map str/trim) (remove str/blank?)) (conj parts part))]
    {:parts parts
     :whole? (and whole? (not (and open? (str/blank? part))) (not-any? #(keywords (first (str/split % #"\s+"))) parts))}))

(defn- unwrapped
  "A command without what only runs it, such as timeout 30."
  [command]
  (str/replace command #"^(?:(?:timeout(?: -\S+)* \S+|time|nice(?: -n ?\S+)?|nohup|stdbuf(?: -\S+)+|command(?! -)) +)+" ""))

(defn- unassigned [command] (str/replace command #"^(?:[A-Za-z_]\w*=(?:'[^']*'|\"[^\"]*\"|\S)* +)+" ""))

;; Matching

(defn- parse [rule]
  (when (string? rule)
    (when-let [[_ tool text] (re-matches #"(?s)([A-Za-z*][\w*-]*)(?:\((.*)\))?" rule)]
      {:tool tool :text (when-not (= "*" text) text)})))

(defn- glob [text star] (str/join star (map #(if (= "" %) "" (Pattern/quote %)) (str/split text #"\*" -1))))

(defn- command-matches? [pattern command]
  (let [pattern (str/replace pattern #":\*$" " *")]
    (boolean (re-matches (re-pattern (str "(?s)" (if (= (str/index-of pattern "*") (dec (count pattern)))
                                                   ;; `git push *` also allows `git push`.
                                                   (if (str/ends-with? pattern " *")
                                                     (str (Pattern/quote (subs pattern 0 (- (count pattern) 2))) "(?:\\s.*)?")
                                                     (glob pattern ".*"))
                                                   (glob pattern ".*"))))
                         command))))

(defn- host [url] (some-> (try (.getHost (URI/create url)) (catch IllegalArgumentException _ nil)) str/lower-case (str/replace #"\.$" "")))

(defn- domain-matches? [pattern url]
  (when-let [[_ domain] (re-matches #"domain:(.+)" pattern)]
    (let [domain (str/replace (str/lower-case domain) #"\.$" "")
          [below domain] (if (str/starts-with? domain "*.") [".+\\." (subs domain 2)] ["" domain])]
      (boolean (or (= "*" domain) (re-matches (re-pattern (str below (glob domain "[^.]*"))) (or (host url) "")))))))

(defn- directory-matches? [pattern path]
  (when-let [[_ directory] (re-matches #"/(/.+?)(?:/\*\*)?" pattern)]
    (or (= path directory) (str/starts-with? path (str directory "/")))))

(defn- plain "A name as it stands in a rule." [text] (str/replace (name text) #"[^\w*-]" "_"))

(defn- uses
  "What an action does, as the :tool and the texts that a rule is compared with. :commands
  are those of a shell line."
  [{:keys [outside-sandbox GET search mcp tool add-dir]}]
  (cond
    outside-sandbox (let [line (command-line/text outside-sandbox)
                          shell? (= ["/bin/sh" "-c" line] outside-sandbox)
                          {:keys [parts whole?]} (if shell? (commands line) {:parts [line] :whole? true})]
                      {:tool "Bash" :line line :texts parts :whole? whole? :matches? command-matches?})
    GET {:tool "WebFetch" :texts [GET] :whole? true :matches? domain-matches?}
    search {:tool "WebSearch" :texts [search] :whole? true :matches? (constantly false)}
    mcp {:tool (str "mcp__" (plain mcp) "__" (plain (str tool))) :server (str "mcp__" (plain mcp)) :texts [""] :whole? true :matches? (constantly false)}
    add-dir {:tool "Edit" :texts [add-dir] :whole? true :matches? directory-matches?}))

(defn- names?
  "Whether a rule is about this tool. Only a rule that denies or asks can name each server
  with a *."
  [{:keys [tool server]} rule strict?]
  (or (= tool (:tool rule)) (= server (:tool rule))
      (and (re-find (if strict? #"\*" #"^mcp__[^*]+__.*\*") (:tool rule))
           (boolean (re-matches (re-pattern (glob (:tool rule) ".*")) tool)))))

(defn- forms
  "The ways to write a command that a rule is compared with."
  [tool text strict?]
  (if (= "Bash" tool) (distinct (cond-> [text (unwrapped text)] strict? (conj (unwrapped (unassigned text))))) [text]))

(defn- first-match [{:keys [tool matches?] :as use} rules text strict?]
  (some (fn [rule]
          (let [{pattern :text :as parsed} (parse rule)]
            (when (and (names? use parsed strict?) (or (nil? pattern) (some #(matches? pattern %) (forms tool text strict?)))) rule)))
        rules))

(defn decide
  "What rules say about an action: [:deny rule], [:ask rule], [:allow rule] or nil. A rule
  that denies or asks counts for each part of a shell line. A line is allowed when a rule
  allows each part, or names the whole line."
  [{:keys [deny ask allow]} action]
  (when-let [{:keys [line texts whole?] :as use} (uses action)]
    (let [texts (distinct (cond->> texts line (cons line)))
          stopped (fn [rules] (some #(first-match use rules % true) texts))
          allowed (fn [text] (first-match use allow text false))
          exact? (fn [rule] (let [{:keys [tool text]} (parse rule)] (and (= "Bash" tool) (or (nil? text) (= line text)))))]
      (or (some->> (stopped deny) (vector :deny))
          (some->> (stopped ask) (vector :ask))
          (when-let [rule (or (when line (some #(when (exact? %) %) allow))
                              (when (and whole? (seq (:texts use)) (every? allowed (:texts use))) (allowed (first (:texts use)))))]
            [:allow rule])))))

;; Rules for an answer

(def ^:private unlimited
  "Programs that run any command, so that their name limits nothing."
  #{"sh" "bash" "zsh" "dash" "fish" "sudo" "doas" "su" "env" "xargs" "python" "python3" "node" "ruby" "perl" "php" "osascript"})

(defn- command-rule
  "A rule for a command with other arguments, or for exactly this one. Nil if a rule cannot
  name it."
  [command]
  (let [[program word] (str/split (unwrapped command) #"\s+")
        exact (when-not (str/includes? command "*") (str "Bash(" command ")"))]
    (cond
      (or (unlimited (last (str/split program #"/"))) (re-find #"[=$'\"\\~*?]" program)) exact
      (and word (re-matches #"[a-z][\w:-]*" word)) (str "Bash(" program " " word " *)")
      :else (str "Bash(" program " *)"))))

(defn suggestions
  "The rules that allow an action and what is like it, or nil."
  [{:keys [outside-sandbox GET search mcp add-dir] :as action}]
  (let [{:keys [tool texts whole?]} (uses action)]
    (cond
      outside-sandbox (let [rules (map command-rule texts)]
                        (when (and whole? (<= 1 (count texts) 5) (every? some? rules)) (vec (distinct rules))))
      GET (when-let [host (host GET)] [(str "WebFetch(domain:" host ")")])
      (or search mcp) [tool]
      add-dir [(str "Edit(/" add-dir "/**)")])))

(defn check!
  "The rules of a settings file, by :allow, :ask and :deny, or an error that names the one
  that is not valid."
  [rules]
  (when-not (and (or (nil? rules) (map? rules)) (every? #{:allow :ask :deny} (keys rules)) (every? sequential? (vals rules)))
    (throw (ex-info "Expected :permissions {:allow [\"Bash(git push *)\"] :ask [] :deny []}." {})))
  (doseq [rule (mapcat val rules) :let [{:keys [tool text]} (parse rule)]]
    (when-not (case tool
                nil false
                ("Bash" "WebSearch" "*") (or (nil? text) (= "Bash" tool))
                "WebFetch" (or (nil? text) (str/starts-with? text "domain:"))
                "Edit" (or (nil? text) (str/starts-with? text "//"))
                (and (str/starts-with? tool "mcp__") (nil? text)))
      (throw (ex-info (str "This is not a permission rule: " (pr-str rule) ". Write it as Bash(git push *), WebFetch(domain:example.org), WebSearch, mcp__server__tool or Edit(//directory/**).") {}))))
  rules)
