(ns programs
  "Which programs a command would run, read from its text without running it. A
  policy can then judge what a command does, and not the words that occur in it.
  This describes honest commands. It is no boundary: a program can run others.
  To use it, put this file beside your policy file, as policy.clj does."
  (:require [clojure.string :as str])
  (:import [java.util.regex Matcher Pattern]))

;; Reading. A word is a map of its :text without quotes, whether a part is
;; :dynamic?, which only the shell can know, and the :nested token lists of the
;; commands inside it. The other tokens are {:op text} and {:redirect text}.

(defn- at
  "The match of a pattern that starts exactly at i, or nil."
  [^Pattern pattern ^String s i]
  (let [^Matcher matcher (.region (.matcher pattern s) i (count s))]
    (when (.lookingAt matcher) (.group matcher))))

(defn- unclear! []
  (throw (ex-info "This shell line cannot be read." {::unclear true})))

(declare tokens word)

(defn- parens-end
  "The index after the bracket that closes the one before i."
  [^String s i]
  (loop [i i, depth 1]
    (cond (zero? depth) i
          (>= i (count s)) (unclear!)
          :else (recur (inc i) (case (.charAt s i) \( (inc depth) \) (dec depth) depth)))))

(defn- arithmetic-end
  "The index after ((…)), whose first two brackets end before i, or nil if this is
  a group in a group."
  [^String s i]
  (let [inner (parens-end s i)]
    (when (and (< inner (count s)) (= \) (.charAt s inner))) (inc inner))))

(declare expansion)

(defn- double-quoted
  "Reads the text up to an end character, in which only $, ` and \\ are special.
  Returns the word and the index after the end."
  [^String s i end]
  (let [text (StringBuilder.)]
    (loop [i i, dynamic? false, nested []]
      (if (>= i (count s))
        (if end (unclear!) [{:text (str text) :dynamic? dynamic? :nested nested} i])
        (let [c (.charAt s i)]
          (cond
            (= c end) [{:text (str text) :dynamic? dynamic? :nested nested} (inc i)]
            (and (= \\ c) (< (inc i) (count s)))
            (let [following (.charAt s (inc i))]
              (cond (= \newline following) nil
                    (#{\$ \` \" \\} following) (.append text following)
                    :else (.append (.append text c) following))
              (recur (+ i 2) dynamic? nested))
            (#{\$ \`} c) (if-let [[more end] (expansion s i)]
                           (do (.append text s (int i) (int end))
                               (recur (long end) true (into nested more)))
                           (do (.append text c) (recur (inc i) dynamic? nested)))
            :else (do (.append text c) (recur (inc i) dynamic? nested))))))))

(defn- brace-end [^String s i]
  (loop [i i]
    (if (>= i (count s))
      (unclear!)
      (case (.charAt s i)
        \} (inc i)
        \\ (recur (+ i 2))
        \' (let [end (.indexOf s "'" (int (inc i)))] (if (neg? end) (unclear!) (recur (inc end))))
        \" (recur (long (second (double-quoted s (inc i) \"))))
        (\$ \`) (recur (long (if-let [[_ end] (expansion s i)] end (inc i))))
        (recur (inc i))))))

(defn- expansion
  "What $ or ` at i stands for: the commands inside it and the index after it.
  Nil for a plain $."
  [^String s i]
  (let [arithmetic (when (.startsWith s "$((" i) (arithmetic-end s (+ i 3)))]
    (cond
      arithmetic [(:nested (first (double-quoted (subs s (+ i 3) (- arithmetic 2)) 0 nil))) arithmetic]
      (.startsWith s "$(" i) (let [[inner end] (tokens s (+ i 2) true)] [[inner] end])
      (.startsWith s "${" i) (let [end (brace-end s (+ i 2))]
                               [(:nested (first (double-quoted (subs s (+ i 2) (dec end)) 0 nil))) end])
      (= \` (.charAt s i)) (if-let [quoted (at #"`(?:[^`\\]|\\[\s\S])*+`" s i)]
                             [[(first (tokens (str/replace (subs quoted 1 (dec (count quoted))) #"\\([$`\\])" "$1") 0 false))]
                              (+ i (count quoted))]
                             (unclear!))
      :else (when-let [variable (at #"\$(?:[A-Za-z_]\w*|[0-9@*#?$!-])" s i)] [[] (+ i (count variable))]))))

(def ^:private assignment #"(?s)([A-Za-z_]\w*)(?:\[[^\]]*\])?\+?=(.*)")

(defn- join-words [{:keys [text dynamic? nested]} more]
  {:text (str text (:text more)) :dynamic? (or dynamic? (:dynamic? more)) :nested (into nested (:nested more))})

(defn- word
  "Reads one word that starts at i. ends has the characters that end it."
  [^String s i ends]
  (loop [i i, found {:text "" :dynamic? false :nested []}]
    (if (or (>= i (count s)) (contains? ends (.charAt s i)))
      (if (and (< i (count s)) (= \( (.charAt s i)) (re-matches #"[A-Za-z_]\w*\+?=" (:text found)))
        ;; The words of an array are data. Only what is inside them runs.
        (let [[values end] (tokens s (inc i) true)]
          [(update found :nested into (mapcat :nested) values) end])
        [found i])
      (let [c (.charAt s i)
            literal #(join-words found {:text %})]
        (cond
          (= \' c) (let [end (.indexOf s "'" (int (inc i)))]
                     (if (neg? end) (unclear!) (recur (inc end) (literal (subs s (inc i) end)))))
          (= \" c) (let [[more end] (double-quoted s (inc i) \")] (recur (long end) (join-words found more)))
          (.startsWith s "$'" i) (if-let [quoted (at #"\$'(?:[^'\\]|\\[\s\S])*+'" s i)]
                                   ;; Its escapes can stand for any character.
                                   (recur (+ i (count quoted))
                                          (join-words found {:text (subs quoted 2 (dec (count quoted))) :dynamic? (str/includes? quoted "\\")}))
                                   (unclear!))
          (.startsWith s "$\"" i) (recur (inc i) found)
          (= \\ c) (recur (+ i 2) (literal (let [next-char (when (< (inc i) (count s)) (.charAt s (inc i)))]
                                             (when-not (= \newline next-char) next-char))))
          (#{\$ \`} c) (if-let [[nested end] (expansion s i)]
                         (recur (long end) (join-words found {:text (subs s i end) :dynamic? true :nested nested}))
                         (recur (inc i) (literal c)))
          :else (recur (inc i) (literal c)))))))

(def ^:private word-ends #{\space \tab \return \newline \; \& \| \< \> \( \)})

(defn- test-end
  "Reads [[ … ]], in which brackets, < and && are not those of the shell."
  [^String s i]
  (loop [i i, nested []]
    (cond
      (>= i (count s)) (unclear!)
      (Character/isWhitespace (.charAt s i)) (recur (inc i) nested)
      :else (let [[{:keys [text] :as found} end] (word s i #{\space \tab \return \newline})]
              (if (= "]]" text)
                [{:text "]]" :dynamic? false :nested nested} end]
                (recur (long end) (into nested (:nested found))))))))

(defn- here-documents
  "Skips the texts that follow a line. Returns what runs inside them and the index after them."
  [^String s i documents]
  (reduce (fn [[nested i] {:keys [end tabs? literal?]}]
            (loop [from i]
              (when (>= from (count s)) (unclear!))
              (let [line-end (let [n (.indexOf s "\n" (int from))] (if (neg? n) (count s) n))
                    line (subs s from line-end)
                    after (min (count s) (inc line-end))]
                (if (= end (if tabs? (str/replace line #"^\t+" "") line))
                  [(cond-> nested (not literal?) (into (:nested (first (double-quoted (subs s i from) 0 nil))))) after]
                  (recur (long after))))))
          [[] i] documents))

(def ^:private keywords
  "Words after which another command starts."
  #{"if" "then" "elif" "else" "while" "until" "do" "!" "{" "time" "coproc"})

(defn- tokens
  "Reads from i to the end, or to the bracket that closes a group. Returns the
  tokens and the index after them."
  [^String s i group?]
  (loop [i i, found [], depth 0, documents []]
    (let [start? (let [{:keys [text op]} (peek found)] (or (empty? found) op (keywords text)))]
      (cond
        (>= i (count s)) (if (or group? (seq documents)) (unclear!) [found i])
        (#{\space \tab \return} (.charAt s i)) (recur (inc i) found depth documents)
        (.startsWith s "\\\n" i) (recur (+ i 2) found depth documents)
        (= \# (.charAt s i)) (recur (+ i (count (at #"[^\n]*" s i))) found depth documents)
        (= \newline (.charAt s i)) (let [[nested end] (here-documents s (inc i) documents)]
                                     (recur (long end) (cond-> (conj found {:op "\n"}) (seq nested) (conj {:text "" :nested nested} {:op "\n"})) depth []))
        (and start? (.startsWith s "((" i) (arithmetic-end s (+ i 2))) (recur (long (arithmetic-end s (+ i 2))) found depth documents)
        (and start? (at #"\[\[\s" s i)) (let [[end-word end] (test-end s (+ i 2))]
                                          (recur (long end) (conj found {:text "[[" :nested []} end-word) depth documents))
        (at #"[<>]\(" s i) (let [[inner end] (tokens s (+ i 2) true)]
                             (recur (long end) (conj found {:text (subs s i end) :dynamic? true :nested [inner]}) depth documents))
        :else
        (if-let [redirect (at #"(?:\d+|\{\w+\})?(?:<<<|<<-?|<>|<&|>>|>\||>&|<|>)|&>>?" s i)]
          (let [after (+ i (count redirect))
                here (re-find #"(?<!<)<<-?$" redirect)
                gap (+ after (count (at #"[ \t]*" s after)))
                [target end] (word s gap word-ends)]
            (if (and (= end gap) (not (at #"[<>]\(" s gap)))
              (unclear!)
              (recur (long end) (cond-> (conj found {:redirect redirect}) (not= end gap) (conj target)) depth
                     (cond-> documents here (conj {:end (:text target) :tabs? (= "<<-" here) :literal? (boolean (re-find #"['\"\\]" (subs s gap end)))})))))
          (if-let [op (at #";;&|;;|;&|;|&&|&|\|\||\|&|\||\(|\)" s i)]
            (cond
              (and group? (= ")" op) (zero? depth)) [found (inc i)]
              :else (recur (+ i (count op)) (conj found {:op op})
                           (case op "(" (inc depth) ")" (max 0 (dec depth)) depth) documents))
            (let [[more end] (word s i word-ends)]
              (recur (long end) (conj found more) depth documents))))))))

;; From tokens to programs

(def ^:private wrappers
  "Programs that run the command in their arguments, with their options that take a
  value, and how many other arguments come before the command."
  {"sudo" [#{"-u" "-g" "-h" "-p" "-C" "-T" "-U" "-r" "-t" "-D" "-R" "--user" "--group"}] "doas" [#{"-u" "-C"}]
   "env" [#{"-u" "--unset" "-C" "--chdir" "-P"}] "command" [#{}] "builtin" [#{}] "exec" [#{"-a"}] "nohup" [#{}]
   "time" [#{"-f" "-o"}] "nice" [#{"-n"}] "timeout" [#{"-k" "-s" "--signal" "--kill-after"} 1] "gtimeout" [#{"-k" "-s"} 1]
   "xargs" [#{"-I" "-n" "-P" "-L" "-d" "-E" "-s" "-a" "-J" "-R" "-S"}] "stdbuf" [#{"-i" "-o" "-e"}]
   "caffeinate" [#{"-t" "-w"}] "setsid" [#{}] "ionice" [#{"-c" "-n"}] "watch" [#{"-n" "--interval"}]})

(def ^:private shells #{"sh" "bash" "zsh" "dash" "ksh" "fish"})

(def ^:private nesting-limit 20)

(declare programs-of)

(defn- text-programs [{:keys [text dynamic?]} depth]
  (if (or dynamic? (> depth nesting-limit))
    {:programs [] :unclear? true}
    (try (programs-of (first (tokens text 0 false)) (inc depth))
         (catch clojure.lang.ExceptionInfo e
           (if (::unclear (ex-data e)) {:programs [] :unclear? true} (throw e))))))

(defn- both [a b]
  (cond-> {:programs (into (:programs a) (:programs b))} (or (:unclear? a) (:unclear? b)) (assoc :unclear? true)))

(def ^:private none {:programs []})

(defn- after-options
  "The words from the first one that is neither an option nor the value of one."
  [valued words]
  (loop [[{:keys [text]} & more :as words] words]
    (cond (nil? text) nil
          (= "--" text) more
          (contains? valued text) (recur (rest more))
          (and (str/starts-with? text "-") (not= "-" text)) (recur more)
          :else words)))

(defn- shell-text
  "The word that holds the commands of sh -c."
  [words]
  (loop [[{:keys [text]} & more] words]
    (cond (or (nil? text) (not (re-find #"^[-+]" text))) nil
          (re-matches #"-[a-zA-Z]*c[a-zA-Z]*" text) (first (after-options #{} more))
          (#{"-o" "+o" "-O" "+O" "--rcfile" "--init-file"} text) (recur (rest more))
          :else (recur more))))

(defn- find-commands [words]
  (when-let [[_ & words] (seq (drop-while #(not (#{"-exec" "-execdir" "-ok" "-okdir"} (:text %))) words))]
    (let [[command more] (split-with #(not (#{";" "+"} (:text %))) words)]
      (cons command (find-commands more)))))

(defn- command
  "The programs that one simple command runs: its own, and those that it is asked to run."
  [words env depth]
  (let [[assigned [{:keys [text dynamic?] :as program} & args]] (split-with #(re-matches assignment (:text %)) words)
        env (into env (map #(let [[_ name value] (re-matches assignment (:text %))] [name value])) assigned)]
    (if-not program
      none
      (let [name (or (last (remove empty? (str/split text #"/"))) text)
            own {:programs [{:program name :args (mapv :text args) :env env}]
                 :unclear? (or dynamic? (boolean (re-find #"[*?]|\{.*,.*\}" text)))}
            [valued skipped] (wrappers name)
            inside (cond
                     (> depth nesting-limit) [{:programs [] :unclear? true}]
                     (and (= "command" name) (re-matches #"-[pvV]*[vV][pvV]*" (str (:text (first args))))) nil
                     (shells name) (when-let [text (shell-text args)] [(text-programs text depth)])
                     (= "eval" name) [(text-programs (reduce #(join-words (join-words %1 {:text " "}) %2) {:text "" :nested []} args) depth)]
                     (= "trap" name) (when (next args) [(text-programs (first (after-options #{} args)) depth)])
                     (= "find" name) (map #(command % env (inc depth)) (find-commands args))
                     (and (= "env" name) (#{"-S" "--split-string"} (:text (first args)))) [(text-programs (second args) depth)]
                     valued [(command (drop (or skipped 0) (after-options valued args)) env (inc depth))])]
        (reduce both own inside)))))

(defn- without-redirects [tokens]
  (loop [[{:keys [redirect] :as token} & more] tokens, found []]
    (cond (nil? token) found
          redirect (recur (rest more) found)
          :else (recur more (conj found token)))))

(defn- simple
  "The programs of the words between two operators."
  [words depth]
  (let [[{:keys [text]} & more :as words] (drop-while #(contains? keywords (:text %)) (without-redirects words))]
    (case text
      (nil "" "[[" "for" "select" "case" "fi" "done" "esac" "}" "in") none
      "function" (simple (rest more) depth)
      (command words {} depth))))

(defn- programs-of [tokens depth]
  (loop [[{:keys [op text] :as token} & more :as tokens] tokens, words [], patterns? false, result none]
    (let [finish #(both result (simple words depth))]
      (cond
        (empty? tokens) (reduce both (finish) nil)
        ;; What is inside a word runs, wherever the word is.
        (seq (:nested token)) (recur (cons (assoc token :nested nil) more) words patterns?
                                     (reduce #(both %1 (programs-of %2 (inc depth))) result (:nested token)))
        ;; The patterns of a case are data, up to their bracket.
        patterns? (recur more [] (not (or (= ")" op) (= "esac" text))) result)
        (and (= "(" op) (= ")" (:op (first more))) (= 1 (count words))) (recur (rest more) [] false result)
        (#{";;" ";&" ";;&"} op) (recur more [] true (finish))
        op (recur more [] false (finish))
        (and (= "in" text) (= "case" (:text (first (drop-while #(contains? keywords (:text %)) words)))))
        (recur more [] true result)
        :else (recur more (conj words token) false result)))))

(defn- described [{:keys [programs unclear?]}]
  (cond-> {:programs programs} unclear? (assoc :unclear? true)))

(defn of-line
  "The :programs that a shell line would run, each with its :program name without
  a directory, its :args and the variables that the line sets for it as :env. A
  part that only the shell can know, such as $NAME, stays as it is written.
  :unclear? is true if a program could be missing, because its name or its text
  is such a part or the line cannot be read."
  [line]
  (described (text-programs {:text line} 0)))

(defn of-argv
  "The same for a program and its exact arguments."
  [argv]
  (described (command (map (fn [text] {:text text}) argv) {} 0)))
