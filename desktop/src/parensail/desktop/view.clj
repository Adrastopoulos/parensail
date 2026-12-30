(ns parensail.desktop.view
  "The window of Parensail Desktop as a cljfx description of the application state.
  What only the window knows, such as an open sheet, the reading position and
  unfolded evidence, stays in its controls. All else goes through dispatch!."
  (:require [cljfx.api :as fx]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.util Locale]
           [javafx.application Platform]
           [javafx.beans.value ChangeListener]
           [javafx.event Event EventHandler]
           [javafx.scene Node Scene]
           [javafx.scene.control Button ScrollPane TextArea TextField TitledPane]
           [javafx.scene.input Clipboard ClipboardContent KeyCode KeyCodeCombination KeyCombination KeyCombination$Modifier KeyEvent MouseEvent]
           [javafx.scene.layout Region StackPane]
           [javafx.scene.text Font]
           [org.commonmark.ext.gfm.tables TableBlock TablesExtension]
           [org.commonmark.node BlockQuote Code Emphasis FencedCodeBlock HardLineBreak Heading HtmlBlock HtmlInline
            IndentedCodeBlock Link ListBlock OrderedList SoftLineBreak SourceSpan StrongEmphasis Text]
           [org.commonmark.parser IncludeSourceSpans Parser]))

;; Text

(defn- lines-of [text]
  (str/split (str text) #"\r?\n" -1))

(defn- clip [text limit]
  (if (< limit (count text)) (str (subs text 0 (dec limit)) "…") text))

(defn- row-count
  "Rows that the text needs at a width of columns, from low to high."
  [text columns low high]
  (->> (lines-of text)
       (map #(max 1 (long (Math/ceil (/ (count %) (double columns))))))
       (reductions +)
       (take-while #(< % high))
       (#(if (= (count %) (count (lines-of text))) (last %) high))
       (max low)))

(defn- amount [n]
  (let [n (double n)
        short-form #(String/format Locale/US "%.1f%s" (object-array [%1 %2]))]
    (cond
      (<= 999950 n) (short-form (/ n 1e6) "M")
      (<= 10000 n) (short-form (/ n 1e3) "k")
      :else (String/format Locale/US "%,d" (object-array [(long n)])))))

(defn- dollars [n]
  (String/format Locale/US (if (< 0 n 0.01) "$%.4f" "$%.2f") (object-array [(double n)])))

(defn- duration [seconds]
  (let [[n unit] (cond
                   (< seconds 60) [seconds "second"]
                   (< seconds 3600) [(quot seconds 60) "minute"]
                   (< seconds 86400) [(quot seconds 3600) "hour"]
                   :else [(quot seconds 86400) "day"])]
    (str n " " unit (when-not (= 1 n) "s"))))

(def ^:private ^Parser markdown
  (-> (Parser/builder)
      (.extensions [(TablesExtension/create)])
      (.includeSourceSpans IncludeSourceSpans/BLOCKS)
      (.maxOpenBlockParsers 32)
      (.maxInlineNesting 32)
      .build))

(defn- children [^org.commonmark.node.Node node]
  (take-while some? (iterate #(.getNext ^org.commonmark.node.Node %) (.getFirstChild node))))

(defn- spans [node style]
  (cond
    (instance? Text node) [[(.getLiteral ^Text node) style]]
    (instance? Code node) [[(.getLiteral ^Code node) "inline-code"]]
    (instance? HardLineBreak node) [["\n" style]]
    (instance? SoftLineBreak node) [[" " style]]
    (instance? HtmlInline node) [[(.getLiteral ^HtmlInline node) "inline-code"]]
    (instance? Link node) (let [url (.getDestination ^Link node)
                                label (mapcat #(spans % style) (children node))]
                            (cond-> (vec label)
                              (not= url (apply str (map first label))) (conj [(str " (" url ")") "inline-code"])))
    :else (let [kind (cond (instance? StrongEmphasis node) "strong" (instance? Emphasis node) "emphasis" :else style)]
            (mapcat #(spans % kind) (children node)))))

;; Chats

(def ^:private state-names
  {"idle" "Ready" "works" "Working" "asks" "Needs your answer"
   "saved" "Saved" "silent" "Does not respond"})

(defn- state-name [state]
  (get state-names state "State unknown"))

(defn- title-of [{:keys [title]}]
  (if (str/blank? title) "Untitled chat" title))

(defn- active? [{:keys [state running]}]
  (boolean (or running (#{"works" "asks"} state))))

(defn- path-tail [path parts]
  (let [names (remove str/blank? (str/split (str path) #"[/\\]"))]
    (if (seq names) (str/join "/" (take-last parts names)) (str path))))

(defn- projects
  "Chats by folder, in the order in which the host lists them. Folders with the
  same name also show their parent."
  [chats]
  (let [by-folder (group-by :workspace chats)
        folders (distinct (map :workspace chats))
        uses (frequencies (map #(path-tail % 1) folders))]
    (for [folder folders
          :let [short-name (path-tail folder 1)]]
      {:workspace folder
       :name (if (< 1 (uses short-name)) (path-tail folder 2) short-name)
       :chats (by-folder folder)})))

(defn- shown-projects [{:keys [chats filter]}]
  (let [needle (str/lower-case (str/trim (or filter "")))]
    (projects (clojure.core/filter
               #(str/includes? (str/lower-case (str (title-of %) "\n" (:workspace %))) needle)
               chats))))

(defn- current-view
  "The view, unless it belongs to a chat that is no longer selected."
  [{:keys [selected view]}]
  (when (and selected (= selected (:id view))) view))

(defn- current-chat [{:keys [chats selected] :as state}]
  (when selected
    (or (current-view state)
        (first (clojure.core/filter #(= selected (:id %)) chats)))))

(defn- host-name [{:keys [host]}]
  (if (str/blank? host) "the host" host))

;; Effects on controls

(defn- scene-of ^Scene [^Event event]
  (let [source (.getSource event)]
    (if (instance? Scene source) source (.getScene ^Node source))))

(defn- focus! [^Scene scene selector]
  (when-let [^Node node (some-> scene (.lookup selector))]
    (.requestFocus node)))

(defn- sheet-open? [^Scene scene]
  (boolean (some-> ^Node (.lookup scene "#sheet") .isVisible)))

(defn- show-sheet! [^Scene scene]
  (.setVisible (.lookup scene "#sheet") true)
  ;; Keeps the tab key and the pointer in the sheet.
  (.setDisable (.lookup scene "#workspace") true)
  (.setVisible (.lookup scene "#path-problem") false)
  (let [^TextField field (.lookup scene "#path")]
    (.requestFocus field)
    (.selectAll field)))

(defn- hide-sheet! [^Scene scene]
  (.setVisible (.lookup scene "#sheet") false)
  (.setDisable (.lookup scene "#workspace") false)
  (focus! scene (if (.lookup scene "#composer") "#composer" "#new-chat")))

(defn- open-folder! [dispatch! ^Scene scene]
  (let [^TextField field (.lookup scene "#path")
        path (str/trim (or (.getText field) ""))]
    (if (re-find #"^(/|[A-Za-z]:[\\/])" path)
      (do (hide-sheet! scene)
          (dispatch! {:type :open :workspace path}))
      (do (.setVisible (.lookup scene "#path-problem") true)
          (.requestFocus field)))))

(defn- press!
  "Presses a button by its id. A disabled button does nothing."
  [^Scene scene selector]
  (when-let [^Button button (some-> scene (.lookup selector))]
    (.fire button)))

(defn- copy! [text]
  (.setContent (Clipboard/getSystemClipboard)
               (doto (ClipboardContent.) (.putString text))))

(defn- on-change! [property f]
  (.addListener ^javafx.beans.value.ObservableValue property
                ^ChangeListener (reify ChangeListener (changed [_ _ _ _] (f)))))

(defn- before! [^Node node event-type f]
  (.addEventFilter node event-type (reify EventHandler (handle [_ event] (f event)))))

(defn- in-evidence? [target]
  (loop [node target]
    (cond
      (instance? TitledPane node) true
      (instance? Node node) (recur (.getParent ^Node node))
      :else false)))

(defn- follow-latest!
  "Keeps the end of the transcript in sight until the person scrolls away or opens
  evidence. The button, or a scroll to the end, follows again."
  [^StackPane pane]
  (let [^ScrollPane scroll (.get (.getChildren pane) 0)
        ^Button latest (.get (.getChildren pane) 1)
        ^Region content (.getContent scroll)
        heights #(vector (.getHeight content) (.getHeight (.getViewportBounds scroll)))
        settled (volatile! nil)
        following? (volatile! true)
        follow! (fn [on?]
                  (vreset! following? on?)
                  (.setVisible latest (not on?)))
        at-end? #(let [[whole part] (heights)]
                   (<= (* (- (.getVmax scroll) (.getVvalue scroll)) (- whole part)) 24.0))
        settle! (fn []
                  (vreset! settled (heights))
                  (when @following? (.setVvalue scroll (.getVmax scroll))))
        read! (fn [^Event event]
                (when (in-evidence? (.getTarget event)) (follow! false)))]
    (doseq [size [(.heightProperty content) (.viewportBoundsProperty scroll)]]
      (on-change! size #(Platform/runLater settle!)))
    ;; The scroll pane also moves its value when the content grows. Only a move at
    ;; an unchanged size comes from the person.
    (on-change! (.vvalueProperty scroll) #(when (= @settled (heights)) (follow! (at-end?))))
    (before! content MouseEvent/MOUSE_PRESSED read!)
    (before! content KeyEvent/KEY_PRESSED read!)
    (.setOnAction latest (reify EventHandler
                           (handle [_ event]
                             (follow! true)
                             (settle!)
                             (focus! (scene-of event) "#composer"))))))

(defn- composer-key! [^KeyEvent event]
  (let [^TextArea area (.getSource event)
        code (.getCode event)
        plain? (not (or (.isControlDown event) (.isAltDown event) (.isMetaDown event)))]
    (cond
      (and plain? (= code KeyCode/ENTER))
      (do (.consume event)
          (if (.isShiftDown event)
            (.replaceSelection area "\n")
            (press! (.getScene area) "#send")))

      ;; A text area inserts a tab, and leaves with Control and Tab.
      (and plain? (= code KeyCode/TAB))
      (do (.consume event)
          (.fireEvent area (KeyEvent. area area KeyEvent/KEY_PRESSED "" "" KeyCode/TAB
                                      (.isShiftDown event) true false false))))))

(defn- prepare-composer! [^TextArea area]
  (before! area KeyEvent/KEY_PRESSED composer-key!)
  (Platform/runLater
   (fn []
     (when-let [scene (.getScene area)]
       ;; Somebody who types in the search field keeps the focus.
       (when-not (or (sheet-open? scene) (instance? TextField (.getFocusOwner scene)))
         (.requestFocus area)
         (.positionCaret area (.getLength area)))))))

;; Parts

(def ^:private code-font
  (delay (str "-fx-font-family: \""
              (or (some (set (Font/getFamilies)) ["SF Mono" "Menlo" "Cascadia Mono" "JetBrains Mono" "DejaVu Sans Mono"])
                  "Monospaced")
              "\";")))

(defn- shortcut [^KeyCode code]
  (.getDisplayText (KeyCodeCombination. code (into-array KeyCombination$Modifier [KeyCombination/SHORTCUT_DOWN]))))

(defn- label [style text]
  {:fx/type :label :style-class ["label" style] :text (str text)})

(defn- wrapped [style text]
  (assoc (label style text) :wrap-text true :min-height :use-pref-size))

(defn- button
  "A button with the same hint for the tooltip and assistive technology."
  [{:keys [style hint] :as props}]
  (cond-> (merge {:fx/type :button :mnemonic-parsing false}
                 (dissoc props :style :hint)
                 {:style-class ["button" style]})
    hint (assoc :tooltip {:fx/type :tooltip :text hint} :accessible-help hint)))

(defn- spacer []
  {:fx/type :region :h-box/hgrow :always})

(defn- verbatim
  "Text exactly as it came, which can be selected but not changed."
  [{:keys [text rows name]}]
  {:fx/type :text-area
   :style-class ["text-input" "text-area" "verbatim"]
   :style @code-font
   :accessible-help name
   :editable false
   :wrap-text true
   :pref-row-count (row-count text 80 1 rows)
   :text (str text)})

(defn- sail-mark []
  {:fx/type :group
   :children [{:fx/type :svg-path :style-class "sail-fore" :content "M10 5 Q0 15 9 25 L10 25 Z"}
              {:fx/type :svg-path :style-class "sail-main" :content "M12.5 1 Q28 13 13.5 25 L12.5 25 Z"}
              {:fx/type :svg-path :style-class "sail-hull" :content "M3 27.5 L23 27.5 Q20 31.5 13 31.5 Q6 31.5 3 27.5 Z"}]})

(defn- banner [{:keys [style text action]}]
  {:fx/type :h-box
   :style-class ["banner" style]
   :children (cond-> [(assoc (wrapped "banner-text" text) :h-box/hgrow :always :max-width Double/MAX_VALUE)]
               action (conj action))})

(defn- empty-state [{:keys [title text actions]}]
  {:fx/type :v-box
   :style-class "empty-state"
   :v-box/vgrow :always
   :children (cond-> [(wrapped "empty-title" title) (wrapped "empty-text" text)]
               (seq actions) (conj {:fx/type :h-box :style-class "empty-actions" :children (vec actions)}))})

;; Sidebar

(defn- chat-row [{:keys [chat selected? dispatch!]}]
  (let [{:keys [id state workspace]} chat
        title (title-of chat)
        note ({"works" "Working" "asks" "Needs you" "silent" "Silent"} state)]
    {:fx/type :button
     :style-class (cond-> ["button" "chat-row"] selected? (conj "selected"))
     :mnemonic-parsing false
     :min-width 0 :max-width Double/MAX_VALUE
     :alignment :center-left :content-display :graphic-only
     :text title
     :tooltip {:fx/type :tooltip :text (str title "\n" workspace "\n" (state-name state))}
     :accessible-help (str (state-name state) (when selected? ", selected"))
     :graphic {:fx/type :h-box :style-class "chat-summary" :mouse-transparent true
               :children [{:fx/type :circle :radius 3.5 :style-class ["dot" (str "dot-" (or state "unknown"))]}
                          {:fx/type :v-box :min-width 0 :h-box/hgrow :always :spacing 3
                           :children (cond-> [(assoc (label "chat-name" title) :min-width 0 :wrap-text true :pref-height 36)]
                                       note (conj (label "row-note" note)))}]}
     :on-action (fn [event]
                  (dispatch! {:type :select :chat id})
                  (focus! (scene-of event) "#composer"))}))

(defn- project-view [{:keys [project selected connected dispatch!]}]
  (let [{:keys [workspace name chats]} project]
    {:fx/type :v-box
     :style-class "project"
     :children
     (into [{:fx/type :h-box
             :fx/key ::heading
             :style-class "project-heading"
             :children [(assoc (label "project-name" name)
                               :tooltip {:fx/type :tooltip :text (str workspace)})
                        (spacer)
                        (button {:style "project-add" :text "+" :min-width :use-pref-size :hint (str "New chat in " workspace)
                                 :disable (not connected)
                                 :on-action (fn [_] (dispatch! {:type :open :workspace workspace}))})]}]
           (for [chat chats]
             {:fx/type chat-row :fx/key (:id chat) :chat chat
              :selected? (= selected (:id chat)) :dispatch! dispatch!}))}))

(defn- connection-view [{:keys [connected pending host dispatch!]}]
  {:fx/type :h-box
   :style-class "connection"
   :children
   (cond-> [{:fx/type :circle :radius 4 :style-class ["dot" (if connected "dot-connected" "dot-disconnected")]}
            {:fx/type :v-box
             :h-box/hgrow :always
             :min-width 0
             :children [(label "connection-host" (if (str/blank? host) "No host" host))
                        (label "connection-state" (cond connected "Connected" pending "Connecting…" :else "Not connected"))]}]
     (not connected) (conj (button {:style "side-button" :text "Reconnect" :disable (boolean pending)
                                    :min-width :use-pref-size
                                    :on-action (fn [_] (dispatch! {:type :reconnect}))})))})

(defn- sidebar [{:keys [connected chats selected filter] :as state} dispatch!]
  (let [found (shown-projects state)]
    {:fx/type :v-box
     :style-class "sidebar"
     :min-width 248 :pref-width 264 :max-width 264
     :children
     [{:fx/type :h-box
       :style-class "brand"
       :children [(sail-mark) (label "wordmark" "Parensail") (spacer)
                  (button {:style "side-button" :text "Refresh" :disable (not connected)
                           :hint (str "Read the list of chats again (" (shortcut KeyCode/R) ")")
                           :on-action (fn [_] (dispatch! {:type :refresh}))})]}
      {:fx/type :v-box
       :style-class "side-tools"
       :children [(button {:style "new-chat" :id "new-chat" :text "New chat" :max-width Double/MAX_VALUE
                           :disable (not connected)
                           :hint (str "Open a project folder (" (shortcut KeyCode/N) ")")
                           :on-action (fn [event] (show-sheet! (scene-of event)))})
                  {:fx/type :text-field
                   :id "filter"
                   :style-class ["text-input" "text-field" "search"]
                   :prompt-text (str "Search chats (" (shortcut KeyCode/F) ")")
                   :accessible-help "Search chats by title or folder"
                   :text (or filter "")
                   :on-text-changed (fn [text] (dispatch! {:type :filter :text (or text "")}))}]}
      {:fx/type :scroll-pane
       :style-class ["scroll-pane" "side-scroll"]
       :v-box/vgrow :always
       :fit-to-width true
       :hbar-policy :never
       :content
       {:fx/type :v-box
        :style-class "projects"
        :children
        (if (seq found)
          (vec (for [project found]
                 {:fx/type project-view :fx/key (or (:workspace project) "") :project project
                  :selected (when (some #(= selected (:id %)) (:chats project)) selected)
                  :connected (boolean connected) :dispatch! dispatch!}))
          [(assoc (wrapped "side-empty" (cond
                                          (seq chats) (str "No chat matches “" (str/trim filter) "”.")
                                          connected "No chats yet."
                                          :else "Chats appear here after you connect."))
                  :fx/key ::empty)])}}
      (assoc (select-keys state [:connected :pending :host])
             :fx/type connection-view :dispatch! dispatch!)]}))

;; Conversation

(defn- block-view [^String source node]
  (let [render #(block-view source %)
        code #(assoc (wrapped "code-block" %) :style @code-font :max-width Double/MAX_VALUE)]
    (cond
      (instance? FencedCodeBlock node) (code (str/trim-newline (.getLiteral ^FencedCodeBlock node)))
      (instance? IndentedCodeBlock node) (code (str/trim-newline (.getLiteral ^IndentedCodeBlock node)))
      (instance? HtmlBlock node) (code (.getLiteral ^HtmlBlock node))
      (instance? TableBlock node) (code (str/join "\n" (for [^SourceSpan span (.getSourceSpans ^TableBlock node)
                                                             :let [start (.getInputIndex span)]]
                                                         (subs source start (+ start (.getLength span))))))
      (instance? BlockQuote node) {:fx/type :v-box :style-class "quotation" :children (mapv render (children node))}
      (instance? ListBlock node)
      (let [start (when (instance? OrderedList node) (.getMarkerStartNumber ^OrderedList node))]
        {:fx/type :v-box :style-class "list"
         :children (mapv (fn [i item]
                           {:fx/type :h-box :style-class "list-item"
                            :children [(assoc (label "list-marker" (if start (str (+ start i) ".") "•")) :min-width :use-pref-size)
                                       {:fx/type :v-box :style-class "list" :h-box/hgrow :always :min-width 0
                                        :children (mapv render (children item))}]})
                         (range) (children node))})
      :else
      {:fx/type :text-flow :style-class (if (instance? Heading node) "heading" "paragraph")
       :children (mapv (fn [[text style]]
                         (cond-> {:fx/type :text :style-class ["text" style] :text text}
                           (= style "inline-code") (assoc :style @code-font)))
                       (spans node "prose"))})))

(defn- speech [{:keys [role text failed]} headed?]
  (let [human? (= role "user")]
    {:fx/type :h-box
     :style-class ["message" (if human? "message-human" "message-assistant")]
     :children
     [{:fx/type :v-box
       :style-class "message-body"
       :h-box/hgrow :always
       :min-width 0
       :children
       (-> []
           (cond-> headed? (conj (label "speaker" (if human? "You" "Parensail"))))
           (into (if human?
                   [{:fx/type :text-flow :style-class "paragraph"
                     :children [{:fx/type :text :style-class ["text" "prose"] :text (str text)}]}]
                   (map #(block-view text %) (children (.parse markdown ^String text)))))
           (cond-> failed (conj (label "failure" "Failed"))))}
      (button {:style "copy" :text "Copy" :hint "Copy this message" :min-width :use-pref-size
               :on-action (fn [_] (copy! (str text)))})]}))

(defn- evidence [{:keys [text failed]}]
  (let [summary (or (first (remove str/blank? (lines-of text))) "No output")]
    ;; The person folds and unfolds it. The description only sets the start.
    {:fx/type :titled-pane
     :style-class (cond-> ["titled-pane" "evidence"] failed (conj "evidence-failed"))
     :mnemonic-parsing false
     :animated false
     :expanded false
     :text (str (when failed "Failed: ") (clip (str/trim summary) 110))
     :content {:fx/type verbatim :text text :rows 16 :name "Output of the tool"}}))

(defn- message-view [{:keys [message headed?]}]
  (case (:role message)
    ("user" "assistant") (speech message headed?)
    "tool" (evidence message)
    (wrapped (if (:failed message) "notice-failed" "notice") (:text message))))

(def ^:private message-limit
  "More messages than this make each key press slow, because all are compared."
  400)

(defn- message-views
  "The latest messages. A speaker is named where the speaker changes."
  [messages]
  (let [spoken? (comp #{"user" "assistant"} :role)
        before (reductions (fn [speaker message] (if (spoken? message) (:role message) speaker)) nil messages)
        views (mapv (fn [message speaker]
                      {:fx/type message-view :fx/key (:id message) :message message
                       :headed? (and (some? (spoken? message)) (not= speaker (:role message)))})
                    messages before)
        hidden (- (count views) message-limit)]
    (if (pos? hidden)
      (into [(assoc (wrapped "notice" (str "The latest " message-limit " of " (count views) " messages."))
                    :fx/key ::hidden)]
            (subvec views hidden))
      views)))

(defn- transcript [{:keys [messages loaded? running]}]
  {:fx/type fx/ext-on-instance-lifecycle
   :on-created follow-latest!
   :desc
   {:fx/type :stack-pane
    :children
    [{:fx/type :scroll-pane
      :style-class ["scroll-pane" "transcript"]
      :fit-to-width true
      :hbar-policy :never
      :content
      {:fx/type :v-box
       :style-class "transcript-page"
       :children
       [{:fx/type :v-box
         :style-class "transcript-column"
         :max-width 740
         :children
         (cond
           (not loaded?) [(assoc (wrapped "notice" "Reading the conversation…") :fx/key ::loading)]
           (empty? messages) [(assoc (wrapped "notice" "No messages yet. Write the first one below.") :fx/key ::none)]
           :else (cond-> (message-views messages)
                   running (conj (assoc (wrapped "running" (clip running 300)) :fx/key ::running))))}]}}
     {:fx/type :button
      :style-class ["button" "latest"]
      :stack-pane/alignment :bottom-center
      :stack-pane/margin {:bottom 14}
      :id "latest"
      :visible false
      :text "Go to latest"}]}})

(defn- question-view [{:keys [question chat workspace enabled? dispatch!]}]
  (let [{:keys [id text folder]} question
        answer (fn [allow]
                 (fn [event]
                   (dispatch! {:type :answer :chat chat :question id :allow allow})
                   (focus! (scene-of event) "#composer")))]
    {:fx/type :v-box
     :style-class "question"
     :max-width 740
     :children [(label "question-title" "Parensail asks for your permission")
                {:fx/type verbatim :text text :rows 9 :name "What it wants to do"}
                (let [shown? (and (seq folder) (= folder workspace))]
                  (assoc (wrapped "question-folder" (if (str/blank? folder) "The folder is not known." (str "In " folder)))
                         :visible (not shown?) :managed (not shown?)))
                {:fx/type :h-box
                 :style-class "question-actions"
                 :children [(wrapped "question-note" "Your answer applies once.")
                            (spacer)
                            (button {:style "plain" :text "Do not allow" :disable (not enabled?)
                                     :min-width :use-pref-size :on-action (answer false)})
                            (button {:style "primary" :text "Allow once" :disable (not enabled?)
                                     :min-width :use-pref-size :on-action (answer true)})]}]}))

(defn- composer [{:keys [draft sendable? active? stoppable? hint dispatch!]}]
  {:fx/type :v-box
   :style-class "composer"
   :max-width 740
   :children
   [{:fx/type fx/ext-on-instance-lifecycle
     :on-created prepare-composer!
     :desc {:fx/type :text-area
            :id "composer"
            :style-class ["text-input" "text-area" "composer-input"]
            :accessible-help "Message to Parensail"
            :prompt-text "Write a message"
            :wrap-text true
            :pref-row-count (row-count draft 78 2 9)
            :text draft
            :on-text-changed (fn [text] (dispatch! {:type :draft :text (or text "")}))}}
    {:fx/type :h-box
     :style-class "composer-actions"
     :children
     (cond-> [(assoc (label "composer-hint" hint) :min-width 0) (spacer)]
       active? (conj (button {:style "stop" :text "Stop" :disable (not stoppable?)
                              :min-width :use-pref-size
                              :hint (str "Stop the current work (" (shortcut KeyCode/PERIOD) ")")
                              :on-action (fn [event]
                                           (dispatch! {:type :stop})
                                           (focus! (scene-of event) "#composer"))}))
       true (conj (button {:style "primary" :id "send" :text "Send" :disable (not sendable?)
                           :min-width :use-pref-size
                           :on-action (fn [event]
                                        (dispatch! {:type :send})
                                        (press! (scene-of event) "#latest")
                                        (focus! (scene-of event) "#composer"))})))}]})

(defn- chat-heading [chat watching? pending? details? dispatch!]
  {:fx/type :h-box
   :style-class "chat-heading"
   :children
   (cond-> [{:fx/type :v-box
             :h-box/hgrow :always
             :min-width 0
             :children [(assoc (label "chat-title" (title-of chat)) :tooltip {:fx/type :tooltip :text (title-of chat)})
                        {:fx/type :h-box :style-class "chat-meta"
                         :children [(assoc (label "chat-status" (if watching? (state-name (:state chat)) "Not connected"))
                                           :min-width :use-pref-size)
                                    (assoc (label "chat-folder" (:workspace chat)) :text-overrun :leading-ellipsis
                                           :tooltip {:fx/type :tooltip :text (str (:workspace chat))})]}]}
            (button {:style "plain" :id "details" :text (if details? "Hide details" "Details") :min-width :use-pref-size
                     :hint "Show or hide activity, model and usage"
                     :on-action (fn [_] (dispatch! {:type :toggle-details}))})]
     (and watching? (:closable chat))
     (conj (button {:style "plain" :id "close-chat" :text "Close chat" :min-width :use-pref-size
                    :disable (boolean (or pending? (active? chat) (pos? (or (:jobs chat) 0))))
                    :hint "End this idle chat. Its saved messages stay on the host."
                    :on-action (fn [_] (dispatch! {:type :close}))}))
     watching? (conj (button {:style "plain" :text "Detach" :min-width :use-pref-size
                              :hint "Stop watching. The chat goes on."
                              :on-action (fn [_] (dispatch! {:type :detach}))})))})

(defn- conversation [{:keys [connected pending draft] :as state} dispatch!]
  (let [chat (current-chat state)
        view (current-view state)
        id (:id chat)
        ready? (boolean (and connected view (not (:stale view))))
        question (:question view)]
    {:fx/type :v-box
     :style-class "conversation"
     :v-box/vgrow :always
     :children
     (cond-> [(assoc (chat-heading chat ready? pending (:details? state) dispatch!) :fx/key ::heading)
              {:fx/type transcript :fx/key [::transcript id] :v-box/vgrow :always
               :messages (:messages view) :loaded? (some? view) :running (when-not question (:running view))}]
       question (conj {:fx/type question-view :fx/key [::question id (:id question)]
                       :question question :chat id :workspace (:workspace chat)
                       :enabled? (and ready? (not pending)) :dispatch! dispatch!})
       true (conj {:fx/type composer :fx/key [::composer id]
                   :draft (or draft "")
                   :sendable? (and ready? (not pending) (not (str/blank? draft)))
                   :active? (active? chat)
                   :stoppable? ready?
                   :hint (cond
                           (not connected) "Not connected. Your draft stays here."
                           (nil? view) "You can send when the conversation is here."
                           (:stale view) "Refresh before you send. Your draft stays here."
                           pending "Waiting for the host…"
                           :else "Return sends. Shift+Return starts a new line.")
                   :dispatch! dispatch!}))}))

(defn- new-chat-action [connected]
  (button {:style "primary" :text "New chat" :disable (not connected)
           :on-action (fn [event] (show-sheet! (scene-of event)))}))

(defn- without-conversation
  "What the main pane shows while there is no conversation to show."
  [{:keys [connected pending chats selected] :as state} dispatch!]
  (let [chat (current-chat state)
        refresh (button {:style "plain" :text "Check again" :disable (not connected)
                         :on-action (fn [_] (dispatch! {:type :refresh}))})]
    (empty-state
     (cond
       (not connected)
       {:title (if pending (str "Connecting to " (host-name state)) (str "Not connected to " (host-name state)))
        :text "Chats on the host go on without this window. Nothing is sent again when you reconnect."
        :actions [(button {:style "primary" :text "Reconnect" :disable (boolean pending)
                           :on-action (fn [_] (dispatch! {:type :reconnect}))})]}

       (and selected (nil? chat))
       {:title "This chat is not in the list"
        :text "The host no longer reports it. Choose another chat or read the list again."
        :actions [refresh]}

       (= "saved" (:state chat))
       {:title (title-of chat)
        :text (str "This chat is saved in " (:workspace chat) ". Open it to read it and to go on.")
        :actions [(button {:style "primary" :text "Open chat" :disable (boolean pending)
                           :on-action (fn [_] (dispatch! {:type :open :workspace (:workspace chat) :chat (:id chat)}))})]}

       chat
       {:title (title-of chat)
        :text (if (= "silent" (:state chat))
                "Its process does not respond. It can still be at work."
                "The chat is open, but its process does not let this window watch it.")
        :actions [refresh]}

       (seq chats)
       {:title "Choose a chat"
        :text (str "Select one on the left, or start one with " (shortcut KeyCode/N) ". "
                   (shortcut KeyCode/OPEN_BRACKET) " and " (shortcut KeyCode/CLOSE_BRACKET) " move between chats.")
        :actions [(new-chat-action connected)]}

       :else
       {:title "Start with a project"
        :text "Choose the folder Parensail should work in. Your chat stays open when you close this window."
        :actions [(new-chat-action connected)]}))))

(defn- conversation? [{:keys [connected] :as state}]
  (let [chat (current-chat state)]
    (boolean (or (current-view state)
                 (and connected chat (:attachable chat) (not= "saved" (:state chat)))))))

(defn- main-pane [{:keys [connected pending error] :as state} dispatch!]
  (let [conversation? (conversation? state)]
    {:fx/type :v-box
     :style-class "main-pane"
     :min-width 0
     :children
     (cond-> []
       (not (str/blank? error))
       (conj (assoc (banner {:style "banner-error" :text error}) :fx/key ::error))

       (and conversation? (not connected))
       (conj (assoc (banner {:style "banner-offline"
                             :text "Not connected. This conversation can be out of date."
                             :action (button {:style "plain" :text "Reconnect" :disable (boolean pending)
                                              :min-width :use-pref-size
                                              :on-action (fn [_] (dispatch! {:type :reconnect}))})})
                    :fx/key ::offline))

       true
       (conj (if conversation?
               (assoc (conversation state dispatch!) :fx/key ::conversation)
               (assoc (without-conversation state dispatch!) :fx/key ::empty))))}))

;; Inspector

(defn- fact [title & parts]
  (when-let [parts (seq (remove nil? parts))]
    {:fx/type :v-box :fx/key title :style-class "fact"
     :children (into [(label "fact-title" title)] parts)}))

(defn- measure [title value]
  (when value
    {:fx/type :h-box
     :children [(label "measure-title" title) (spacer) (label "measure-value" value)]}))

(defn- activity-row [{:keys [id label state]}]
  {:fx/type :v-box
   :fx/key id
   :style-class "activity"
   :children (cond-> [(wrapped "activity-label" label)]
               (not (str/blank? state)) (conj (wrapped "activity-state" state)))})

(defn- inspector [{:keys [chat]}]
  (let [{:keys [state model jobs quietSeconds activity meter]} chat
        {:keys [input output cache-read cache-write context limit]} meter
        cost (:dollars meter)
        known-limit (when (and limit (pos? limit)) limit)]
    {:fx/type :scroll-pane
     :style-class ["scroll-pane" "inspector"]
     :min-width 216 :pref-width 236 :max-width 236
     :fit-to-width true
     :hbar-policy :never
     :content
     {:fx/type :v-box
      :style-class "inspector-page"
      :children
      (into []
            (remove nil?)
            [(when (and quietSeconds (pos? quietSeconds) (= "idle" state))
               (fact "Idle for" (wrapped "fact-value" (duration quietSeconds))))
             (when (seq activity)
               (fact "Activity" {:fx/type :v-box :style-class "activities" :children (mapv activity-row activity)}))
             (when jobs
               (fact "Background jobs" (wrapped "fact-value" (if (zero? jobs) "None" (str jobs)))))
             (when-not (str/blank? model)
               (fact "Model" (wrapped "fact-value" model)))
             (when context
               (fact "Context"
                     (wrapped "fact-value" (if known-limit
                                             (str (amount context) " of " (amount known-limit))
                                             (str (amount context) " tokens")))
                     (when known-limit
                       {:fx/type :progress-bar
                        :style-class ["progress-bar" "context-bar"]
                        :max-width Double/MAX_VALUE
                        :accessible-help "Part of the context in use"
                        :progress (min 1.0 (double (/ context known-limit)))})))
             (fact "Tokens"
                   (measure "Input" (some-> input amount))
                   (measure "Output" (some-> output amount))
                   (measure "Read from cache" (some-> cache-read amount))
                   (measure "Written to cache" (some-> cache-write amount)))
             (when cost
               (fact "Estimated cost" (wrapped "fact-value" (dollars cost))))])}}))

;; Window

(defn- new-chat-sheet [{:keys [connected] :as state} dispatch!]
  ;; Its controls hold whether it is open and what the person typed.
  {:fx/type :v-box
   :id "sheet"
   :style-class "scrim"
   :visible false
   :children
   [{:fx/type :v-box
     :style-class "sheet"
     :max-width 480
     :children
     [(label "sheet-title" "New chat")
      (wrapped "sheet-text" (str "Which folder on " (host-name state) " should Parensail work in?"))
      {:fx/type :text-field
       :id "path"
       :style-class ["text-input" "text-field" "path"]
       :accessible-help "Absolute path of the project folder"
       :prompt-text "/absolute/path/to/project"
       :on-action (fn [event] (press! (scene-of event) "#open-folder"))}
      (assoc (wrapped "sheet-problem" "Enter the full path to a folder on this host.")
             :id "path-problem" :visible false)
      {:fx/type :h-box
       :style-class "sheet-actions"
       :children [(spacer)
                  (button {:style "plain" :text "Cancel"
                           :on-action (fn [event] (hide-sheet! (scene-of event)))})
                  (button {:style "primary" :id "open-folder" :text "Open chat" :disable (not connected)
                           :on-action (fn [event] (open-folder! dispatch! (scene-of event)))})]}]}]})

(defn- neighbor
  "The id of the chat that is step rows away from the selected one in the sidebar."
  [{:keys [selected] :as state} step]
  (let [ids (mapv :id (mapcat :chats (shown-projects state)))
        at (.indexOf ^java.util.List ids selected)]
    (cond
      (empty? ids) nil
      (neg? at) (if (pos? step) (first ids) (peek ids))
      :else (get ids (+ at step)))))

(defn- handle-key! [{:keys [connected] :as state} dispatch! ^KeyEvent event]
  (let [scene (scene-of event)
        select! #(when-let [id (neighbor state %)] (dispatch! {:type :select :chat id}))
        action (if (sheet-open? scene)
                 (when (= KeyCode/ESCAPE (.getCode event)) #(hide-sheet! scene))
                 (when (.isShortcutDown event)
                   (condp = (.getCode event)
                     KeyCode/N #(when connected (show-sheet! scene))
                     KeyCode/F #(focus! scene "#filter")
                     KeyCode/L #(focus! scene "#composer")
                     KeyCode/R #(when connected (dispatch! {:type :refresh}))
                     KeyCode/PERIOD #(when (and connected (active? (current-view state))) (dispatch! {:type :stop}))
                     KeyCode/OPEN_BRACKET #(select! -1)
                     KeyCode/CLOSE_BRACKET #(select! 1)
                     KeyCode/Q #(dispatch! {:type :quit})
                     nil)))]
    (when action
      (.consume event)
      (action))))

(defn stage
  "Describes the window for the state of the application.

  dispatch! takes one map with :type, on the JavaFX thread. It must be the same
  function for each call, so that unchanged messages are not described again. It
  must put the text of :draft and :filter into the state before it returns,
  because the fields show the state. A close request does not close the window.
  It dispatches :quit."
  [state dispatch!]
  (let [chat (current-chat state)]
    {:fx/type :stage
     :showing true
     :title (if chat (str (title-of chat) " - Parensail") "Parensail")
     :width 1320 :height 850
     :min-width 980 :min-height 650
     :on-close-request (fn [^Event event]
                         (.consume event)
                         (dispatch! {:type :quit}))
     :scene
     {:fx/type :scene
      :stylesheets [(str (io/resource "parensail/desktop.css"))]
      :on-key-pressed (fn [event] (handle-key! state dispatch! event))
      :root
      {:fx/type :stack-pane
       :style-class ["root" "window"]
       :children
       [(cond-> {:fx/type :border-pane
                 :id "workspace"
                 :left (sidebar state dispatch!)
                 :center (main-pane state dispatch!)}
          (and (:details? state) (conversation? state)) (assoc :right {:fx/type inspector :chat (dissoc chat :messages :question)}))
        (new-chat-sheet state dispatch!)]}}}))
