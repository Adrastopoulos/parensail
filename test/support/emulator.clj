(ns support.emulator
  "The core's terminal and the live interface together. Real key and mouse bytes
  go in, and a terminal emulator's cells and clipboard come out."
  (:require [clojure.string :as str]
            [parensail.ui.glass :as glass]
            [parensail.ui.screen :as screen]
            [parensail.ui.terminal :as terminal])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.util Base64]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]
           [org.jline.utils ScreenTerminal]))

(def ^:private info
  {:model "example-1" :dir "/work" :session "abcdef01" :mode :workspace})

(defn with-screen [{:keys [mouse? cols rows inline? on-attach suggest] :or {mouse? true cols 60 rows 16 suggest (constantly [])}} f]
  (let [output (ByteArrayOutputStream.)
        emulator (ScreenTerminal. cols rows)
        sent (StringBuilder.)
        unhandled (atom [])
        current (atom nil)
        ;; The console's order: an open panel, then the screen, then the session.
        shortcut! (fn [action]
                    (or (terminal/inspect! @current [{:code "(+ 1 2)" :result "3"}] action)
                        (screen/shortcut! @current action)
                        (do (swap! unhandled conj action) nil)))]
    (with-open [outer (LineDisciplineTerminal. "test" "xterm-256color" output StandardCharsets/UTF_8)
                inner (terminal/virtual cols rows)]
      (.setSize outer (Size. cols rows))
      (let [glass (glass/open outer {:mouse? mouse? :inline? inline?
                                     :on-input #(terminal/input! @current %)
                                     :on-attach on-attach
                                     :on-size (fn [{:keys [cols rows]}] (terminal/resize! @current cols rows))
                                     :on-pause #(terminal/pause! @current %)
                                     :on-reset #(swap! unhandled conj :reset)})
            ui (terminal/open inner suggest shortcut! (constantly info)
                              {:mouse? mouse? :paint! #(glass/frame! glass %) :copy! #(glass/copy! glass %)
                               :repaint! #(glass/repaint! glass)})
            sync! #(locking output
                     (let [text (.toString output StandardCharsets/UTF_8)]
                       (.reset output)
                       (.append sent text)
                       (.write emulator text)))
            send! (fn [& text] (glass/typed! glass (str/join text)))]
        (reset! current ui)
        (glass/enter! glass)
        (f {:ui ui :glass glass :term outer :unhandled unhandled :send! send!
            :sent #(do (sync!) (str sent))
            :cells #(let [cells (long-array (* cols rows))]
                      (sync!)
                      (.dump emulator cells nil)
                      (mapv vec (partition cols cells)))
            ;; Every key in one read is handled, and painted, before Enter returns.
            :read! (fn [& text]
                     (send! (str/join text) "\r")
                     (terminal/prompt! ui))})))))

(defn text-of [cells]
  ;; A wide character's second cell holds no character.
  (str/join (keep #(let [c (ScreenTerminal/cellCodePoint %)] (when (pos? c) (Character/toString c))) cells)))

(defn shown [{:keys [cells]}]
  (str/join "\n" (map (comp str/trimr text-of) (cells))))

(defn highlighted [{:keys [cells]}]
  (->> (cells) (map (fn [row] (text-of (filter #(ScreenTerminal/cellInverse %) row)))) (remove empty?) vec))

(defn at
  "The zero-based cell of the last occurrence of text on screen."
  [{:keys [cells] :as app} text]
  (or (last (keep-indexed (fn [y row]
                            (when-let [i (str/index-of (text-of row) text)]
                              [(nth (keep-indexed (fn [x c] (when (pos? (ScreenTerminal/cellCodePoint c)) x)) row) i) y]))
                          (cells)))
      (throw (ex-info (str "Not on screen: " text) {:screen (shown app)}))))

(defn sgr [button [x y] end]
  (str "\033[<" button ";" (inc x) ";" (inc y) end))

(defn drag [from to]
  (str (sgr 0 from "M") (sgr 32 to "M") (sgr 0 to "m")))

(defn right [[x y] n] [(+ x n) y])

(defn copied [{:keys [sent]}]
  (mapv #(String. (.decode (Base64/getDecoder) ^String (second %)) StandardCharsets/UTF_8)
        (re-seq #"\033\]52;c;([^\007]*)\007" (sent))))

(defn await! [ready?]
  (loop [n 300]
    (cond (ready?) true
          (zero? n) false
          :else (do (Thread/sleep 10) (recur (dec n))))))
