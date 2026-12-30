(ns parensail.script
  "One answer, one form or a plain REPL, without the chat on the screen. Scripts use it, and
  a person who gives a prompt on the command line."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.image :as image]
            [parensail.repl.host :as repl]
            [parensail.session.core :as session]
            [parensail.session.media :as media]
            [parensail.ui.terminal :as term]
            [parensail.workspace.directory :as workspace]))

(defn- approve-once [tty? action]
  (when tty?
    (binding [*out* *err*]
      (println (term/display (pr-str action)))
      (print "Allow once? [y/N] ") (flush))
    (= "y" (read-line))))

(defn- read-cell []
  (when-let [line (read-line)]
    (when-not (= "(exit)" (second (commands/parse line)))
      (loop [code line]
        (if-let [more (when (commands/unfinished? code) (read-line))]
          (recur (str code "\n" more))
          code)))))

(defn run!
  "Answers :prompt, or evaluates :eval or each cell of the input. render! shows the answer
  while it arrives, and is nil where only the last text counts."
  [{:keys [eval prompt budget verbose tty? image-files] :as settings} render!]
  (let [images (mapv #(media/read-file (workspace/resolve-path (System/getProperty "parensail.workspace" ".") %)) image-files)
        events (fn [{:keys [type text code title]}]
                 (when (and render! (not (#{:delta :notice} type))) (render! nil))
                 (case type
                   ;; The same response can contain a progress sentence and a
                   ;; tool call. Stream on a terminal; scripts get the final message below.
                   :delta (when render! (render! text))
                   (:notice :retry) (term/message! nil text)
                   :cell (cond verbose (term/message! nil code)
                               (and render! title (not= "quiet" (:trace settings)))
                               (term/message! nil (str "  " title)))
                   :result (when verbose (term/message! nil text))
                   nil))
        live (when (:connection settings) (image/open settings))
        session (session/open-session
                 (assoc settings :image live :event! events :interactive? tty?
                        :approve (partial approve-once (and tty? (not budget)))
                        :yes (or (:yes settings) (and budget (not (:ask settings))))))]
    (try
      (session/warm! session)
      (cond
        eval (let [result (session/evaluate! session eval)]
               (when-not (string? result) (throw (ex-info (repl/text result) {})))
               (println (term/display result)))
        prompt (do (session/prompt! session
                                    (if (seq images)
                                      {:content prompt :images (mapv #(media/add! (:own (:images session)) %) images)}
                                      prompt)
                                    budget)
                   (when-not render!
                     (let [text (term/display (:content (peek (:messages @(:state session)))))]
                       (print text)
                       (when-not (str/ends-with? text "\n") (println))
                       (flush))))
        :else (doseq [code (take-while some? (repeatedly read-cell))
                      :when (not (str/blank? code))]
                (println (term/display (repl/text (session/evaluate! session code))))))
      (finally
        ((:close! session))
        (image/close! live)
        (when render! (render! nil))))))
