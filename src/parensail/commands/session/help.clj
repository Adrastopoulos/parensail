(ns parensail.commands.session.help
  (:require [parensail.commands :as commands]
            [parensail.terminal :as term]))

(defn- shortcuts [direct?]
  (str "Tab             Complete selection\n"
       "Alt+Enter       New line\n"
       "Ctrl+R          Search history\n"
       "Ctrl+C          Interrupt\n"
       "Ctrl+D          Exit on empty input"
       (when-not direct?
         (str "\nEsc             Dismiss a view or stop work · empty draft restores the last pending message\n"
              "Ctrl+O          Inspect recent cells; arrows select, PgUp/PgDn scroll\n"
              "Ctrl+T          Cycle trace detail\n"
              "Shift+Tab       Cycle reasoning effort\n"
              "Alt+Y / N / A   Allow once, deny, allow exact request for session\n"
              "Enter           Steer active work\n"
              "Ctrl+Q          Queue a separate turn · Alt+Up takes it back"))))

(def command
  {:repl? true :args "[NAME]" :help "List commands or explain one command · /help keys"
   :suggest (fn [{:keys [registry]} part]
              (commands/matching part (cons "keys" (map #(subs % 1) (keys registry)))))
   :run (fn [{:keys [ui registry direct?]} topic]
          (term/prose! ui (if (= "keys" topic) (shortcuts direct?) (commands/help registry topic))))})
