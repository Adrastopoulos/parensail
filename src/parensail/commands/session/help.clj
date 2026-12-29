(ns parensail.commands.session.help
  (:require [parensail.commands :as commands]))

(defn- shortcuts [direct? {:keys [mouse? inline?]}]
  (str "(               Clojure: your functions, the agent's and Parensail's own\n"
       "Tab             Complete selection\n"
       "Alt+Enter       New line\n"
       "Ctrl+R          Search history\n"
       "Ctrl+C          Interrupt\n"
       "Ctrl+D          Exit on empty input\n"
       "Ctrl+\\          Restart the live code, also when nothing else responds"
       (when-not inline?
         (str "\nPgUp / PgDn     Scroll · Esc or Ctrl+Down returns to live output\n"
              "Ctrl+F          Search visible history · arrows select, Enter visits, Esc returns\n"
              "Alt+C           Copy " (when mouse? "selection, ") "reply, open panel or matching line via terminal (OSC 52)\n"
              (if mouse?
                (str "Mouse drag      Select text · Alt+C copies, Esc or a click clears; new output waits below\n"
                     "Mouse wheel     Scroll, also to extend a drag · Shift+drag usually selects with your terminal")
                "Mouse drag      Select and copy with your terminal · --mouse adds wheel scrolling and in-app selection")))
       (when-not direct?
         (str "\nCtrl+V          Attach the image on the clipboard · a pasted or dragged image file path also attaches it\n"
              "Esc             Dismiss a view or stop the turn · empty draft restores the last pending message\n"
              "Ctrl+O          Inspect recent cells; arrows select, PgUp/PgDn scroll\n"
              "Ctrl+T          Cycle trace detail\n"
              "Shift+Tab       Cycle reasoning effort\n"
              "Alt+Y / N / A   Allow once, deny, allow exact request for session · or Ctrl+Y / Ctrl+N\n"
              "Enter           Send. A turn that runs gets it with its next step\n"
              "Ctrl+Enter      Send now, also what is queued, and cut off the reply that is being written · or Enter on an empty line\n"
              "Ctrl+Q          Queue a separate turn · Alt+Up takes it back"))))

(def command
  {:repl? true :args "[\"name\"|:keys]" :help "List the functions that control Parensail, explain one, or list the keys"
   :suggest (fn [{:keys [registry]} part] (commands/matching part (cons :keys (keys registry))))
   :run (fn ([{:keys [registry]}] (commands/help registry))
          ([{:keys [ui registry direct?]} topic]
           (if (= "keys" topic) (shortcuts direct? (:screen ui)) (commands/help registry topic))))})
