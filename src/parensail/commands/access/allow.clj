(ns parensail.commands.access.allow
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.interaction :as interaction]))

(def command
  {:repl? true :approval? true :args "ID [session]" :required? true :help "Allow a request"
   :suggest (fn [{:keys [pending]} part] (when pending (commands/matching part [pending])))
   :run (fn [{:keys [pending say]} arg]
          (let [[id scope & extra] (when arg (str/split arg #"\s+"))]
            (when-not (and id (not extra) (or (nil? scope) (= scope "session"))
                           (interaction/decide! pending id (if scope :session true)))
              (say "No matching request."))))})
