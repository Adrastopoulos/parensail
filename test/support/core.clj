(ns support.core
  "Runs code of the live interface against the core's real operations, in one
  process and without a terminal."
  (:require [parensail.ui.client :as client]
            [parensail.image :as image]
            [parensail.server :as server]))

(defn with-core
  "Calls f with client/call! answered by the core for a session with settings."
  [settings f]
  (let [operations (#'server/operations {:current (atom {:settings settings}) :settings settings
                                         :image (image/open {:clean true}) :peer (atom nil) :lost (atom nil) :tries (atom 0) :touched (atom false) :said (atom [])
                                         :confirmed (atom #{}) :windows (atom {})})]
    (with-redefs [client/call! (fn [op & args] (apply (operations op) args))]
      (f))))
