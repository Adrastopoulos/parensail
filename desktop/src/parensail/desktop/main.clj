(ns parensail.desktop.main
  "A window onto a local or remote Parensail. Leaving this window detaches the client."
  (:require [cljfx.api :as fx]
            [parensail.desktop.client :as client]
            [parensail.desktop.view :as view])
  (:import [javafx.application Platform]))

(defn connection [args]
  (let [[option host & more] args]
    (cond
      (empty? args) [[(System/getProperty "parensail.command" "parensail") "bridge"] "This computer"]
      (and (= "--ssh" option) (empty? more) (string? host) (re-matches #"[A-Za-z0-9][A-Za-z0-9_.@-]*" host))
      [["ssh" "-T" "-o" "BatchMode=yes" "-o" "StrictHostKeyChecking=yes" "-o" "ForwardAgent=no"
        "-o" "ClearAllForwardings=yes" "--" host "exec \"$HOME/.local/bin/parensail\" bridge"] host]
      (and (= "--" option) (seq host)) [(vec (next args)) "Private connection"]
      :else (throw (ex-info "Usage: parensail-desktop [--ssh HOST | -- PROGRAM ARG ...]" {})))))

(defn start! [args finish!]
  (let [[argv label] (connection args)
        {:keys [state dispatch!] :as app} (client/open! argv label finish!)
        renderer (fx/create-renderer :middleware (fx/wrap-map-desc #(view/stage % dispatch!)))]
    (fx/mount-renderer state renderer)
    (assoc app :unmount! #(fx/unmount-renderer state renderer))))

(defn -main [& args]
  (let [exit (promise)]
    (try
      (let [{:keys [unmount!]} (start! args #(deliver exit true))]
        @exit
        (unmount!))
      (finally
        (shutdown-agents)
        (Platform/exit)))))
