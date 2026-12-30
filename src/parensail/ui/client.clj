(ns parensail.ui.client
  "The live interface's view of the core. `current` holds the session as data.
  Every function here asks the core, which decides."
  (:require [parensail.session.attachment :as attachment]
            [parensail.protocol.link :as link]
            [parensail.protocol.transfer :as transfer])
  (:import [java.time Duration]))

(defonce ^{:doc "The link to the core."} core (atom nil))
(defonce ^{:doc "The open session as data: :state, :policy and others are atoms to read."} current (atom nil))
(defonce ^{:doc "The images of this conversation and draft by label, such as [Image 1]."} attachments (atom {}))
(defonce ^:private mirror (atom {:view nil :messages []}))

(defn call! [op & args]
  (apply link/call! @core op args))

(defn tell! [op & args]
  (when-let [link @core] (apply link/tell! link op args)))

(defn- session [{:keys [view messages]}]
  (when view
    (let [{:keys [state functions open-page?]} view]
      (-> (dissoc view :functions :open-page?)
          (assoc :state (atom (assoc state :messages messages))
                 :policy (atom (:policy view)) :paths (atom (:paths view)) :jobs (atom (:jobs view))
                 :meter (atom (:meter view)) :web-results (atom (:web-results view))
                 :store (:saved? view) :messages messages :pending (:pending state)
                 :operations (into (sorted-map)
                                   (map (fn [[name usage]] [name {:usage usage :invoke (partial call! :invoke name)}]))
                                   functions)
                 :open-page! (when open-page? (partial call! :open-page)))))))

(defn- mirror! [f]
  (reset! current (session (swap! mirror f))))

(defn messages
  "The conversation as the core last sent it."
  []
  (:messages @mirror))

(def updates
  "State from the core. The link applies each one before a later reply."
  {:session (fn [view] (mirror! #(assoc % :view view)))
   :messages (fn [change] (mirror! #(update % :messages transfer/apply-change change)))})

(defn prompt!
  "Sends text with the images whose labels it has. Also takes the map that
  attachment/prompt returns."
  ([text] (prompt! text nil))
  ([text ^Duration budget]
   (try (call! :prompt (attachment/prompt text @attachments) (when budget (.toSeconds budget)))
        ;; Show everything the turn reported before what follows it.
        (finally (link/settle! @core)))))

(defn continue!
  "Goes on with the turn that was interrupted."
  [budget]
  (let [{:keys [pending pending-images]} @(:state @current)]
    (prompt! (cond
               (seq pending-images) {:content pending :images pending-images}
               pending pending
               :else "Continue the interrupted task. Check current state first.")
             budget)))

(defn wake! [id] (try (call! :wake id) (finally (link/settle! @core))))
(defn updated! [] (try (call! :updated) (finally (link/settle! @core))))
(defn pursue! [] (try (call! :pursue) (finally (link/settle! @core))))
(defn receive! [] (try (call! :receive) (finally (link/settle! @core))))
(defn aside! [question] (call! :aside question))
(defn evaluate! [code] (try (call! :evaluate code) (finally (link/settle! @core))))
(defn helpers! [] (call! :helpers))
(defn functions [session] (:operations session))
(defn set-model! [model] (call! :set-model model))
(defn set-effort! [effort] (call! :set-effort effort))
(defn permit! [mode] (call! :permit mode))
(defn change-rule! [kind rule] (call! :change-rule kind rule))
(defn memories [] (call! :memories))
(defn forget-memory! [id] (call! :forget-memory id))
(defn logins [] (call! :logins))
(defn setup! [] (call! :setup))
(defn use-service! [] (call! :use-service))
(defn login! [server] (call! :login server))
(defn logout! [server] (call! :logout server))
(defn add-read! [path] (call! :add-read path))
(defn switch! [selector] (call! :switch selector))
(defn move! [path] (call! :move path))
(defn chats [] (call! :chats))
(defn find-chat [selector] (call! :find-chat selector))
(defn read-chat [selector what] (call! :read-chat selector what))
(defn diff [path] (call! :diff path))
(defn candidates [] (call! :candidates))
(defn git-status [dir] (call! :git-status dir))
(defn directories [prefix] (call! :directories prefix))
(defn catalog [] (call! :catalog))
(defn live! [action] (call! :live action))
(defn copy! [text] (call! :copy text))
