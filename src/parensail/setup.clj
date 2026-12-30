(ns parensail.setup
  "Asks the person for a model service and a model, checks both with the service, and
  writes them to the settings file. It runs before the first chat, and later with
  (setup). Nothing is saved before the last answer."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.config :as config]
            [parensail.config.edit :as edit]
            [parensail.provider.access :as access]
            [parensail.provider.services :as services]
            [parensail.security.secrets :as secrets]
            [parensail.setup.numbered :as numbered]
            [parensail.setup.search :as search]
            [parensail.ui.glass :as glass])
  (:import [java.io File]
           [java.net URI]))

(def rights
  "What the person must know before the first prompt."
  "Code runs in a sandbox, and what leaves it asks you. (permissions) changes that.")

;; Questions. An asker has :form! and :during!, as `glass/converse!` describes them.

(defn- quit [] (ex-info "Nothing was saved." {::quit true}))

(defn- ask!
  "The value that the person gives, or ::back."
  [{:keys [form!]} form]
  (let [outcome (form! form)]
    (case outcome :stop (throw (quit)) :back ::back (:value outcome))))

(defn- wait!
  "The value of f, or ::back if the person does not want to wait."
  [{:keys [during!]} text f]
  (let [outcome (during! text f)]
    (case outcome :stop (throw (quit)) :back ::back (first outcome))))

(defn- silent
  "The result of a step that asked nothing, so the way back skips it."
  [state]
  (vary-meta state assoc ::silent? true))

(defn- walk!
  "Takes the steps in their order. Each gets the state that those before it left, and
  a problem to show. Back returns to the last step that asked something, and so does
  an error of a service. Before the first one, the result is ::back."
  [state steps]
  (loop [i 0, state state, problem nil, asked ()]
    (if (= i (count steps))
      state
      (let [after (try ((nth steps i) state problem)
                       (catch clojure.lang.ExceptionInfo e
                         (if (or (::quit (ex-data e)) (empty? asked)) (throw e) {::problem (ex-message e)})))
            failed (::problem after)
            back (first asked)]
        (cond
          (or failed (= ::back after)) (if back (recur (:i back) (:state back) failed (rest asked)) ::back)
          (::silent? (meta after)) (recur (inc i) (vary-meta after dissoc ::silent?) nil asked)
          :else (recur (inc i) after nil (conj asked {:i i :state state})))))))

(defn- fail [text] (throw (ex-info text {})))

;; What a service answers, in words for a person who sets it up

(defn- host [base-url]
  (try (let [uri (URI. base-url)] (str (or (.getHost uri) base-url) (when (pos? (.getPort uri)) (str ":" (.getPort uri)))))
       (catch java.net.URISyntaxException _ base-url)))

(defn- explained
  "Runs f, and says what an error of the service means here."
  [{:keys [name base-url sign-in?]} f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (let [{:keys [status transient]} (ex-data e)]
           (cond
             (#{401 403} status) (fail (str (or name (host base-url)) " refused " (if sign-in? "the sign-in" "the key") " (HTTP " status ")."))
             (= 404 status) (fail (str "There is no model service at " base-url "."))
             (and transient (nil? status)) (fail (str "No answer from " (host base-url) ". Check " (if name "your network" "the address") " and try again."))
             :else (throw e))))))

;; Steps

(def ^:private other {:id :other :name "Another address" :other? true})

(defn- service-items [env]
  (let [found (services/found env)
        ready? (into #{} (map :id) found)]
    (concat (for [{:keys [name found key-env count] :as service} found]
              {:label name :value service
               :detail (if (= :key found) (str "uses the key in " key-env)
                           (str "runs on this computer · " count (if (= 1 count) " model" " models")))})
            (for [{:keys [id name sign-in local?] :as service} services/known :when (not (or local? (ready? id)))]
              {:label name :value service :detail (if sign-in "sign in with your browser, or a key" "with a key")})
            [{:label (:name other) :value other :detail "your own server or proxy"}])))

(defn- service! [{:keys [asker env title first? notes]}]
  (let [items (delay (service-items env))]
    (fn [_ problem]
      (let [found (if (realized? items) @items (wait! asker "Looking for model services on this computer" (fn [_] @items)))]
        (if (= ::back found) ::back
            (ask! asker {:title title :problem problem :notes notes :items found :first? first?}))))))

(defn- address! [{:keys [asker]}]
  (fn [{:keys [other?] :as state} problem]
    (if-not other?
      (silent state)
      (loop [problem problem]
        (let [text (ask! asker {:title "Address of the service" :problem problem
                                :notes "For example http://localhost:8000/v1 or https://models.example.org/v1"})]
          (cond (= ::back text) ::back
                (str/blank? text) (recur "Type the address of its API.")
                :else (-> state (dissoc :name) (assoc :typed text))))))))

(defn- probe! [{:keys [asker]}]
  (fn [{:keys [other? typed] :as state} _]
    (if-not other?
      (silent state)
      (let [found (wait! asker (str "Asking " typed) (fn [_] (explained {:base-url typed} #(services/probe typed nil))))]
        (if (= ::back found) ::back
            (silent (-> state (merge (select-keys found [:base-url :protocol :no-list?])) (assoc :wants-key? (:refused? found)))))))))

(defn- way!
  "How the person proves who they are."
  [{:keys [asker]}]
  (fn [{:keys [other? local? found sign-in name wants-key?] :as state} problem]
    (let [key {:label "Type a key" :value :key}
          items (cond
                  other? (let [keys [key {:label "A key from an environment variable" :value :variable}] none [{:label "No key" :value :none}]]
                           (if wants-key? (concat keys none) (concat none keys)))
                  sign-in [{:label "Sign in with your browser" :value :sign-in} key])
          way (cond (= :key found) :found
                    local? :none
                    items (ask! asker {:title (str "How do you sign in to " (or name (host (:base-url state))) "?") :problem problem :items items}))]
      (cond (= ::back way) ::back
            items (assoc state :way way)
            :else (silent (assoc state :way (or way :key)))))))

(defn- typed-key! [{:keys [asker]} {:keys [id name key-page base-url] :as state} problem]
  (loop [problem problem]
    (let [key (ask! asker {:title (str "Key for " (if (:other? state) (host base-url) name)) :secret? true :problem problem
                           :notes (str (when key-page (str "You make one at " key-page ".\n"))
                                       "It is saved beside your settings, and only you can read it.")})]
      (cond (= ::back key) ::back
            (not (re-matches #"[!-~]+" key)) (recur (if (str/blank? key) "Paste the key, or press Esc for another way." "A key has no spaces or special characters."))
            :else (assoc state :credential {:api-key key} :key key :id id)))))

(defn- variable! [{:keys [asker env]} state problem]
  (loop [problem problem]
    (let [name (ask! asker {:title "Name of the environment variable" :problem problem :notes "For example MODEL_API_KEY"})]
      (cond (= ::back name) ::back
            (str/blank? (env name)) (recur (str (if (str/blank? name) "The variable" name) " is not set where Parensail started."))
            :else (assoc state :credential {:api-key (env name)} :profile {:api-key-env name})))))

(defn- sign-in! [{:keys [asker trying open-browser!]} {:keys [id name] :as state}]
  (let [profile (assoc (select-keys state [:base-url]) :sign-in (:sign-in-as state id))
        context #(cond-> (assoc trying :event! %) open-browser! (assoc :open-browser! open-browser!))
        done (wait! asker (str "Sign in to " name)
                    (fn [change!]
                      (access/sign-out! trying id profile)
                      (access/sign-in! (context (fn [{:keys [address]}]
                                                  (change! {:notes (str "Your browser opens now. If no page appears, open this address:\n" address)
                                                            :busy "Waiting for your browser" :copy address :hint "c copies the address"})))
                                       id profile)
                      true))]
    (if (= ::back done) ::back
        (silent (assoc state :credential {:sign-in (access/credential trying id profile)} :profile {:sign-in (:sign-in profile)} :sign-in? true)))))

(defn- credential! [{:keys [env] :as context}]
  (fn [{:keys [way key-env] :as state} problem]
    (case way
      :found (silent (assoc state :credential {:api-key (env key-env)} :profile {:api-key-env key-env}))
      :none (silent (assoc state :credential nil :profile {}))
      :key (typed-key! context state problem)
      :variable (variable! context state problem)
      :sign-in (sign-in! context state))))

(def ^:private protocols
  [[:openai-chat "OpenAI Chat" "most servers"] [:openai-responses "OpenAI Responses" nil] [:anthropic-messages "Anthropic Messages" nil]])

(defn- protocol! [{:keys [asker]}]
  (fn [{:keys [other? typed credential] :as state} problem]
    (if-not other?
      (silent state)
      ;; The credential can show more than the first look.
      (let [found (if credential
                    (wait! asker (str "Asking " (host (:base-url state)))
                           (fn [_] (explained state #(let [{:keys [refused? error] :as found} (services/probe typed credential)]
                                                       (if refused? (throw error) found)))))
                    state)]
        (if (= ::back found) ::back
            (let [{likely :protocol} found
                  protocol (ask! asker {:title "Which API does it speak?"
                                        :problem (or problem (when (:no-list? found) (str "Nothing at " (host (:base-url found)) " lists models. Go back if the address is wrong.")))
                                        :items (for [[id name detail] (sort-by #(not= likely (first %)) protocols)]
                                                 {:label name :value id :detail (if (= likely id) "found there" detail)})})]
              (if (= ::back protocol) ::back
                  (assoc state :protocol protocol :base-url (:base-url found) :no-list? (:no-list? found)))))))))

(defn- listed! [{:keys [asker]}]
  (fn [{:keys [no-list? key-env credential name base-url] :as state} _]
    (if no-list?
      (silent state)
      (let [list #(try (services/models state credential)
                       (catch clojure.lang.ExceptionInfo e
                         ;; Not every server of a person has a list.
                         (if (and (not key-env) (= 404 (:status (ex-data e)))) ::none (throw e))))
            models (wait! asker (str "Asking " (or name (host base-url)) " for its models") (fn [_] (explained state list)))]
        (cond (= ::back models) ::back
              (= ::none models) (silent state)
              (empty? models) (fail (str (if (:other? state) (host base-url) name) " has no model yet. Add one there first."))
              :else (silent (assoc state :models models)))))))

(defn- model! [{:keys [asker]}]
  (fn [{:keys [models] :as state} problem]
    (loop [problem problem]
      (let [model (if models
                    (ask! asker {:title "Which model?" :problem problem
                                 :items (for [{:keys [id detail]} models] {:label id :value id :detail detail})})
                    (ask! asker {:title "Which model?" :problem problem :notes "The service has no list of its models. Type the ID of one."}))]
        (cond (= ::back model) ::back
              (not (re-matches #"\S+" model)) (recur "Type the ID as the service names it.")
              :else (assoc state :model model))))))

(defn- proof [context] [(way! context) (credential! context)])

(defn- new-service [context]
  (concat [(service! context) (address! context) (probe! context)] (proof context)
          [(protocol! context) (listed! context) (model! context)]))

;; The settings file

(defn- beside ^File [^File file name]
  (io/file (.getParentFile (.getAbsoluteFile file)) name))

(defn- plain-id
  "A name for a service at an address of the person, such as :models-example-org."
  [base-url]
  (let [name (-> (host base-url) str/lower-case (str/replace #":\d+$" "") (str/replace #"[^a-z0-9]+" "-") (str/replace #"^-|-$" ""))]
    (keyword (cond (#{"localhost" "127-0-0-1" "1"} name) "local"
                   (re-find #"^[a-z]" name) name
                   :else (str "service-" name)))))

(defn- free-id [taken id]
  (first (remove taken (cons id (map #(keyword (str (name id) "-" %)) (iterate inc 2))))))

(defn- profile [id {:keys [protocol base-url model key] more :profile}]
  (cond-> (merge {:protocol protocol :base-url base-url} more)
    key (assoc :api-key-file (str (name id) ".key"))
    model (assoc :model model)))

(defn- with-credential!
  "Keeps the key or sign-in of a service, then calls save!. A failure leaves none behind."
  [{:keys [file trying lasting]} id {:keys [key sign-in?] typed-id :id} profile save!]
  (cond
    sign-in? (do (access/keep! trying lasting typed-id id profile)
                 (try (save!) (catch Throwable e (access/sign-out! lasting id profile) (throw e))))
    (not key) (save!)
    :else
    (let [target (beside file (str (name id) ".key"))
          before (when (.isFile target) (slurp target))]
      (edit/write-private! target key)
      (try (save!)
           (catch Throwable e
             (if before (edit/write-private! target before) (io/delete-file target true))
             (throw e))))))

(defn- shown-name [{:keys [other? name base-url]}]
  (if other? (host base-url) name))

(defn- create! [{:keys [^File file] :as context}]
  (let [state (walk! {} (new-service context))]
    (when (= ::back state) (throw (quit)))
    (.mkdirs (.getParentFile (.getAbsoluteFile file)))
    (let [id (if (:other? state) (plain-id (:base-url state)) (:id state))
          profile (profile id state)]
      (with-credential! context id state profile
        #(edit/write-new! file (str ";; Settings of Parensail. (setup) changes the services. `parensail help settings` explains every entry.\n"
                                    "{:provider " id "\n :providers {" id " " (pr-str profile) "}\n"
                                    " ;; The server that searches the web, and its entry below. Any MCP server with a search tool can take its place.\n"
                                    " :web " (pr-str search/web-entry) "\n :mcp " (pr-str search/mcp-entry) "\n"
                                    " :commands true :agents true}\n")))
      {:text (str "Using " (:model state) " at " (shown-name state) ". Saved in " (config/shown file) ".")
       :use {:provider id :model (:model state)}})))

;; Changes of settings that exist

(defn- known
  "What is known about a service of the settings, with its profile."
  [[id {:keys [base-url sign-in] :as profile}]]
  (let [service (some #(when (= base-url (:base-url %)) %) services/known)]
    (-> (merge {:protocol :openai-chat :name (name id)} (dissoc service :found) (dissoc profile :model :sign-in))
        (assoc :id id :saved profile)
        (cond-> (and (map? sign-in) (not (:sign-in service))) (assoc :sign-in sign-in)
                sign-in (assoc :sign-in-as sign-in :sign-in? true)
                (:sign-in service) (update :sign-in-as #(or % (:id service)))))))

(defn- service-of! [{:keys [asker config running]} title pick?]
  (fn [_ problem]
    (let [services (->> (:providers config) (filter pick?) (sort-by #(not= running (key %))))]
      (if (and (= 1 (count services)) (nil? problem))
        (silent (known (first services)))
        (ask! asker {:title title :problem problem
                     :items (for [[id {:keys [base-url]} :as entry] services]
                              {:label (name id) :value (known entry) :detail (str (host base-url) (when (= id running) " · in use"))})})))))

(defn- stored! [{:keys [env config lasting]}]
  (fn [{:keys [id saved] :as state} _]
    (silent (assoc state :credential (if (:sign-in saved)
                                       {:sign-in (access/credential lasting id saved)}
                                       (select-keys (config/connection-options {:provider id :profile (get-in config [:providers id])} env) [:api-key]))))))

(defn- save-default
  "The text of the settings with another service and model for new chats."
  [text id model]
  (let [{:keys [provider providers] top :model} (edn/read-string {:default tagged-literal} text)
        ;; The model stays where the person keeps it.
        path (if (and top (= provider id) (not (get-in providers [id :model]))) [:model] [:providers id :model])]
    (-> text (edit/put path model) (edit/put [:provider] id))))

(defn- change-model! [{:keys [file] :as context}]
  (let [state (walk! {} [(service-of! context "Which service?" any?) (stored! context) (listed! context) (model! context)])]
    (if (= ::back state) ::back
        (let [{:keys [id model]} state]
          (edit/update! file #(save-default % id model))
          {:text (str "Using " model " at " (:name state) ", here and in new chats.") :use {:provider id :model model}}))))

(defn- add! [{:keys [file config asker] :as context}]
  (let [use! (fn [state problem]
               (let [default? (ask! asker {:title (str "Use " (:model state) " from now on?") :problem problem
                                           :items [{:label "Yes, here and in new chats" :value true}
                                                   {:label "No, only add the service" :value false}]})]
                 (if (= ::back default?) ::back (assoc state :default? default?))))
        state (walk! {} (concat (new-service context) [use!]))]
    (if (= ::back state) ::back
        (let [{:keys [default? model]} state
              taken (into (set (keys (:providers config)))
                          ;; Another service can have its key in a file with this name.
                          (keep #(some->> (:api-key-file %) (re-matches #".*/([^/]+)\.key") second keyword)) (vals (:providers config)))
              id (free-id taken (if (:other? state) (plain-id (:base-url state)) (:id state)))
              profile (profile id state)]
          (with-credential! context id state profile
            #(edit/update! file (fn [text] (cond-> (edit/put text [:providers id] profile) default? (edit/put [:provider] id)))))
          (cond-> {:text (str "Added " (shown-name state) (when-not (= id (:id state)) (str " as " (name id))) ". "
                              (if default? (str "Using " model ", here and in new chats.") (str "`parensail --provider " (name id) "` starts with it.")))}
            default? (assoc :use {:provider id :model model}))))))

(defn- sign-in-again! [{:keys [file running] :as context}]
  (let [other-way (fn [{:keys [key-env sign-in local?] :as state} _]
                    (silent (cond-> (dissoc state :local? :sign-in?) (not (or key-env sign-in)) (assoc :other? true :wants-key? (not local?)))))
        state (walk! {} (concat [(service-of! context "Which service?" any?) other-way] (proof context) [(listed! context)]))]
    (if (= ::back state) ::back
        (let [{:keys [id]} state
              after (profile id state)
              change (fn [text k] (if-let [value (k after)] (edit/put text [:providers id k] value) (edit/remove text [:providers id k])))]
          (with-credential! context id state after
            (fn [] (edit/update! file #(reduce change % [:api-key-env :api-key-file :sign-in]))))
          (cond-> {:text (str "Changed the sign-in for " (name id) ".")}
            (= id running) (assoc :use {:provider id}))))))

(defn- remove! [{:keys [asker file config running lasting]}]
  (let [context {:asker asker :config config :running running}
        state (walk! {} [(service-of! context "Which service do you want to remove?" #(not (contains? (hash-set running (:provider config)) (key %))))
                         (fn [{:keys [id] :as state} problem]
                           (let [sure? (ask! asker {:title (str "Remove " (name id) "?") :problem problem
                                                    :notes "Its key or sign-in on this computer is deleted too."
                                                    :items [{:label "Keep it" :value false} {:label "Remove it" :value true}]})]
                             (if (true? sure?) (assoc state :sure? true) ::back)))])]
    (if (= ::back state) ::back
        (let [{:keys [id saved]} state
              key-file (beside file (str (name id) ".key"))]
          (edit/update! file #(edit/remove % [:providers id]))
          (when (= (str key-file) (:api-key-file saved)) (io/delete-file key-file true))
          (when (:sign-in saved) (access/sign-out! lasting id saved))
          {:text (str "Removed " (name id) ".")}))))

(defn- change! [{:keys [asker config running] :as context}]
  (let [names (keys (:providers config))
        spare? (some #(not (contains? (hash-set running (:provider config)) %)) names)]
    (loop [problem nil]
      (let [what (ask! asker {:title "Models and services" :problem problem :first? true
                              :items (cond-> [{:label "Change the model" :value change-model!}
                                              {:label "Add a service" :value add!}
                                              {:label "Sign in again, or change a key" :value sign-in-again!}]
                                       spare? (conj {:label "Remove a service" :value remove!}))})]
        (if (= ::back what)
          nil
          (let [result (try (what (assoc context :title "Which service has your model?"))
                            (catch clojure.lang.ExceptionInfo e (if (::quit (ex-data e)) (throw e) {::problem (ex-message e)})))]
            (cond (= ::back result) (recur nil)
                  (::problem result) (recur (::problem result))
                  :else result)))))))

(defn converse!
  "Asks through asker and saves the answers. Returns the :text of what was done and
  :use, the :provider and :model for this chat, or nil if nothing changed. Options:
  :env, :file, the settings file, :settings that choose where sign-ins are kept,
  :running, the service of this chat, and :open-browser!."
  [{:keys [^File file settings] :as options} asker]
  (binding [secrets/*known* (atom #{})]
    (let [context (assoc options :asker asker :title "Which service has your model?" :first? true
                         :trying {:settings {:no-history true}} :lasting (access/lasting {:settings settings}))
          config (when (.exists file) (config/read-config (str file)))]
      (cond
        (not (.exists file)) (create! (assoc context :notes "Parensail works with a model of your choice. (setup) changes it later."))
        (seq (:providers config)) (change! (assoc context :config config :first? false))
        :else (let [result (add! (assoc context :config config))] (when-not (= ::back result) result))))))

(defn quit?
  "Whether an error only says that the person ended the setup."
  [e]
  (boolean (::quit (ex-data e))))

(defn needed?
  "Whether nobody has named a model service yet."
  [path env]
  (and (nil? path) (str/blank? (env "PARENSAIL_CONFIG")) (str/blank? (env "PARENSAIL_BASE_URL"))
       (not (.exists (config/default-file)))))

(defn start!
  "Runs the conversation in this terminal, before or without a chat."
  [{:keys [forms?] :as options}]
  (if (and forms? (glass/able?))
    (let [glass (glass/connect {:inline? true :on-input (fn [_]) :on-size (fn [_]) :on-pause (fn [_])
                                :on-reset (fn [])})]
      (try (glass/start! glass #(glass/end-form! glass))
           (glass/converse! glass #(converse! options %))
           (finally ((:close! glass)))))
    (converse! options (numbered/asker))))
