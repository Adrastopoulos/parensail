(ns parensail.config.plugins-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.agent.guidance :as guidance]
            [parensail.config.plugins :as plugins]
            [parensail.protocol.mcp :as mcp]
            [parensail.repl.host :as repl]
            [parensail.session.core :as session])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.io File]
           [java.net InetAddress InetSocketAddress]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private attrs (make-array FileAttribute 0))

(defn- schema [kind & [version]] (str "https://agent-plugins.org/schemas/" (or version "1.1.0") "/" kind ".schema.json"))

(defn- write! ^File [root path content]
  (let [file (io/file root path)]
    (io/make-parents file)
    (spit file (if (string? content) content (json/write-str content)))
    file))

(defn- link! [root path target]
  (Files/createSymbolicLink (.toPath (io/file root path)) (.toPath (io/file target)) attrs))

(defn- delete-tree! [^File file]
  (when-not (Files/isSymbolicLink (.toPath file)) (run! delete-tree! (.listFiles file)))
  (io/delete-file file))

(defn- with-plugin
  "Calls f with the folder of a plugin that has only a manifest, and a function that loads it."
  [f]
  (let [top (.getCanonicalFile (.toFile (Files/createTempDirectory "plugins" attrs)))
        root (io/file top "devtools")]
    (try
      (write! root "plugin.json" {:$schema (schema "plugin") :name "devtools"})
      (f root (fn [& more] (plugins/load! (into [(str root)] more) {:data (io/file top "data")})))
      (finally (delete-tree! top)))))

(defn- servers! [root servers] (write! root "mcp.json" {:$schema (schema "mcp") :mcpServers servers}))

(deftest a-plugin-that-breaks-the-format-is-left-out-with-a-note
  (with-plugin
    (fn [root load!]
      (servers! root {})
      (is (= {:plugins [{:name "devtools" :root (str root)}] :mcp {} :notes []} (load!)))
      (testing "an unknown field has no meaning, but does no harm"
        (write! root "plugin.json" {:$schema (schema "plugin") :name "devtools" :displayName "Tools" :skills "elsewhere"
                                    :author {:name "A"} :keywords ["a"] :extensions {:com.example {:any [1]}}})
        (let [{:keys [plugins notes]} (load!)]
          (is (= 1 (count plugins) (count notes)))
          (is (str/ends-with? (first notes) ": skills"))))
      (doseq [wrong [{:name "Devtools"} {:name "a--b"} {:name ""} {:name nil} {:$schema (schema "plugin" "9.0.0")} {:version 1}
                     {:author {:phone "1"}} {:keywords "a"} {:extensions {:com.example 1}} {:license nil}]]
        (write! root "plugin.json" (merge {:$schema (schema "plugin") :name "devtools"} wrong))
        (is (= [[] 1] ((juxt :plugins (comp count :notes)) (load!))) (pr-str wrong)))
      (doseq [wrong ["{" "[]" (str (json/write-str {:$schema (schema "plugin") :name "devtools"}) " {}")]]
        (write! root "plugin.json" wrong)
        (is (= [] (:plugins (load!))) wrong)))))

(deftest one-wrong-plugin-does-not-stop-the-others
  (with-plugin
    (fn [root load!]
      (let [copy (io/file (.getParentFile ^File root) "copy")]
        (write! copy "plugin.json" {:$schema (schema "plugin") :name "devtools"})
        (let [{:keys [plugins notes]} (load! "/missing/plugin" "relative" (str copy))]
          (is (= [(str root)] (map :root plugins)))
          (is (= 3 (count notes))))))))

(deftest a-server-that-breaks-the-format-is-left-out-and-the-others-stay
  (with-plugin
    (fn [root load!]
      (write! root "bin/server" "")
      (.mkdirs (io/file root "work"))
      (link! root "bin/outside" "/bin/sh")
      (link! root "away" "/")
      (let [good {:type "stdio" :command "npx"}
            wrong {:no-type {:command "npx"} :kind {:type "http" :url "https://example.org"} :old {:type "sse" :url "https://example.org"}
                   :mixed (assoc good :url "https://example.org") :shell (assoc good :command "npx server") :absolute (assoc good :command "/bin/sh")
                   :escape (assoc good :command "./../../bin/sh") :linked (assoc good :command "./bin/outside") :missing (assoc good :command "./none")
                   :reserved (assoc good :env {:PLUGIN_ROOT "/"}) :args (assoc good :args "a") :cwd (assoc good :cwd "work")
                   :cwd-up (assoc good :cwd "${PLUGIN_ROOT}/..") :cwd-near (assoc good :cwd "${PLUGIN_ROOT}-other") :cwd-link (assoc good :cwd "./away")
                   :data-up (assoc good :cwd "${PLUGIN_DATA}/../..") :extended (assoc good :extensions {:a 1})
                   :plain {:type "streamable-http" :url "http://example.org"} :user {:type "streamable-http" :url "https://me@example.org"}
                   :fragment {:type "streamable-http" :url "https://example.org#a"}
                   :twice {:type "streamable-http" :url "https://example.org" :headers {:X-A "1" :x-a "2"}}
                   :split {:type "streamable-http" :url "https://example.org" :headers {:X-A "1\r\nB: 2"}}
                   :text "npx"}]
        (servers! root (assoc wrong :good (assoc good :cwd "./work" :extensions {:com.example {}})))
        (let [{:keys [mcp notes plugins]} (load!)]
          (is (= [(keyword "devtools:good")] (keys mcp)))
          (is (= (str (io/file root "work")) (:cwd (val (first mcp)))))
          (is (= (count wrong) (count notes)))
          (is (= 1 (count plugins)))))
      (testing "a file for another version, or with more in it, turns off only the servers"
        (doseq [file [{:$schema (schema "mcp" "1.0.0") :mcpServers {}} {:$schema (schema "mcp") :mcpServers {} :more 1} {:$schema (schema "mcp")} "{"]]
          (write! root "mcp.json" file)
          (is (= [1 {} 1] ((juxt (comp count :plugins) :mcp (comp count :notes)) (load!)))))))))

(deftest a-server-runs-in-its-plugin-with-the-two-folders
  (with-plugin
    (fn [root load!]
      ;; The program gets none of our variables, so the script names Java itself.
      (.setExecutable (write! root "bin/server" (str "#!/bin/sh\npwd > \"$PLUGIN_DATA/started\"\nexec '" (System/getProperty "java.home") "/bin/java' -cp '"
                                                     (str/join ":" (map #(.getAbsolutePath (io/file %)) (str/split (System/getProperty "java.class.path") #":")))
                                                     "' clojure.main -m support.mcp-server \"$@\"\n")) true)
      (servers! root {:env {:type "stdio" :command "./bin/server" :args ["${PLUGIN_DATA}"]
                            :env {:CONFIG "${PLUGIN_ROOT}/a ${HOME} ${PLUGIN_ROOT"}}})
      (let [{:keys [mcp notes]} (load!)
            data (str (io/file (.getParentFile ^File root) "data" "devtools"))
            id (keyword "devtools:env")]
        (is (= [] notes))
        (is (= [data] (:args (mcp id))))
        (with-open [session (mcp/open-session mcp)]
          (let [{:keys [env]} (:structured-content (mcp/call session id "environment" {}))]
            (is (= {:PLUGIN_ROOT (str root) :PLUGIN_DATA data :CONFIG (str root "/a ${HOME} ${PLUGIN_ROOT")}
                   (select-keys env [:PLUGIN_ROOT :PLUGIN_DATA :CONFIG])))
            (is (= (str root) (str/trim (slurp (io/file data "started")))))))))))

(deftest fixed-headers-are-texts-and-not-commands
  (with-plugin
    (fn [root load!]
      (let [seen (promise)
            http (doto (HttpServer/create (InetSocketAddress. (InetAddress/getLoopbackAddress) 0) 0)
                   (.createContext "/" (reify HttpHandler
                                         (handle [_ exchange]
                                           (deliver seen (into {} (map (fn [[k v]] [(str/lower-case k) (vec v)])) (.getRequestHeaders ^HttpExchange exchange)))
                                           (.sendResponseHeaders exchange 500 -1)
                                           (.close exchange))))
                   .start)]
        (try
          (servers! root {:web {:type "streamable-http" :url (str "http://127.0.0.1:" (.getPort (.getAddress http)) "/mcp")
                                :headers {:X-Tenant "touch ${PLUGIN_ROOT}/made" :Accept "text/none"}}})
          (with-open [session (mcp/open-session (:mcp (load!)))]
            (is (thrown? Exception (mcp/tools session (keyword "devtools:web"))))
            (let [headers (deref seen 10000 {})]
              (is (= ["touch ${PLUGIN_ROOT}/made"] (headers "x-tenant")))
              (is (not-any? #{"text/none"} (headers "accept")))))
          (finally (.stop http 0)))))))

(deftest the-sandbox-can-read-a-plugin-and-not-change-it
  (with-plugin
    (fn [root load!]
      (let [file (write! root "skills/deploy/references/steps.md" "First.")
            workspace (doto (io/file (.getParentFile ^File root) "work") .mkdirs)
            ask! (fn [plugins code]
                   (let [s (session/open-session {:workspace workspace :plugins plugins :interactive? true :event! identity})]
                     (try (repl/text (session/evaluate! s code)) (catch Exception e (ex-message e)) (finally ((:close! s))))))]
        (is (= "\"First.\"" (ask! (:plugins (load!)) (pr-str (list 'slurp (str file))))))
        (is (not (str/includes? (str (ask! [] (pr-str (list 'slurp (str file))))) "First.")))
        (ask! (:plugins (load!)) (pr-str (list 'spit (str file) "Changed.")))
        (is (= "First." (slurp file)))))))

(deftest the-skills-of-a-plugin-say-where-their-files-are
  (with-plugin
    (fn [root load!]
      (let [skill (fn [name] (str "---\nname: " name "\ndescription: From the plugin\n---\nbody"))
            workspace (doto (io/file (.getParentFile ^File root) "work") .mkdirs)
            found #(guidance/discover {:workspace (str workspace) :plugins (:plugins (load!))})
            read! (fn [found id] ((get-in found [:operations "skill/load" :invoke]) id))]
        (write! root "skills/deploy/SKILL.md" (skill "deploy"))
        (write! root "skills/other/SKILL.md" (skill "wrong-name"))
        (write! root "skills/group/deep/SKILL.md" (skill "deep"))
        (write! root "rules/always.md" "---\nalwaysApply: true\n---\nObey the plugin.")
        (write! (.getParentFile ^File root) "outside/SKILL.md" (skill "outside"))
        (link! root "skills/outside" (io/file (.getParentFile ^File root) "outside"))
        (is (= {"deploy" "From the plugin"} (:skills (found))))
        (is (= {} (:rules (found))))
        (is (str/ends-with? (read! (found) "deploy") (str "body\n\nThe files of this skill are in " root "/skills/deploy")))
        (testing "next to one of the project with the same name"
          (write! workspace ".agents/skills/deploy/SKILL.md" (str/replace (skill "deploy") "plugin" "project"))
          (is (= {"plugin:devtools:deploy" "From the plugin" "workspace:deploy" "From the project"} (:skills (found)))))))))
