(ns parensail.setup.search
  "The search server that a new settings file names. The person sees the entry and can
  take another server. Nothing else in Parensail depends on this one."
  (:require [clojure.java.io :as io]
            [parensail.session.history :as history]
            [parensail.workspace.web :as web]))

(def web-entry {:search {:server :exa :tool "web_search_exa" :arguments {:objective "Find relevant sources" :numResults 8}}})
(def mcp-entry {:exa {:url "https://mcp.exa.ai/mcp"}})

(defn- advice [{:keys [web]}]
  (str "Web search needs the name of its server in config.edn. Without it, Parensail only reads pages. To search, replace the entry :web with\n"
       "  :web " (pr-str web-entry) "\nand add this to the map :mcp, or add the whole line if there is none:\n"
       "  :mcp " (pr-str (cond-> mcp-entry (:api-key-env web) (assoc-in [:exa :api-key-env] (:api-key-env web))))))

(defn advise!
  "The text for a person whose settings do not name a search server, once on this
  computer, or nil."
  [{:keys [web save?] :as settings}]
  (when (and save? (web/unnamed? web))
    (let [dir (history/shared-directory! settings)]
      ;; 0.3 used another name, when the search still worked without an entry.
      (when-not (.exists (io/file dir "told-search-needs-server"))
        (history/write-private! dir "told-search-needs-server" (byte-array 0))
        (advice settings)))))
