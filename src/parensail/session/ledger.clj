(ns parensail.session.ledger
  "What a chat has accepted and still owes: messages of other agents, agents and
  commands. Each is one small file beside the chat, so it survives a crash of this
  process. It counts as accepted when put! has returned. A chat that is not saved
  has no ledger, and then these functions do nothing."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.session.history :as history])
  (:import [java.io File IOException]
           [java.nio.charset StandardCharsets]))

(defn open
  "The ledger of a saved chat. Its lock also protects this."
  [store]
  (when store {:dir (history/ledger-directory store)}))

(defn- file ^File [{:keys [dir]} kind id]
  (when-not (re-matches #"[A-Za-z0-9-]{1,64}" id) (throw (ex-info (str "Invalid ID: " (pr-str id)) {})))
  (io/file dir (name kind) (str id ".edn")))

(defn put!
  "Saves plain data under a kind and an ID, in place of what was there."
  [ledger kind id value]
  (when ledger
    (let [target (file ledger kind id)
          text (binding [*print-length* nil *print-level* nil *print-meta* false *print-namespace-maps* false] (pr-str value))]
      (try (history/write-private! (.getParentFile target) (.getName target) (.getBytes text StandardCharsets/UTF_8))
           (catch IOException e (throw (ex-info (str "Unable to save: " e) {:storage true} e))))))
  value)

(defn remove! [ledger kind id]
  (when ledger (io/delete-file (file ledger kind id) true))
  nil)

(defn entries
  "Everything of one kind, by ID."
  [{:keys [dir]} kind]
  (into {} (for [^File file (some-> dir (io/file (name kind)) .listFiles)
                 :let [[_ id] (re-matches #"(.+)\.edn" (.getName file))]
                 ;; A crash can leave the temporary file of a save.
                 :when (and id (not (str/starts-with? id ".")))]
             [id (edn/read-string (slurp file))])))
