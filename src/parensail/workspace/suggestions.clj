(ns parensail.workspace.suggestions
  "What a person can ask for in this folder when they do not know Parensail yet."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.workspace.project :as project])
  (:import [java.io File]))

(defn- empty-folder? [workspace]
  (not-any? (fn [^File file] (not (str/starts-with? (.getName file) "."))) (.listFiles (io/file workspace))))

(defn- commits? [workspace]
  (boolean (try (project/revision workspace) (catch clojure.lang.ExceptionInfo _ nil))))

(defn for-folder
  "Prompts with a short reason, the most useful one first."
  [workspace]
  (conj (if (empty-folder? workspace)
          [["Build a small web page here that shows a clock, and tell me how to open it." "this folder is empty"]]
          (cond-> [["Read this project and explain what it does and how it works." nil]]
            (commits? workspace) (conj ["What did the last commits change, and why?" nil])
            true (conj ["Find one thing here that is worth fixing, and show me before you change it." nil])))
        ["Put ⛵ in front of my input line, live in your own code." "(live :undo) takes it back"]))
