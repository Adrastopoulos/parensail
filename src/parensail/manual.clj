(ns parensail.manual
  "The pages of the manual. Each is a Markdown file in parensail/help: its title, then a
  line that says what it is about. The command line and (help) show them, and GitHub does."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def topics
  "The pages in the order in which a new person reads them."
  ["chats" "keys" "permissions" "settings" "extend" "scripts"])

(defn page
  "The text of a page, or nil if there is none with this name."
  [topic]
  (when (some #{topic} topics) (slurp (io/resource (str "parensail/help/" topic ".md")))))

(defn summary
  "What a page is about, in a line."
  [topic]
  (nth (str/split-lines (page topic)) 2))

(defn index
  "The list of all pages."
  []
  (str/join "\n" (map #(format "  %-13s %s" % (summary %)) topics)))
