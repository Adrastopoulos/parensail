(ns parensail.protocol.mcp.arguments-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.protocol.mcp.arguments :as arguments]))

(def ^:private search
  {:name "search"
   :input-schema {:type "object" :required ["queries"] :additionalProperties false
                  :properties {:queries {:type "array" :items {:$ref "#/$defs/query"}} :limit {:type "integer" :maximum 50}}
                  :$defs {:query {:type "object" :required ["kind"]
                                  :properties {:kind {:enum ["Issue" "Project"]} :text {:type "string"}}}}}})

(defn- example [problem]
  (last (edn/read-string (second (re-find #"(?s)\nExample: (.*)$" problem)))))

(deftest a-wrong-call-is-answered-with-the-signature-and-a-call-that-fits
  (doseq [[given found right] [[{} "queries" {:queries [{:kind "Issue"}]}]
                               [{"queries" {"kind" "Issue"} "limit" 5} "array expected" {:queries [{:kind "Issue"}] :limit 5}]
                               [{"queries" [{"kind" "Issue" "text" "sail"}] "limit" "5"} "integer expected" {:queries [{:kind "Issue" :text "sail"}]}]
                               [{"queries" [{"kind" "Issue"}] "query" "x"} "'query' is not defined" {:queries [{:kind "Issue"}]}]]
          :let [problem (arguments/problem "tracker" search given)]]
    (is (str/includes? problem found))
    (is (str/includes? problem "(mcp/call \"tracker\" \"search\" {:queries [{:kind \"Issue\"|\"Project\", optional: :text string} …], optional: :limit integer})"))
    (is (= right (example problem)))
    (is (nil? (arguments/problem "tracker" search (update-keys right name)))))
  (is (nil? (arguments/problem "tracker" search {"queries" []}))))

(deftest a-value-that-nobody-can-make-up-is-described-and-not-invented
  (let [tool {:name "comment" :input-schema {:type "object" :required ["id" "text"]
                                             :properties {:id {:type "string" :pattern "^C-[0-9]+$"} :text {:type "string"}}}}]
    (is (str/includes? (arguments/problem "tracker" tool {"text" "Hi"}) ":id string like ^C-[0-9]+$"))
    (is (not (str/includes? (arguments/problem "tracker" tool {"text" "Hi"}) "Example")))
    (is (= {:id "C-7" :text "text"} (example (arguments/problem "tracker" tool {"id" "C-7"}))))))

(deftest a-schema-that-tells-nothing-lets-every-call-through
  (doseq [schema [nil {} {:type 5} {:type "object" :properties {:a {:$ref "https://example.org/schema"}}}
                  {:type "object" :properties {:a {:$ref "#/$defs/missing"}}}]]
    (is (nil? (arguments/problem "tracker" {:name "x" :input-schema schema} {"a" 1})) (pr-str schema))))

(deftest a-schema-that-refers-to-itself-has-a-short-signature
  (let [filters (into {} (for [n (range 60)] [(str "field" n) {:$ref "#/$defs/filter"}]))
        tool {:name "find" :input-schema {:type "object" :required ["filter"] :properties {:filter {:$ref "#/$defs/filter"}}
                                          :$defs {:filter {:type "object" :properties filters}}}}
        problem (arguments/problem "tracker" tool {})]
    (is (< (count problem) 3000))
    (is (= {:filter {}} (example problem)))))
