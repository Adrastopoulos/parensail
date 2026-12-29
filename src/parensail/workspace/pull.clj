(ns parensail.workspace.pull
  "A read-only GitHub watch. gh owns authentication. Fetch the queue, the head
  and the required checks together; never diagnose a superseded commit."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [parensail.workspace.host :as host])
  (:import [java.time Instant]))

(defn target [repo number]
  (when-not (and (string? repo) (re-matches #"[A-Za-z0-9][A-Za-z0-9-]*/[A-Za-z0-9_.-]+" repo)
                 (pos-int? number) (<= number Integer/MAX_VALUE))
    (throw (ex-info "Use (job/watch-pr \"owner/repository\" number)." {})))
  (let [[owner project] (str/split repo #"/")]
    {:owner owner :project project :number number :ref (str repo "#" number)}))

(def ^:private query
  "query($owner:String!, $repo:String!, $number:Int!, $after:String) {
     rateLimit { remaining resetAt }
     repository(owner:$owner, name:$repo) {
       pullRequest(number:$number) {
         url state isDraft headRefOid baseRefName mergeable mergedAt mergeCommit { oid }
         isInMergeQueue autoMergeRequest { enabledAt } labels(first:100) { nodes { name } }
         timelineItems(last:1, itemTypes:[REMOVED_FROM_MERGE_QUEUE_EVENT]) {
           nodes { ... on RemovedFromMergeQueueEvent { createdAt reason } }
         }
         commits(last:1) { nodes { commit { oid statusCheckRollup {
           contexts(first:100, after:$after) {
             pageInfo { hasNextPage endCursor }
             nodes {
               ... on CheckRun { name conclusion detailsUrl isRequired(pullRequestNumber:$number) }
               ... on StatusContext { context state targetUrl isRequired(pullRequestNumber:$number) }
             }
           }
         } } } }
       }
     }
   }")

(defn- page [workspace {:keys [owner project number ref]} after]
  (let [argv (cond-> ["gh" "api" "graphql" "--hostname" "github.com" "-f" (str "query=" query)
                      "-f" (str "owner=" owner) "-f" (str "repo=" project) "-F" (str "number=" number)]
               after (conj "-f" (str "after=" after)))
        {:keys [exit stdout]} (host/execute (host/command workspace argv) {:read-stdout slurp} 60)
        {:keys [data errors]} (when (seq stdout)
                                (try (json/read-str stdout :key-fn keyword) (catch Exception _ nil)))
        limit (:rateLimit data)
        pull (get-in data [:repository :pullRequest])]
    (cond
      (some #(= "RATE_LIMITED" (:type %)) errors) {:limited true :limit limit}
      (or (seq errors) (and (zero? exit) (not pull)))
      (throw (ex-info (str "Cannot watch " ref ". " (or (:message (first errors)) "Check the repository, number and gh access.")) {}))
      (not (zero? exit)) (throw (ex-info (str "gh api failed for " ref " (exit " exit "). Check gh auth status.") {:transient true}))
      :else {:pull pull :limit limit})))

(defn- failing [url {:keys [isRequired name context conclusion state detailsUrl targetUrl]}]
  (when (and isRequired (#{"FAILURE" "TIMED_OUT" "STARTUP_FAILURE" "ERROR"} (or conclusion state)))
    (str (or name context "Required check") ": " (or detailsUrl targetUrl url))))

(defn- snapshot [workspace target]
  (loop [after nil, head nil, failures []]
    (let [{:keys [pull limit limited] :as response} (page workspace target after)
          commit (get-in pull [:commits :nodes 0 :commit])
          {:keys [nodes pageInfo]} (get-in commit [:statusCheckRollup :contexts])
          current (:headRefOid pull)
          failures (into failures (keep (partial failing (:url pull))) nodes)]
      (cond
        (or limited (not= "OPEN" (:state pull))) response
        (or (and head (not= current head)) (and commit (not= current (:oid commit))))
        {:progress "The head changed; waiting for its checks." :limit limit}
        (and (:hasNextPage pageInfo) (= 0 (:remaining limit))) {:limited true :limit limit}
        (:hasNextPage pageInfo) (recur (:endCursor pageInfo) current failures)
        :else (assoc response :failures failures)))))

(defn- millis [iso] (when iso (.toEpochMilli (Instant/parse iso))))

(defn assess
  "Returns a terminal result or the next watch state. A queue exit needs two
  observations: automatic repair can re-enqueue the PR between them."
  [ref {:keys [since queued? missing] :as watch} {:keys [pull failures]} now]
  (let [{:keys [state url headRefOid isDraft mergeable isInMergeQueue autoMergeRequest baseRefName]} pull
        head (subs headRefOid 0 (min 11 (count headRefOid)))
        labels (into #{} (map :name) (get-in pull [:labels :nodes]))
        {:keys [createdAt reason]} (get-in pull [:timelineItems :nodes 0])
        removed (millis createdAt)
        gone? (and (not isInMergeQueue) (or queued? (and removed (>= removed since)))
                   (not (or autoMergeRequest (labels "auto-merge-on-update") (= "merged" reason))))
        missing (if gone? (inc (or missing 0)) 0)
        conflict? (= "CONFLICTING" mergeable)
        finish (fn [outcome text] {:outcome outcome :out (str ref " " text "\n" url)})]
    (cond
      (= state "MERGED") (finish :merged (str "merged at " (:mergedAt pull) (when-let [sha (get-in pull [:mergeCommit :oid])] (str " as " sha))))
      (= state "CLOSED") (finish :closed "closed without merging.")
      (seq failures) (finish :checks-failed (str "failed required checks on " head ":\n" (str/join "\n" failures)))
      (and conflict? (not isDraft) (labels "queue-dropped"))
      (finish :conflict (str "conflicts with " baseRefName " on " head "; automatic repair gave up."))
      (and (>= missing 2) (not (and (= "merge_conflict" reason) removed (< (- now removed) 600000))))
      (finish :left-queue (str "left the merge queue without merging on " head (when reason (str " (" reason ")")) "."))
      :else (assoc watch :queued? (or queued? isInMergeQueue) :missing missing
                   :progress (str head " · " (cond isInMergeQueue "in merge queue" isDraft "draft" conflict? "conflicting"
                                                   autoMergeRequest "auto-merge on" :else "open"))))))

(defn watch! [workspace {:keys [ref] :as target} progress!]
  (loop [watch {:since (System/currentTimeMillis)}, failures 0]
    (let [{:keys [limit limited progress transient] :as response}
          (try (snapshot workspace target)
               (catch clojure.lang.ExceptionInfo e
                 (if (and (:transient (ex-data e)) (< failures 2))
                   {:progress (ex-message e) :transient true}
                   (throw e))))
          now (System/currentTimeMillis)
          next (if (:pull response) (assess ref watch response now) watch)]
      (if (:outcome next)
        next
        (let [limited (or limited (= 0 (:remaining limit)))
              reset (when limited (millis (:resetAt limit)))]
          (progress! (cond limited (str "GitHub rate limit; resuming " (or (:resetAt limit) "in five minutes"))
                           progress progress
                           :else (:progress next)))
          ;; Back off on an unchanged head rather than spending a point per minute indefinitely.
          (Thread/sleep (long (cond reset (max 60000 (- (+ 1000 reset) now)) limited 300000
                                    (or progress (pos? (:missing next 0)) (not= (:progress watch) (:progress next))) 60000
                                    :else 120000)))
          (recur next (if transient (inc failures) 0)))))))
