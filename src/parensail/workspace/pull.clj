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
        {:keys [exit stdout]} (try (host/execute (host/command workspace argv) {:read-stdout slurp} 60)
                                   ;; Without gh, trying again does not help. A call that takes too long can.
                                   (catch clojure.lang.ExceptionInfo e (throw (ex-info (ex-message e) {:transient (nil? (ex-cause e))} e))))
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
      ;; Without a time, GitHub has not finished the merge.
      (and (= state "MERGED") (not (:mergedAt pull))) (assoc watch :progress (str head " · merging"))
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

(def ^:private first-tries "How often a watch asks for a pull request that it has never seen." 3)
(def ^:private patience-ms "How long GitHub can be out of reach before the watch tells that." 1800000)

(defn- retry-delay
  "Milliseconds before the next try. A short interruption costs little time, and a long one few calls."
  [failures]
  (min 300000 (* 5000 (bit-shift-left 1 (min 10 failures)))))

(defn- pause! [ms] (Thread/sleep (long ms)))

(defn watch!
  "Watches until GitHub says how the pull request ended. A failed call is never an
  end: the watch tries again, and calls warn! once if that takes long. Only a pull
  request that it has never seen, now or before with :seen?, can be a mistake.
  :since is when the watch began, also if an earlier process did that."
  [workspace {:keys [ref since seen?] :as target} {:keys [progress! warn!]}]
  (loop [watch {:since (or since (System/currentTimeMillis))}, seen? seen?, failures 0, failing-since nil]
    (let [{:keys [limit limited progress problem] :as response}
          (try (snapshot workspace target)
               (catch clojure.lang.ExceptionInfo e
                 (when-not (or seen? (and (:transient (ex-data e)) (< (inc failures) first-tries))) (throw e))
                 {:problem (ex-message e)}))
          now (System/currentTimeMillis)
          next (if (:pull response) (assess ref watch response now) watch)]
      (cond
        (:outcome next) next
        problem
        (let [failing-since (or failing-since now)
              late? (and (number? failing-since) (> (- now failing-since) patience-ms))]
          (progress! (str problem " Trying again."))
          (when late? (warn! (str "The watch of " ref " cannot reach GitHub since " (Instant/ofEpochMilli failing-since) ": " problem " It goes on trying.")))
          (pause! (retry-delay failures))
          (recur next seen? (inc failures) (if late? :told failing-since)))
        :else
        (let [limited (or limited (= 0 (:remaining limit)))
              reset (when limited (millis (:resetAt limit)))]
          (progress! (cond limited (str "GitHub rate limit; resuming " (or (:resetAt limit) "in five minutes"))
                           progress progress
                           :else (:progress next)))
          ;; Back off on an unchanged head rather than spending a point per minute indefinitely.
          (pause! (cond reset (max 60000 (- (+ 1000 reset) now)) limited 300000
                        (or progress (pos? (:missing next 0)) (not= (:progress watch) (:progress next))) 60000
                        :else 120000))
          (recur next true 0 nil))))))
