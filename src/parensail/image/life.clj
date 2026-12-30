(ns parensail.image.life
  "What the core knows of a live process, and when it gives up on one. The process
  sends a sign of life each second and names each stage that it reaches. Everything
  here is a value: the caller brings the signs and the time that passed.")

(def silence-ms
  "The one time limit of a live process: how long it can go without a sign of life. The
  same limit holds for an open interface that does not draw, and for a process that
  computes nothing while the core waits for its next stage."
  30000)

(def ^:private loop-nanos
  "The computing time that changed code has for one stage. A slow computer does not use
  it up, because only time on a processor counts."
  5000000000)

(def ^:private rest-nanos
  "A process that computes less than this between two signs has nothing to do. Its clock
  and its frames alone take two or three milliseconds."
  20000000)

(def begin
  "A process that has just started. The times say for how long there was no sign, no
  drawing and no work."
  {:stage nil :cpu 0 :drawing? false :silent 0 :undrawn 0 :resting 0})

(defn stage
  "The process reached a stage."
  [life text]
  (assoc life :stage text :cpu 0 :silent 0 :resting 0))

(defn sign
  "The process gave a sign of life. :cpu is the computing time of its longest work since
  the last stage, :spent that of the whole process since the last sign. :drawn? is nil
  before the interface is open, and then tells whether it has drawn since the last sign."
  [life {:keys [cpu spent drawn?]}]
  (cond-> (assoc life :cpu cpu :silent 0 :drawing? (some? drawn?))
    (not (false? drawn?)) (assoc :undrawn 0)
    (>= spent rest-nanos) (assoc :resting 0)))

(defn passed
  "Time went by."
  [life ms]
  (-> life (update :silent + ms) (update :undrawn + ms) (update :resting + ms)))

(defn verdict
  "Why the core gives up on the process, or nil. :changed? tells whether it runs changed
  code, and :awaited? whether the core waits for a stage that needs nobody else."
  [{:keys [cpu drawing? silent undrawn resting]} {:keys [changed? awaited?]}]
  (cond
    (and changed? (> cpu loop-nanos)) :loops
    (> silent silence-ms) :silent
    (and drawing? (> undrawn silence-ms)) :frozen
    (and awaited? (> resting silence-ms)) :rests))

(defn explain
  "A verdict in words."
  [{:keys [stage]} verdict]
  (str (case verdict
         :loops (str "it computed for " (quot loop-nanos 1000000000) " seconds without getting further")
         :silent (str "it gave no sign of life for " (quot silence-ms 1000) " seconds")
         :frozen (str "it did not draw for " (quot silence-ms 1000) " seconds")
         :rests "it waits for something that does not come")
       (when stage (str ", at: " stage))))
