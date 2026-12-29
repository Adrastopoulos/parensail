(ns parensail.provider.prices
  "List prices in dollars for a million tokens, from the price pages of the providers:
  platform.claude.com/docs/en/build-with-claude/prompt-caching and
  developers.openai.com/api/docs/pricing, read on December 28, 2026. A subscription or a
  gateway can cost less.")

(def ^:private prices
  {"claude-fable-5-2" {:input 8 :output 40 :read 0.2 :write 10 :long-write 16}
   "claude-opus-5-6" {:input 4 :output 20 :read 0.2 :write 5 :long-write 8}
   "claude-opus-5-5" {:input 4 :output 20 :read 0.2 :write 5 :long-write 8}
   "claude-sonnet-5-6" {:input 2 :output 10 :read 0.1 :write 2.5 :long-write 4}
   "claude-sonnet-5-5" {:input 2 :output 10 :read 0.1 :write 2.5 :long-write 4}
   "gpt-6.3-astra" {:input 8 :output 40 :read 0.4 :write 10 :over 272000
                    :above {:input 16 :output 60 :read 0.8 :write 20}}})

(defn cost
  "The price of one request in millionths of a dollar, or nil if nobody told it.
  cache-write includes cache-write-long, the part that stays for an hour."
  [model {:keys [input output cache-read cache-write cache-write-long]
          :or {output 0 cache-read 0 cache-write 0 cache-write-long 0}}]
  (when-let [{:keys [over above] :as price} (when input (prices model))]
    (let [{:keys [read write long-write] :as price} (if (and over (> input over)) above price)]
      (long (+ (* (:input price) (max 0 (- input cache-read cache-write)))
               (* read cache-read)
               (* write (- cache-write cache-write-long))
               (* (or long-write write) cache-write-long)
               (* (:output price) output))))))
