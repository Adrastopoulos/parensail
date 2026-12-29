(ns parensail.once
  "A value that is made when somebody first needs it, by work that waits: a program, a
  file or a lock. `delay` runs this on the thread that asks, and keeps an exception for
  ever. A person who stops a turn at that moment would break the value for good."
  (:import [clojure.lang IDeref IPending]))

(defn once
  "Calls f with the first deref, on a thread of its own, and keeps its value. An
  interrupt ends only the wait. After a failure the next deref tries again.
  `realized?` tells whether the work has begun."
  [f]
  (let [job (atom nil)
        begin! (fn []
                 (let [done (promise)]
                   (reset! job done)
                   (Thread/startVirtualThread
                    (bound-fn []
                      (deliver done (try [(f)] (catch Throwable e (reset! job nil) [nil e])))))
                   done))]
    (reify
      IDeref
      (deref [_]
        (let [[value error] @(or @job (locking job (or @job (begin!))))]
          (if error (throw error) value)))
      IPending
      (isRealized [_] (some? @job)))))
