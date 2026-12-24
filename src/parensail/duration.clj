(ns parensail.duration
  (:import [java.time Duration]))

(defn parse [value]
  (let [[_ digits unit] (when value (re-matches #"([1-9][0-9]{0,4})([smh])" value))
        seconds (when digits (* (parse-long digits) ({"s" 1 "m" 60 "h" 3600} unit)))]
    (when-not (and seconds (<= 1 seconds 86400))
      (throw (ex-info "Use a duration from 1s to 24h, for example 30m or 8h." {})))
    (Duration/ofSeconds seconds)))
