(ns parensail.ui.page-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.page :as page]))

(deftest html-content
  (let [body (str "<!doctype html><html><head><title>A &amp; B</title>"
                  "<style>hidden</style></head><body><nav><a href='/'>Menu</a></nav>"
                  "<h1>Résumé</h1><!--comment--><p>Hello <b>世界</b> &lt;3<br>🌊</p>"
                  "<script src='/ignored'>bad()</script><style>p {color:red}</style>"
                  "<pre>  if (a &amp;&amp; b)\n\treturn &apos;x&apos;;</pre></body></html>")]
    (is (= {:title "A & B" :text "Résumé\nHello 世界 <3\n🌊\n  if (a && b)\n\treturn 'x';"}
           (page/extract body "Text/HTML; charset=UTF-8"))))
  (is (= "First\nSecond" (str/trim-newline (:text (page/extract "<p>First<p>Second" nil)))))
  (is (= "Read" (str/trim (:text (page/extract "<nav>Skip</nav><article>Read" "text/html")))))
  (is (= {:title "Title" :text "keep"}
         (page/extract "<title>Title</title><nav>ignore</nav><p>keep" nil)))
  (is (= "A\n\nB" (:text (page/extract "A<br><br>B" "text/html")))))

(deftest text-policy
  (doseq [mime [nil "text/plain" "text/markdown" "application/json" "application/ld+json"]]
    (let [s "  # Hi\n\t{\"x\": \"<tag>👩‍💻\"}"]
      (is (= {:text s :title nil} (page/extract s mime)))))
  (doseq [mime ["application/octet-stream" "image/png" "application/pdf"]]
    (is (thrown? clojure.lang.ExceptionInfo (page/extract "data" mime))))
  (is (thrown? clojure.lang.ExceptionInfo (page/extract "a\u0000b" "text/plain")))
  (is (= "red link\n  safe"
         (:text (page/extract (str "\u001b[31mred\u001b[0m \u001b]8;;/bad\u0007link\u001b]8;;\u001b\\"
                                   "\r\n  s\u202eaf\u2069e\u0007") nil))))
  (is (= {:title "ok" :text "safe"}
         (page/extract "<title>o&#8238;k</title>s&#27;[31mafe" "text/html"))))

(deftest window-offsets
  (is (= {:text "" :offset 0} (page/window "" 0)))
  (is (= {:text "" :offset 3} (page/window "🌊!" 3)))
  (is (= {:text "!" :offset 2} (page/window "🌊!" 2)))
  (doseq [offset [nil -1 1 2.5 "2" 4]]
    (is (thrown? clojure.lang.ExceptionInfo (page/window "🌊!" offset)))))

(deftest escaped-windows
  (let [s (.repeat "a\"\\\t\n🌊" 5000)]
    (loop [start 0]
      (let [{:keys [text offset next] :as part} (page/window s start)]
        (is (<= (count (pr-str part)) 12000))
        (is (= offset start))
        (is (= text (subs s start (or next (count s)))))
        (when next
          (is (< start next (count s)))
          (is (not (Character/isHighSurrogate (last text))))
          (when (> next start) (recur next)))))))
