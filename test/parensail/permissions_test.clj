(ns parensail.permissions-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.permissions :as permissions]
            [parensail.session :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest a-session-grant-authorizes-only-the-approved-command-until-revoked
  (let [workspace (.toFile (Files/createTempDirectory "grants" (make-array FileAttribute 0)))
        answers (atom [:session false false])
        settings {:workspace workspace :commands true :interactive? true :event! identity
                  :approve (fn [_] (ffirst (swap-vals! answers rest)))}
        s (session/open-session settings)
        cmd "(project/run \"/bin/sh\" \"-c\" \"printf X >> output\")"
        file (io/file workspace "output")]
    (try
      (session/evaluate! s cmd)
      (session/evaluate! s cmd)
      (is (= "XX" (slurp file)))
      (is (thrown-with-msg? Exception #"declined" (session/evaluate! s "(project/run \"/bin/rm\" \"output\")")))
      (permissions/change! (:policy s) :reset)
      (is (thrown-with-msg? Exception #"declined" (session/evaluate! s cmd)))
      (is (= "XX" (slurp file)))
      (finally
        ((:close! s))
        (io/delete-file file true)
        (io/delete-file workspace)))))

(deftest an-unattended-allowance-is-an-argument-vector-not-a-shell-prefix
  (let [argv ["/usr/bin/printf" "ok"]
        policy (permissions/policy {:yes true :allowed-commands [argv]})
        permitted? #(permissions/authorize! policy (constantly false) {:outside-sandbox %})]
    (is (permitted? argv))
    (is (not (permitted? (conj argv "extra"))))
    (is (not (permitted? ["/bin/sh" "-c" "/usr/bin/printf ok"])))
    (is (not (permissions/authorize! policy (constantly false) {:GET "https://example.org/"})))
    (permissions/change! policy :reset)
    (is (not (permitted? argv)))))
