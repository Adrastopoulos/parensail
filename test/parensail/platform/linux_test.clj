(ns parensail.platform.linux-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.platform.linux :as linux]))

(deftest nothing-starts-on-linux-with-a-part-of-the-sandbox-missing
  ;; A machine with other rules, or none, does not know this profile.
  (with-redefs [linux/profile "parensail-0", linux/ready? (atom false)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"The sandbox cannot start"
                          ((:confined linux/functions) {:root "/" :cwd "/" :read-only? true :argv ["/bin/true"] :protect-git? true})))))
