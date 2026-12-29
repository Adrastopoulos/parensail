clojure -Srepro -P -M:test >/dev/null 2>&1
nproc; for i in $(seq $(($(nproc)*2))); do (while :; do :; done) & done
f=0; for i in $(seq 1 25); do clojure -Srepro -M:test -v parensail.ui.glass-test/a-request-during-a-selection-stays-readable-and-keeps-the-selected-text > /tmp/o.$i 2>&1 || { f=$((f+1)); grep -A3 "^FAIL" /tmp/o.$i; }; done; echo "failed $f of 25"; kill $(jobs -p)
