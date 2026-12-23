(ns provmemberfail.install
  "Fails while loading.")

;; slow enough for the threads of appprovmemberwait to be waiting on the load
(Thread/sleep 300)
(throw (ex-info "provmemberfail is broken" {}))
