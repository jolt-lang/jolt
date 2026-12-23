(ns provmemberfail.install
  "Fails while loading.")

(throw (ex-info "provmemberfail is broken" {}))
