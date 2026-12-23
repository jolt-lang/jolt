(ns provheld.extend
  "Registers provheld.Clock members before its provider has loaded, so every one
  is held against the claim and replayed when the claim settles. The filler
  members come first and now comes last, so a thread that looks again before
  the replay has finished misses now.")

(dotimes [i 2000]
  (__register-class-statics! "provheld.Clock" {(str "filler" i) (fn [] i)}))
(__register-class-statics! "provheld.Clock" {"now" (fn [] "held-clock")})
