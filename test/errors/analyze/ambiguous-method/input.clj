(ns input)

(defn check [i]
  (let [i (int i)]
    (java.util.Objects/checkIndex i 5)))
