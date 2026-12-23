(ns appprovshared
  "A static one dependency claims on a class another dependency provides.")

(defn -main [& _]
  (println javax.crypto.SecretKeyFactory/PMSKF))
