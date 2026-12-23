(ns provmember.install
  "Adds a method and a static to the runtime's java.util.TimeZone.")

(println "provmember-loaded")
(jolt.host/extend-class! "java.util.TimeZone"
                         {:methods {"getProvmemberName"
                                    (fn ([tz] (str "pm:" (.getID tz)))
                                        ([tz suffix] (str "pm:" (.getID tz) suffix)))}})
(__register-class-statics! "java.util.TimeZone" {"PROVMEMBER" 7})
