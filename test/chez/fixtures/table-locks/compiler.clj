;; What the compiler names, compiled code calls: runtime.ss's emitted-register!. A name
;; in a comment, like ok-boot-row!, is not one.
(defn emit-register [k] (str "(emitted-register! " (pr-str k) ")"))
