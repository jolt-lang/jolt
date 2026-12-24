;; A record or type costs about the same to build, assoc and read whatever its
;; field count, as on the JVM, where every deftype is a class with one real field
;; per declared field. Jolt used to keep the fields of a type wider than eight in
;; a separate vector: two allocations per instance, a rest-list constructor, and
;; an assoc that copied both, so a ninth field made construction 5x dearer.
;;
;; Only the SHAPE is asserted, measured in one run: the per-call cost at 16 and
;; at 24 fields against the cost at 8, as a ratio under a ceiling. A wider record
;; is a bigger allocation and takes more arguments, so building one grows with
;; the width (measured ~0.6 ns a field: 10 / 14 / 19 ns at 8 / 16 / 24), and the
;; ceiling grows with it: 1.8 at 16 fields, 2.5 at 24. The fall to a slow path
;; this guards against read 7x at 16 and 11x at 24. The values are checked
;; before anything is timed.

(ns record-width-scaling-test)

(defrecord R8 [a b c d e f g h])
(defrecord R16 [a b c d e f g h i j k l m n o p])
(defrecord R24 [a b c d e f g h i j k l m n o p q r s t u v w x])
(deftype T8 [a b c d e f g h])
(deftype T24 [a b c d e f g h i j k l m n o p q r s t u v w x])

(def ^:private thread-mx (java.lang.management.ManagementFactory/getThreadMXBean))
(defn- cpu-ns [] (.getCurrentThreadCpuTime thread-mx))

(defn- timed [b f]
  (let [t (cpu-ns)]
    (dotimes [_ b] (f))
    (- (cpu-ns) t)))

;; batching as in test/vec_scaling_test.clj: each arm in batches that clear 1ms,
;; its cost the fastest batch, arms alternating over 5 rounds after a collection
(defn- batch-size [f]
  (loop [b 1]
    (if (or (>= (timed b f) 1000000) (>= b 1048576)) b (recur (* 2 b)))))

(defn- per-call-ns [b f]
  (loop [spent 0 best Long/MAX_VALUE k 0]
    (if (and (>= spent 20000000) (>= k 5))
      (/ (double best) b)
      (let [t (timed b f)]
        (recur (+ spent t) (min best t) (inc k))))))

(defn- best-pair [f1 f2]
  (f1) (f2)
  (let [b1 (batch-size f1) b2 (batch-size f2)]
    (reduce (fn [[x1 x2] i]
              (System/gc)
              (if (even? i)
                (let [y1 (per-call-ns b1 f1) y2 (per-call-ns b2 f2)] [(min x1 y1) (min x2 y2)])
                (let [y2 (per-call-ns b2 f2) y1 (per-call-ns b1 f1)] [(min x1 y1) (min x2 y2)])))
            [Double/MAX_VALUE Double/MAX_VALUE]
            (range 5))))

(defn- report [label max-ratio [t1 t2] note]
  (let [ratio (/ t2 (max 1.0 t1))]
    (println (format "record-width %s: %.1fns (8 fields) vs %.1fns ratio %.2f (ceiling %.1f)%s"
                     label t1 t2 ratio max-ratio note))
    ratio))

(def ^:private failed (atom []))

;; a miss is measured once more before it counts
(defn- judge [label max-ratio f1 f2]
  (let [m (best-pair f1 f2)
        ratio (if (<= (/ (second m) (max 1.0 (first m))) max-ratio)
                (report label max-ratio m "")
                (do (report label max-ratio m " — over the ceiling, measuring again")
                    (report label max-ratio (best-pair f1 f2) "")))]
    (when (> ratio max-ratio) (swap! failed conj label))))

(def r8 (->R8 1 2 3 4 5 6 7 8))
(def r16 (->R16 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))
(def r24 (->R24 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24))
(def r8b (->R8 1 2 3 4 5 6 7 8))
(def r24b (->R24 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24))
(def t8 (T8. 1 2 3 4 5 6 7 8))
(def t24 (T24. 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24))
(def args8 (vec (range 8)))
(def args16 (vec (range 16)))

(defn -main [& _]
  (when-not (and (= 16 (:p r16)) (= 24 (:x r24)) (= 24 (.-x ^T24 t24))
                 (= 0 (:a (assoc r24 :a 0))) (= 24 (:x (assoc r24 :a 0)))
                 (= (assoc r16 :b 0) (->R16 1 0 3 4 5 6 7 8 9 10 11 12 13 14 15 16))
                 (= 15 (:p (apply ->R16 args16))))
    (println "FAIL record-width: wrong values before any timing — fix that first")
    (System/exit 1))
  (judge "->R 16" 1.8 #(->R8 1 2 3 4 5 6 7 8) #(->R16 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))
  (judge "->R 24" 2.5 #(->R8 1 2 3 4 5 6 7 8)
         #(->R24 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24))
  (judge "T. 24" 2.5 #(T8. 1 2 3 4 5 6 7 8)
         #(T24. 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24))
  (judge "apply ->R 16" 1.8 #(apply ->R8 args8) #(apply ->R16 args16))
  (judge "assoc 16" 1.8 #(assoc r8 :a 0) #(assoc r16 :a 0))
  ;; assoc and = read ~1.55 / ~1.66 at 24 fields inline, and 2.28 / 2.42 with
  ;; the spill vector, so the ceiling sits between them; at 2.5 the spill passed.
  ;; assoc's is the higher: inline, it reads 1.91 to 2.07 on the Android runners
  (judge "assoc 24" 2.2 #(assoc r8 :a 0) #(assoc r24 :a 0))
  ;; equality reads every field of both sides: a field read is a slot read at
  ;; any width, so three times the fields is well under three times the cost
  (judge "= 24" 2.0 #(= r8 r8b) #(= r24 r24b))
  (judge "(:k r) 24" 1.5 #(:h r8) #(:x r24))
  (judge ".-f 24" 1.5 #(.-h ^T8 t8) #(.-x ^T24 t24))
  (if (seq @failed)
    (do (println (str "FAIL record-width: " (pr-str @failed) " fall to a slower path past "
                      "eight fields (host/chez/records.ss define-jrec-family, "
                      "protocols.ss make-deftype-ctor, backend_scheme/calls.clj)"))
        (System/exit 1))
    (println "record-width: passed")))

(-main)
