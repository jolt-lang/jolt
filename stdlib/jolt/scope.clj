(ns ^{:jolt.api/internal true} jolt.scope
  "Releasing what a body holds however the body ends: with an answer, by a throw,
  or by jolt.fibers/kill!, which runs finally blocks and no catch clause.

  A kill lands where a fiber can lose its turn. That can be between making a thing
  and noting that it is held, or inside a finally block, whose rest is then
  skipped. So making and noting are one masked step here (jolt.fibers/masked), and
  so is the release.")

(defmacro masked
  "body as jolt.fibers/masked runs it. That namespace is not required here: to
  jolt build it is the mark of a program that makes fibers."
  [& body]
  `(jolt.host/fiber-masked (fn [] ~@body)))

(defn close! [x] (.close ^java.io.Closeable x))

(defn- release-all!
  "Call each of these, the rest too when one throws."
  [releases]
  (when-let [[release & more] (seq releases)]
    (try (release) (finally (release-all! more)))))

(defn unless-answered
  "f's answer. When f ends without one, undo runs."
  [undo f]
  (let [answered (volatile! false)]
    (try (let [r (f)] (vreset! answered true) r)
         (finally (when-not @answered (masked (undo)))))))

(defn- holder [held]
  (fn hold
    ([make] (hold make close!))
    ([make release]
     (masked (let [x (make)] (vswap! held conj #(release x)) x)))))

(defn holding
  "f's answer, given a function hold. (hold make) answers what make answers, which
  is closed when f is done, or given to release with (hold make release): the last
  one made first. A kill waits for make, so make should not wait for others."
  [f]
  (let [held (volatile! ())]
    (try (f (holder held))
         (finally (when (seq @held) (masked (release-all! @held)))))))

(defmacro with-held
  "with-open, by way of holding."
  [bindings & body]
  (let [hold (gensym "hold")]
    `(holding (fn [~hold]
                (let [~@(mapcat (fn [[x init]] [x `(~hold (fn [] ~init))]) (partition 2 bindings))]
                  ~@body)))))

(defn keeping
  "holding for what goes into f's answer: it is released only when f ends without
  one."
  [f]
  (let [held (volatile! ())]
    (unless-answered #(release-all! @held) #(f (holder held)))))
