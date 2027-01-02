;;   Portions of this file are from Clojure's src/clj/clojure/core.clj and core_print.clj,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

;; clojure.core — IO tier: the *in* reader family.
;;
;; *in* is a dynamic var holding a READER: a reify over IReader, whose ops are a LINE and a
;; FORM, and over java.io.Reader's, a CHARACTER, off one place in the text, so that they
;; interleave, as clojure.main/repl-read wants: it skips whitespace a character at a time
;; before it hands the rest to a form read. The default *in* reads standard input, and
;; with-in-str rebinds it to a reader over a string; (read) consumes its form, and a
;; following (read-line) returns the REST of that line, as in Clojure. The text, the place
;; in it, the pushback and the counting are the host's text reader (host/chez/reader.ss),
;; which numbers its reads as the LineNumberingPushbackReader a JVM *in* is: a read error
;; escapes as a LispReader$ReaderException at the stream's line and column.

;; *in* is a Reader, not a map — so (map? *in*) is false, matching the JVM
;; (java.io.Reader). The reader is a reify over IReader (a non-map value, unlike
;; a defrecord which IS a map); read/read-line/read+string dispatch through its
;; methods.
(defprotocol IReader
  (-read-line [rdr] "Next line, newline stripped; nil at EOF.")
  (-read-form [rdr eof-error? eof-value]
    "Next form. At end of input raises the LispReader$ReaderException a read does there,
    or returns eof-value when eof-error? is false.")
  (-read-edn [rdr make eof-error? eof-value]
    "Next form of EDN, as clojure.edn/read has it: make is called with the tag and the
    element of each tagged one, for its value.")
  (-read-source [rdr blank? waiting]
    "Next form as text for the host to compile, [text line column error], nil at end of input.
    BLANK? takes the blank text after the form too; WAITING, a function or nil, is called
    each time the rest of the form has to be waited for.")
  (-read+string [rdr eof-error? eof-value]
    "As -read-form, plus the text consumed, trimmed as String.trim does: [form text]."))

;; *in* is also the java.io.Reader a JVM *in* is, a LineNumberingPushbackReader, so
;; io/reader, (.read *in*), (.readLine *in*) and (BufferedReader. *in*) take it (#1380).
;; close is real: a read after it is the JVM's "Stream closed".
(defn- no-mark [] (throw (java.io.IOException. "mark/reset not supported")))
(defn- text-reader
  "The reader over t, a text reader of the host's."
  [t]
  (reify IReader
    (-read-line [_] (__text-read-line t))
    (-read-form [_ eof-error? eof-value] (__text-read-form t eof-error? eof-value))
    (-read-edn [_ make eof-error? eof-value]
      (__text-read-edn t make eof-error? eof-value))
    (-read-source [_ blank? waiting] (__text-read-source t blank? waiting))
    (-read+string [_ eof-error? eof-value] (__text-read+string t eof-error? eof-value))
    clojure.lang.LineNumberingPushbackReader
    (read [_] (__text-read-char t))
    (read [this buf] (__text-read-chars this t buf))
    (read [this buf off len] (__text-read-chars this t buf off len))
    (readLine [_] (__text-read-line t))
    (unread [_ c]
      (if (or (number? c) (char? c) (nil? c)) (__text-unread t c) (__text-unread-chars t c)))
    (unread [_ buf off len] (__text-unread-chars t buf off len))
    (atLineStart [_] (__text-line-start? t))
    (getLineNumber [_] (__text-line t))
    (setLineNumber [_ n] (__text-set-line t n))
    (getColumnNumber [_] (__text-column t))
    (captureString [_] (__text-capture t))
    (getString [_] (__text-get-string t))
    (skip [_ n] (__text-skip t n))
    (ready [_] (__text-ready? t))
    (markSupported [_] false)
    (mark [_ _limit] (no-mark))
    (reset [_] (no-mark))
    (close [_] (__text-close t))))

(defn __string-reader
  "A reader over string s (the with-in-str expansion calls this)."
  [s]
  (text-reader (__text-reader s)))

(def ^:dynamic *in* (text-reader (__stdin-reader)))

(defn read-line
  "Reads the next line from the stream that is the current value of *in*.
  Returns nil at EOF."
  []
  (-read-line *in*))

(defn read
  "Reads the next object from stream (defaults to *in*). At EOF, throws —
  or returns eof-value when eof-error? is false.

  The 2-arity is Clojure's opts-map form, (read opts stream): an :eof key in
  opts is the value returned at end of input, and its ABSENCE (not a nil value)
  is what makes EOF throw. :features is a set of keywords added to the
  platform's (:jolt, :clj) when choosing a #? branch, and :read-cond :preserve
  reads each #? and #?@ as a reader-conditional instead of resolving it. A #?
  read with no :read-cond resolves, where the JVM refuses it. :readers is
  accepted and ignored. The 4-arity's recursive? flag is the JVM reader's own
  bookkeeping."
  ([] (read *in*))
  ([stream] (-read-form stream true nil))
  ([opts stream]
   (jolt.host/call-with-read-opts
     opts (fn [] (-read-form stream (not (contains? opts :eof)) (get opts :eof)))))
  ([stream eof-error? eof-value]
   (-read-form stream eof-error? eof-value))
  ([stream eof-error? eof-value _recursive?]
   (read stream eof-error? eof-value)))

(defmacro with-in-str
  "Evaluates body with *in* bound to a fresh reader over string s."
  [s & body]
  `(let [s# (__string-reader ~s)]
     (try
       (binding [*in* s#]
         ~@body)
       (finally
         (.close s#)))))

(defn read+string
  "Like read, plus the exact text consumed, as [form text]. Carries the same
  arity set as read, opts map included."
  ([] (read+string *in*))
  ([stream] (read+string stream true nil))
  ([opts stream]
   (if (contains? opts :eof)
     (-read+string stream false (get opts :eof))
     (-read+string stream true nil)))
  ([stream eof-error? eof-value]
   (-read+string stream eof-error? eof-value))
  ([stream eof-error? eof-value _recursive?]
   (-read+string stream eof-error? eof-value)))

(defn line-seq
  "Returns the lines of text from rdr as a lazy sequence of strings, as by
  read-line. (Jolt extension kept from the old kernel stub: a plain string
  splits into its lines.)"
  [rdr]
  (if (string? rdr)
    (seq (str-split "\n" rdr))
    (lazy-seq
      (let [line (-read-line rdr)]
        (when line
          (cons line (line-seq rdr)))))))

;; --- print-method ------------------------------------------------
;; Canonical dispatch (clojure/core.clj 3693): the :type metadata when it's a
;; keyword, else the value's type. On jolt, type is the keyword tag for
;; builtins and the class name for records, so a record or host-class method is
;; (defmethod print-method SomeType [x w] ...) — the class token is the value.
;;
;; The :default renders through the host's fast printer, and the host printer
;; consults this table first (io-streams.ss), so a method here IS the printer for
;; its type, as on the JVM: it fires from pr/prn/pr-str and nested inside
;; collections. A method keyed by a class fires for a record or a host object; a
;; built-in (number, string, vector) is keyed by its tag, since resolving a class
;; per element printed would cost more than the feature is worth.
(defmulti print-method (fn [x writer]
                         (let [t (get (meta x) :type)]
                           (if (keyword? t) t (__type-tag x)))))

(defmethod print-method :default [o w]
  (__pr-to o w)
  nil)

;; print-dup dispatches on (class x) as core.clj's does, through the class
;; lattice, so a method keyed by an interface reaches its implementers. Its
;; methods are core_print.clj's, at the end of this file. There is no :default:
;; a value with no method throws the multimethod's IllegalArgumentException
;; rather than print as something that would not read back.
(defmulti print-dup (fn [x writer] (class x)))

;; The reference's private print entry, reached by libraries through
;; @#'clojure.core/pr-on (nREPL's print middleware binds it as its default
;; print fn). Private there and here; verbatim.
(defn pr-on
  {:private true
   :static true}
  [x w]
  (if *print-dup*
    (print-dup x w)
    (print-method x w))
  nil)

;; The reference's namespace-map lifting (core_print.clj), private there and
;; here: clojure.pprint's map printer reaches it as #'clojure.core/lift-ns, the
;; way the JVM's does. jolt's own printer lifts in the host (printing.ss).
(defn- strip-ns
  [named]
  (if (symbol? named)
    (symbol nil (name named))
    (keyword nil (name named))))

(defn- lifted-ns
  "The namespace map m stays lifted under once key k is seen, given ns, the one
  lifted so far (nil before the first key); nil when k cannot be lifted."
  [ns k]
  (when (qualified-ident? k)
    (if ns
      (when (= ns (namespace k)) ns)
      (namespace k))))

(defn- lift-ns
  "Returns [lifted-ns lifted-kvs] or nil if m can't be lifted."
  [m]
  (when *print-namespace-maps*
    (loop [ns nil
           [[k v :as entry] & entries] (seq m)
           kvs []]
      (if entry
        (when-let [ns (lifted-ns ns k)]
          (recur ns entries (conj kvs [(strip-ns k) v])))
        [ns kvs]))))

;; An Eduction prints as the seq it yields — (2 3 4), not the deftype's fields —
;; and only under pr: print writes its #object form. That is the JVM's built-in
;; print-method for clojure.core.Eduction, so it is registered with the other
;; built-ins under the class (java/io-streams.ss) and rendered natively
;; (printing.ss eduction-write!), which keeps the user-method lookup off every
;; printed value. A bare Sequential/Seqable deftype prints as #object[…] on the
;; JVM; only Eduction renders sequentially.

;; A channel has no print-method of its own on the JVM: it prints Object's
;; #object form over its toString, as every host type here does through the
;; native renderer (:default). Its toString is the class and identity hash
;; (java/async.ss). There used to be a :jolt/chan method writing #<channel>,
;; which the JVM never prints.

;; Minimal synchronous agent shim. jolt has no thread pool or STM, so this is
;; enough for libraries that hold an agent but don't depend on asynchronous
;; dispatch (e.g. clojure.tools.logging's *logging-agent*, which only sends from
;; within a transaction — never the case here, so it always logs directly). An
;; agent is an atom; send/send-off apply the action immediately. NOT concurrent.
(defn agent
  "Creates an agent (an atom on jolt — synchronous, no async dispatch)."
  [state & _opts]
  (atom state))

(defn send-off
  "Apply (action state & args) to the agent's state immediately; return the agent."
  [a f & args]
  (apply swap! a f args)
  a)

(defn send
  "Like send-off on jolt (no separate thread pool)."
  [a f & args]
  (apply swap! a f args)
  a)

(defn agent-error
  "jolt agents never enter an error state."
  [_a]
  nil)

;; cast — (cast c x): nil passes through (Class.cast of null), otherwise x must
;; be an instance of c or ClassCastException is thrown, in Class.cast's words.
(defn cast [c x]
  (cond
    (nil? c) (jolt.host/cast-throw nil "java.lang.Class"
                                   "Cannot invoke \"java.lang.Class.cast(Object)\" because \"c\" is null")
    (nil? x) nil
    (instance? c x) x
    :else (throw (ClassCastException. (str "Cannot cast " (.getName (class x)) " to " (.getName c))))))

;; iteration — a seqable/reducible pager over a step fn of a continuation token k.
;; jolt has no Seqable reify dispatch, so this returns a lazy-seq (seqable, and
;; reducible through seq); the step/kf/vf/somef contract matches clojure.core.
(defn iteration
  "Creates a seqable/reducible via repeated calls to step, a function of some
  (continuation token) 'k'. The first call to step will be passed initk,
  returning 'ret'. Iff (somef ret) is true, (vf ret) will be included in the
  iteration, else iteration will terminate and vf/kf will not be called. If
  (kf ret) is non-nil it will be passed to the next step call, else iteration
  will terminate.

   step - (possibly impure) fn of 'k' -> 'ret'
   :somef - fn of 'ret' -> logical true/false, default 'some?'
   :vf - fn of 'ret' -> 'v', a value produced by the iteration, default 'identity'
   :kf - fn of 'ret' -> 'next-k' or nil (signaling 'do not continue'), default 'identity'
   :initk - the first value passed to step, default 'nil'"
  {:added "1.11"}
  [step & {:keys [somef vf kf initk]
           :or {vf identity
                kf identity
                somef some?
                initk nil}}]
  ((fn step* [ret]
     (lazy-seq
       (when (somef ret)
         (cons (vf ret)
               (when-some [k (kf ret)]
                 (step* (step k)))))))
   (step initk)))

;; Clojure 1.12's java.util.stream consumers, ported as written: each reads the
;; stream through its .iterator, so reduce honors `reduced` and the stream is
;; consumed (a terminal operation). jolt's Stream is java/streams.ss.
(defn stream-reduce!
  ([f s]
   (reduce f (iterator-seq (.iterator s))))
  ([f init s]
   (reduce f init (iterator-seq (.iterator s)))))

(defn stream-seq! [stream]
  (iterator-seq (.iterator stream)))

(defn stream-transduce!
  ([xform f stream] (stream-transduce! xform f (f) stream))
  ([xform f init stream]
   (let [f (xform f)
         ret (stream-reduce! f init stream)]
     (f ret))))

(defn stream-into!
  ([to stream]
   (if (instance? clojure.lang.IEditableCollection to)
     (with-meta (persistent! (stream-reduce! conj! (transient to) stream)) (meta to))
     (stream-reduce! conj to stream)))
  ([to xform stream]
   (if (instance? clojure.lang.IEditableCollection to)
     (with-meta (persistent! (stream-transduce! xform conj! (transient to) stream)) (meta to))
     (stream-transduce! xform conj to stream))))

;; StackTraceElement->vec — [class method file line], class and method as
;; symbols, as the reference returns them.
(defn StackTraceElement->vec [o]
  [(symbol (.getClassName o)) (symbol (.getMethodName o)) (.getFileName o) (.getLineNumber o)])

;; The reference's Inst protocol (core.clj): inst-ms* is its one method, inst-ms
;; calls it, inst? is satisfies?. So a type that extends Inst is an inst to
;; both, which the host instance checks these replaced could not answer, and a
;; miss is the protocol's own message. java.util.Date is the class every #inst
;; and java.sql date value reports here; java.time.Instant is extended by the
;; java.time provider when it loads (stdlib/jolt/time/instant.clj), the way
;; core_instant18.clj does it on the JVM.
(defprotocol Inst
  (inst-ms* [inst]))

(extend-protocol Inst
  java.util.Date
  (inst-ms* [inst] (.getTime ^java.util.Date inst)))

(defn inst-ms [inst] (inst-ms* inst))
(defn inst? [x] (satisfies? Inst x))
(defn uri? [x] (instance? java.net.URI x))

(defn uri? [x] (instance? java.net.URI x))

;; The rest of the reference clojure.core's public surface that code names, often
;; on a path that rarely runs ((catch … (resultset-seq rs))). Since a reference
;; to a var a namespace lacks is a compile error, as on the JVM, a missing one
;; kept a whole namespace from loading; each now exists, and does what the
;; reference does where jolt can, else throws when CALLED.
;; Integer/toHexString: the hash's 32-bit two's complement in lowercase hex.
;; Spelled out, since the Gambit seed has no Integer statics.
(defn- hex32 [h]
  (let [digits "0123456789abcdef"]
    (loop [n (bit-and h 0xffffffff) acc ()]
      (let [acc (cons (nth digits (rem n 16)) acc)
            n (quot n 16)]
        (if (zero? n) (apply str acc) (recur n acc))))))
(defn proxy-name
  {:tag String}
  [super interfaces]
  (let [inames (into (sorted-set) (map #(.getName %) interfaces))]
    (apply str (.replace (str *ns*) \- \_) ".proxy"
      (interleave (repeat "$")
        (concat
          [(.getName super)]
          (map #(subs % (inc (.lastIndexOf % "."))) inames)
          [(hex32 (hash inames))])))))
(defn await1 [a]
  (await a)
  a)
(defn print-ctor [o print-args w]
  (.write w "#=(")
  (.write w (.getName (class o)))
  (.write w ". ")
  (print-args o w)
  (.write w ")"))
;; Keyed by the primitive classes, which Float/TYPE and the rest name; the
;; Gambit seed has no TYPE statics, so the classes come from the interner they
;; are promoted through (class-model.ss).
(def primitives-classnames
  {(jolt.host/jolt-class-for "float") "Float/TYPE"
   (jolt.host/jolt-class-for "int") "Integer/TYPE"
   (jolt.host/jolt-class-for "long") "Long/TYPE"
   (jolt.host/jolt-class-for "boolean") "Boolean/TYPE"
   (jolt.host/jolt-class-for "char") "Character/TYPE"
   (jolt.host/jolt-class-for "double") "Double/TYPE"
   (jolt.host/jolt-class-for "byte") "Byte/TYPE"
   (jolt.host/jolt-class-for "short") "Short/TYPE"})
;; Not compiling ahead of time, the JVM's gen-class does nothing, and jolt never
;; compiles to classes. gen-interface defines a JVM interface, which jolt has no
;; use for either (definterface binds a marker), so it too expands to nil.
(defmacro gen-class [& options] nil)
(defmacro gen-interface [& options] nil)
;; There is no context classloader to bind: the body runs as it is.
(defmacro with-loading-context [& body]
  `((fn loading# [] ~@body)))
(defn resultset-seq [rs] (throw (UnsupportedOperationException. "resultset-seq: not supported in Jolt")))
(defn find-protocol-impl [protocol x] (throw (UnsupportedOperationException. "find-protocol-impl: not supported in Jolt")))
(defn -cache-protocol-fn [pf x c interf] (throw (UnsupportedOperationException. "-cache-protocol-fn: not supported in Jolt")))
(defn method-sig [meth] (throw (UnsupportedOperationException. "method-sig: not supported in Jolt")))
(defn add-classpath
  {:deprecated "1.1"}
  [url]
  (throw (UnsupportedOperationException. "add-classpath: not supported in Jolt")))

;; --- print-dup -----------------------------------------------------
;; core_print.clj's print-dup methods and the helpers they share with its
;; print-methods. The printer dispatches every value through print-dup while
;; *print-dup* is on (java/io-streams.ss: pr, print, pr-str, str and
;; print-method's :default enter it, and printing.ss sends a collection's
;; elements back here), so a method that hands a value to print-method gets jolt's
;; native printer for it and that printer's elements come back to print-dup.

;; ^meta before o, under *print-dup* or a readable *print-meta*; a lone :tag
;; prints as the tag
(defn- print-meta [o w]
  (when-let [m (meta o)]
    (when (and (pos? (count m))
               (or *print-dup*
                   (and *print-meta* *print-readably*)))
      (.write w "^")
      (if (and (= (count m) 1) (:tag m))
        (pr-on (:tag m) w)
        (pr-on m w))
      (.write w " "))))

(defn print-simple [o w]
  (print-meta o w)
  (.write w (str o)))

;; print-sequential's element walk: at most limit elements (nil for all), then
;; "..." when more remain
(defn- print-elements [print-one sep limit xs w]
  (loop [[x & xs] xs
         n limit]
    (if (and n (zero? n))
      (.write w "...")
      (do
        (print-one x w)
        (when xs
          (.write w sep)
          (recur xs (when n (dec n))))))))

(defn- print-sequential [begin print-one sep end sequence w]
  (binding [*print-level* (and (not *print-dup*) *print-level* (dec *print-level*))]
    (if (and *print-level* (neg? *print-level*))
      (.write w "#")
      (do
        (.write w begin)
        (when-let [xs (seq sequence)]
          (print-elements print-one sep (and (not *print-dup*) *print-length*) xs w))
        (.write w end)))))

(defn- print-map [m print-one w]
  (print-sequential
    "{"
    (fn [[k v] w]
      (print-one k w)
      (.write w " ")
      (print-one v w))
    ", "
    "}"
    (seq m) w))

(defmethod print-dup nil [o w] (print-method o w))
(defmethod print-dup clojure.lang.Keyword [o w] (print-method o w))

(defmethod print-dup Number [o w]
  (print-ctor o
              (fn [o w]
                (print-dup (str o) w))
              w))

(defmethod print-dup clojure.lang.Fn [o w]
  (print-ctor o (fn [o w]) w))

(prefer-method print-dup clojure.lang.IPersistentCollection clojure.lang.Fn)
(prefer-method print-dup java.util.Map clojure.lang.Fn)
(prefer-method print-dup java.util.Collection clojure.lang.Fn)

(defmethod print-dup Boolean [o w] (print-method o w))
(defmethod print-dup clojure.lang.Symbol [o w] (print-method o w))

(defmethod print-dup clojure.lang.Var [o w]
  (.write w (str "#=(var " (.name (.ns o)) "/" (.sym o) ")")))

(defmethod print-dup clojure.lang.ISeq [o w] (print-method o w))
(defmethod print-dup clojure.lang.IPersistentList [o w] (print-method o w))
(prefer-method print-dup clojure.lang.ISeq clojure.lang.IPersistentCollection)
(prefer-method print-dup clojure.lang.ISeq java.util.Collection)

(defmethod print-dup java.util.Collection [o w]
  (print-ctor o #(print-sequential "[" print-dup " " "]" %1 %2) w))

(defmethod print-dup clojure.lang.IPersistentCollection [o w]
  (print-meta o w)
  (.write w "#=(")
  (.write w (.getName (class o)))
  (.write w "/create ")
  (print-sequential "[" print-dup " " "]" o w)
  (.write w ")"))

(prefer-method print-dup clojure.lang.IPersistentCollection java.util.Collection)

(defmethod print-dup String [s w] (print-method s w))

(defmethod print-dup java.util.Map [m w]
  (print-ctor m #(print-map %1 print-dup %2) w))

(defmethod print-dup clojure.lang.IPersistentMap [m w]
  (print-meta m w)
  (.write w "#=(")
  (.write w (.getName (class m)))
  (.write w "/create ")
  (print-map m print-dup w)
  (.write w ")"))

(defmethod print-dup clojure.lang.IRecord [r w]
  (print-meta r w)
  (.write w "#")
  (.write w (.getName (class r)))
  (if *verbose-defrecords*
    (print-map r print-dup w)
    (print-sequential "[" pr-on ", " "]" (vals r) w)))

(prefer-method print-dup clojure.lang.IRecord clojure.lang.IPersistentMap)
(prefer-method print-dup clojure.lang.IPersistentCollection java.util.Map)
(prefer-method print-dup clojure.lang.IRecord clojure.lang.IPersistentCollection)
(prefer-method print-dup clojure.lang.IRecord java.util.Map)

(defmethod print-dup Character [c w] (print-method c w))
(defmethod print-dup Long [o w] (print-method o w))
(defmethod print-dup Double [o w] (print-method o w))
(defmethod print-dup clojure.lang.Ratio [o w] (print-method o w))
(defmethod print-dup java.math.BigDecimal [o w] (print-method o w))
(defmethod print-dup clojure.lang.BigInt [o w] (print-method o w))
(defmethod print-dup clojure.lang.PersistentHashMap [o w] (print-method o w))
(defmethod print-dup clojure.lang.PersistentHashSet [o w] (print-method o w))
(defmethod print-dup clojure.lang.PersistentVector [o w] (print-method o w))
(defmethod print-dup clojure.lang.LazilyPersistentVector [o w] (print-method o w))

(defmethod print-dup Class [c w]
  (cond
    (.isPrimitive c) (do
                       (.write w "#=(identity ")
                       (.write w (primitives-classnames c))
                       (.write w ")"))
    (.isArray c) (do
                   (.write w "#=(java.lang.Class/forName \"")
                   (.write w (.getName c))
                   (.write w "\")"))
    :else (do
            (.write w "#=")
            (.write w (.getName c)))))

(defmethod print-dup java.util.regex.Pattern [p w] (print-method p w))

(defmethod print-dup clojure.lang.Namespace [n w]
  (.write w "#=(find-ns ")
  (print-dup (.name n) w)
  (.write w ")"))

;; clojure/instant.clj's and clojure/uuid.clj's, which print the #inst and #uuid
;; literals print-method writes
(defmethod print-dup java.util.Date [o w] (print-method o w))
(defmethod print-dup java.util.Calendar [o w] (print-method o w))
(defmethod print-dup java.sql.Timestamp [o w] (print-method o w))
(defmethod print-dup java.util.UUID [o w] (print-method o w))
