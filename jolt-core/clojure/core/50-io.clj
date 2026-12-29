;;   Portions of this file are from Clojure's src/clj/clojure/core.clj and core_print.clj,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

;; clojure.core — IO tier: the *in* reader family.
;;
;; *in* is a dynamic var holding a READER: a reify over IReader whose ops close
;; over their source — a LINE (newline stripped, nil at EOF), a FORM (advancing
;; past exactly that form; the eof sentinel at end of input), and a CHARACTER
;; (a code point, -1 at end of input), all off one cursor so they interleave.
;; clojure.main/repl-read is what wants the character: it skips whitespace one
;; character at a time before handing the rest to a form read. The default *in*
;; reads real stdin through the host seams __stdin-read-line, __stdin-read-raw-line
;; for a form and, for a character read, __stdin-read-chunk, with a shared leftover
;; buffer;
;; with-in-str rebinds *in* to a string reader over one atom-held buffer, so
;; (read) consumes its form and a following (read-line) returns the REST of
;; that line — as in Clojure.
;;
;; Forms are parsed by the host seam __parse-next-numbered (one form + the index
;; just past it, nil when only whitespace remains). A JVM *in* is a
;; LineNumberingPushbackReader, so these readers number their reads the same
;; way: each keeps the counters (__numbering) its buffer's index 0 stands at, a
;; read error escapes as a LispReader$ReaderException at the stream's line and
;; column, and an unclosed collection names the line it opened on. The readers hold a CURSOR
;; into their input rather than the shrinking rest of the string: re-copied
;; tails made line/form drains O(input x items) (`make ioscaling` gates the
;; shape). Known wart shared with the parse contract: input that is only a
;; comment reads as nil rather than EOF.

(def ^:private reader-eof :jolt/reader-eof)

;; *in* is a Reader, not a map — so (map? *in*) is false, matching the JVM
;; (java.io.Reader). The reader is a reify over IReader (a non-map value, unlike
;; a defrecord which IS a map); read/read-line/read+string dispatch through its
;; methods. Each implementation closes over its own buffer atom: read may pull a
;; whole line to parse a form and hands the remainder to the next read/read-line.
(defprotocol IReader
  (-read-line [rdr] "Next line, newline stripped; nil at EOF.")
  (-read-form [rdr] "Next form; the reader-eof sentinel at end of input.")
  (-read+string [rdr eof-error? eof-value]
    "Next form plus the text consumed, trimmed as String.trim does, as
    [form text]. On EOF: throws, or returns [eof-value text] when eof-error? is false.")
  (-read-eof [rdr]
    "Raises end of input, as a read of this reader does when it finds nothing:
    the LispReader$ReaderException standing past the input.")
  (-read-char [rdr]
    "Next character as a code point; -1 at end of input — java.io.Reader's
    .read contract, which clojure.main/repl-read walks the input with.")
  (-unread-char [rdr c]
    "Steps back over the character just read, so the next -read-char,
    -read-form or -read-line sees it again. A reader here holds a CURSOR into
    its input rather than a pushback buffer, so unlike .unread on a
    PushbackReader only the character just read can go back: c is the value
    -read-char returned, and the step is what actually undoes the read.")
  (-at-line-start? [rdr]
    "True before anything is read, and afterwards whether the last read ended
    a line or hit end of input — clojure.lang.LineNumberingPushbackReader's
    .atLineStart, which clojure.main/repl asks before re-prompting."))

;; The two slots behind -at-line-start?: what the reader answers now, and what
;; it answered before the last read, so an unread can put the first back — the
;; same pair the host PushbackReader shim keeps (host-static-classes.ss).
(defn- line-start! [a v] (swap! a (fn [st] [v (nth st 0)])) nil)
(defn- line-start-undo! [a] (swap! a (fn [st] [(nth st 1) (nth st 1)])) nil)

;; *in* is also a java.io.Reader, as the JVM's LineNumberingPushbackReader is,
;; so io/reader, (.read *in*), (.readLine *in*) and (BufferedReader. *in*) take
;; it (#1380). The Reader methods go through the same cursor the IReader ops
;; read, so the two interleave. close is real: a read after it is the JVM's
;; "Stream closed".
(defn- reader-open! [closed]
  (when @closed (throw (java.io.IOException. "Stream closed"))))

;; Both readers hold their text as it is, \r and all, and so does a bulk read, a
;; slurp's among them. A character read folds each line end to one \n, as the
;; LineNumberReader under a JVM *in* does: \r is read as \n, and the \n of a \r\n is
;; owed to the next read. Explicit per-reader skip-lf? state mirrors
;; LineNumberReader.skipLF: a single-character or form/line read honors it (then
;; clears it), and a bulk read does not skip a pending \n (OpenJDK's
;; LineNumberReader.read(char[]) hands the raw text over) but records a trailing \r
;; so the following character read still skips its \n.
(defn- skip-pending-lf! [s pos skip-lf?]
  (when @skip-lf?
    (reset! skip-lf? false)
    (when (and (< @pos (count s)) (= \newline (nth s @pos)))
      (swap! pos inc))))

;; read(cbuf, off, len): the first character blocks as .read does, the rest
;; come while more? says the reader already holds them, so over stdin this
;; answers what has arrived, up to the end of its line. The count, or
;; -1 at end of input. read1 is a read of one character, unfolded.
(defn- read-chars [read1 more? buf off len]
  (if (zero? len)
    0
    (let [c (read1)]
      (if (neg? c)
        -1
        (do (aset buf off (char c))
            (loop [i 1]
              (if (and (< i len) (more?))
                (let [c (read1)]
                  (if (neg? c)
                    i
                    (do (aset buf (+ off i) (char c)) (recur (inc i)))))
                i)))))))

;; The string reader's reads, over its cursor pos and line-start pair (see
;; __string-reader). Each answers what the matching IReader op returns.
(defn- string-read-line [s pos line-start closed skip-lf?]
  ;; \n, \r and \r\n all end a line, and none of them is part of it —
  ;; java.io.BufferedReader's rule, which the host seam owns so this
  ;; reader and the port-backed ones cannot disagree about CRLF input.
  (reader-open! closed)
  (skip-pending-lf! s pos skip-lf?)
  (line-start! line-start true)
  (let [r (__string-line-from s @pos)]
    (when-not (nil? r)
      (reset! pos (nth r 1))
      (nth r 0))))

(defn- string-read-form [s pos line-start closed numbering skip-lf?]
  (reader-open! closed)
  (skip-pending-lf! s pos skip-lf?)
  (let [r (__parse-next-numbered s @pos numbering #(reset! pos %))]
    (if (nil? r)
      (do (line-start! line-start true)
          (reset! pos (count s))
          reader-eof)
      (do (reset! pos (nth r 1))
          (line-start! line-start false)
          (nth r 0)))))

;; read+string's text: what the read took, as the reference's reader hands it over
(defn- read-text [s from to] (__jtrim (__fold-line-endings (subs s from to))))

(defn- string-read+string [state eof-error? eof-value]
  (let [[s pos line-start closed numbering skip-lf?] state]
    (reader-open! closed)
    (skip-pending-lf! s pos skip-lf?)
    (let [p @pos
          r (__parse-next-numbered s p numbering #(reset! pos %))]
      (if (nil? r)
        (do (line-start! line-start true)
            (reset! pos (count s))
            (if eof-error?
              (__read-eof s numbering)
              [eof-value (read-text s p (count s))]))
        (do (reset! pos (nth r 1))
            (line-start! line-start false)
            [(nth r 0) (read-text s p (nth r 1))])))))

(defn- string-read-char [s pos line-start closed skip-lf?]
  (reader-open! closed)
  (skip-pending-lf! s pos skip-lf?)
  (let [p @pos]
    (if (< p (count s))
      (let [c (nth s p)
            folded (if (= c \return) 10 (int c))]
        (reset! pos (inc p))
        (when (= c \return) (reset! skip-lf? true))
        (line-start! line-start (= folded 10))
        folded)
      (do (reset! pos p) (line-start! line-start true) -1))))

(defn- string-read-raw-char [s pos closed skip-lf?]
  (reader-open! closed)
  (let [p @pos]
    (if (< p (count s))
      (let [c (nth s p)]
        (reset! pos (inc p))
        ;; raw chars are not skipped, but a \r ending a bulk read arms skipLF
        ;; for the next single-character read, as OpenJDK's LineNumberReader does
        (reset! skip-lf? (= c \return))
        (int c))
      -1)))

(defn __string-reader
  "A reader over string s (the with-in-str expansion calls this)."
  [s]
  (let [pos (atom 0)
        line-start (atom [true true])
        skip-lf? (atom false)
        closed (atom false)
        more? (fn [] (< @pos (count s)))
        read1 (fn [] (string-read-raw-char s pos closed skip-lf?))
        numbering (__numbering)
        state [s pos line-start closed numbering skip-lf?]]
    (reify IReader
      (-read-line [_] (string-read-line s pos line-start closed skip-lf?))
      (-read-form [_] (string-read-form s pos line-start closed numbering skip-lf?))
      (-read+string [_ eof-error? eof-value]
        (string-read+string state eof-error? eof-value))
      (-read-eof [_] (__read-eof s numbering))
      (-read-char [_] (string-read-char s pos line-start closed skip-lf?))
      (-unread-char [_ _c]
        (reset! skip-lf? false)
        (swap! pos (fn [p] (if (pos? p) (dec p) p)))
        (line-start-undo! line-start)
        nil)
      (-at-line-start? [_] (nth @line-start 0))
      java.io.Reader
      (read [this] (-read-char this))
      (read [this buf] (read-chars read1 more? buf 0 (alength buf)))
      (read [this buf off len] (read-chars read1 more? buf off len))
      (readLine [this] (-read-line this))
      (unread [this c] (reader-open! closed) (-unread-char this c))
      (atLineStart [this] (-at-line-start? this))
      ;; StringReader.ready: true until it is closed, even at the end
      (ready [_] (reader-open! closed) true)
      (close [_] (reset! closed true) nil))))

;; Real stdin: a leftover [buffer cursor] shared by read and read-line. When a
;; parse needs another line, the consumed prefix is dropped as the line is
;; appended, so the buffer only ever holds the unread tail — a single form
;; still arriving pays a copy and a re-parse per line (the parse seam is not
;; incremental), but cost is bounded by that form, never the whole session.
(def ^:private stdin-buf (atom ["" 0]))
(def ^:private stdin-line-start (atom [true true]))
(def ^:private stdin-skip-lf (atom false))
;; the counters index 0 of stdin-buf stands at: whatever the buffer drops, and
;; every line read around it, moves them on
(def ^:private stdin-numbering (__numbering))
(def ^:private stdin-closed (atom false))
;; characters of the current line still unread
(defn- stdin-more? []
  (let [sp @stdin-buf] (< (nth sp 1) (count (nth sp 0)))))
(defn- stdin-drop! [s p] (__numbering-advance! stdin-numbering s 0 p))
(defn- stdin-count! [text] (__numbering-advance! stdin-numbering text 0 (count text)))
;; Is text's last character a line end?
(defn- line-ended? [text]
  (and (pos? (count text)) (let [c (nth text (dec (count text)))] (or (= c \newline) (= c \return)))))
;; Lets go of what the buffer has had read.
(defn- stdin-compact! []
  (let [sp @stdin-buf
        s (nth sp 0)
        p (nth sp 1)]
    (stdin-drop! s p)
    (reset! stdin-buf [(subs s p) 0])))

;; More of stdin, text, after what the buffer has unread; false when text is nil,
;; the end of input.
(defn- stdin-add! [text]
  (if (nil? text)
    false
    (do (stdin-compact!)
        (swap! stdin-buf (fn [sp] [(str (nth sp 0) text) (nth sp 1)]))
        true)))

;; Resolve a pending LF for line/form reads; refill without clearing the flag
;; while the buffer is empty, so a \r ending one chunk still skips a \n that
;; starts the next.
(defn- stdin-skip-lf! []
  (when @stdin-skip-lf
    (loop []
      (let [sp @stdin-buf
            s (nth sp 0)
            p (nth sp 1)]
        (cond
          (< p (count s))
          (do (reset! stdin-skip-lf false)
              (when (= \newline (nth s p))
                (reset! stdin-buf [s (inc p)])))
          :else
          (do (reset! stdin-buf [s p])
              (if (stdin-add! (__stdin-read-raw-line))
                (recur)
                (reset! stdin-skip-lf false))))))))

;; A character read can leave the buffer holding part of a line. A form parse
;; must not see that part as the whole input, or a token cut off at its end
;; reads short ("ab" of "abc"), so the rest of the line comes first. nil from
;; the line seam means the input ended there, unterminated.
(defn- stdin-finish-line! []
  (when (and (stdin-more?) (not (line-ended? (nth @stdin-buf 0))))
    (stdin-add! (__stdin-read-raw-line))))

(defn- stdin-read-line []
  (stdin-skip-lf!)
  (let [sp @stdin-buf
        s (nth sp 0)
        r (__string-line-from s (nth sp 1))]
    (if (and r (or (< (nth r 1) (count s)) (line-ended? s)))
      (do (reset! stdin-buf [s (nth r 1)]) (nth r 0))
      ;; the rest of the line, all of it or what a character read left, is still
      ;; to come off stdin, and nil there means it ended unterminated
      (let [head (when r (nth r 0))]
        (stdin-drop! s (count s))
        ;; the seam passes over the \n of a \r\n whose \r is read
        (when (and (nil? r) (pos? (count s)) (= \return (nth s (dec (count s))))) (stdin-count! "\n"))
        (reset! stdin-buf ["" 0])
        (let [tail (__stdin-read-line)]
          (if (nil? tail)
            head
            (do (stdin-count! (str tail "\n")) (str head tail))))))))

;; Reads a form off the buffer, taking more of stdin until one is whole. Where the
;; read started, and the seam's [text end form], end nil at end of input.
(defn- stdin-parse []
  (reader-open! stdin-closed)
  (stdin-skip-lf!)
  (stdin-finish-line!)
  ;; the seam's text is the buffer's and more, so most of a buffer that is read goes
  (let [sp @stdin-buf]
    (when (> (* 2 (nth sp 1)) (count (nth sp 0))) (stdin-compact!)))
  (let [sp @stdin-buf
        p (nth sp 1)
        r (__parse-next-arriving (nth sp 0) p stdin-numbering
                                 (fn [s end] (reset! stdin-buf [s end]))
                                 __stdin-read-raw-line)
        end (nth r 1)]
    (reset! stdin-buf [(nth r 0) (if (nil? end) (count (nth r 0)) end)])
    (line-start! stdin-line-start (nil? end))
    [p r]))

(defn- stdin-read-char [fold?]
  (reader-open! stdin-closed)
  (loop []
    (let [sp @stdin-buf
          s (nth sp 0)
          p (nth sp 1)]
      (if (< p (count s))
        (let [c (nth s p)]
          (reset! stdin-buf [s (inc p)])
          (if (and fold? @stdin-skip-lf)
            (do
              (reset! stdin-skip-lf false)
              (if (= c \newline)
                (recur)
                (do (reset! stdin-skip-lf (= c \return))
                    (if (= c \return) 10 (int c)))))
            (do
              ;; a fold read folds \r to \n; a raw (bulk) read hands the char
              ;; over as it is, but still arms the next single-char skip on \r
              (reset! stdin-skip-lf (= c \return))
              (if (and fold? (= c \return)) 10 (int c)))))
        (do (reset! stdin-buf [s p])
            (if (stdin-add! (__stdin-read-chunk))
              (recur)
              (do (reset! stdin-skip-lf false) -1)))))))

(def ^:dynamic *in*
  (reify IReader
    (-read-line [_]
      (reader-open! stdin-closed)
      (line-start! stdin-line-start true)
      (stdin-read-line))
    (-read-form [_]
      (let [r (nth (stdin-parse) 1)]
        (if (nil? (nth r 1)) reader-eof (nth r 2))))
    (-read+string [_ eof-error? eof-value]
      (let [pr (stdin-parse)
            p (nth pr 0)
            r (nth pr 1)
            s (nth r 0)
            end (nth r 1)]
        (cond
          end        [(nth r 2) (read-text s p end)]
          eof-error? (__read-eof s stdin-numbering)
          :else      [eof-value (read-text s p (count s))])))
    (-read-eof [_] (__read-eof (nth @stdin-buf 0) stdin-numbering))
    ;; A character comes off the same buffer the form and line ops read, so the
    ;; three interleave: clojure.main/repl-read skips whitespace character by
    ;; character, unreads the one that ended the skip, and then reads a form
    ;; from the very next position. The pull when the buffer runs dry takes
    ;; what stdin already holds, up to the end of its line, and waits only
    ;; for the first character, as .read on the JVM's stdin reader does.
    (-read-char [_]
      (let [c (stdin-read-char true)]
        (line-start! stdin-line-start (or (= c 10) (neg? c)))
        c))
    (-unread-char [_ _c]
      (reset! stdin-skip-lf false)
      (let [sp @stdin-buf
            p (nth sp 1)]
        (when (pos? p)
          (reset! stdin-buf [(nth sp 0) (dec p)])))
      (line-start-undo! stdin-line-start)
      nil)
    (-at-line-start? [_] (nth @stdin-line-start 0))
    java.io.Reader
    (read [this] (-read-char this))
    (read [this buf] (read-chars #(stdin-read-char false) stdin-more? buf 0 (alength buf)))
    (read [this buf off len] (read-chars #(stdin-read-char false) stdin-more? buf off len))
    (readLine [this] (-read-line this))
    (unread [this c] (reader-open! stdin-closed) (-unread-char this c))
    (atLineStart [this] (-at-line-start? this))
    ;; buffered here, or waiting on stdin for the next read to take
    (ready [_] (reader-open! stdin-closed) (or (stdin-more?) (__stdin-ready?)))
    (close [_] (reset! stdin-closed true) nil)))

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
  ([stream]
   (let [v (-read-form stream)]
     (if (= v reader-eof)
       (-read-eof stream)
       v)))
  ([opts stream]
   (let [v (jolt.host/call-with-read-opts opts (fn [] (-read-form stream)))]
     (if (= v reader-eof)
       (if (contains? opts :eof)
         (get opts :eof)
         (-read-eof stream))
       v)))
  ([stream eof-error? eof-value]
   (let [v (-read-form stream)]
     (if (= v reader-eof)
       (if eof-error? (-read-eof stream) eof-value)
       v)))
  ([stream eof-error? eof-value _recursive?]
   (read stream eof-error? eof-value)))

(defmacro with-in-str
  "Evaluates body with *in* bound to a fresh reader over string s."
  [s & body]
  `(binding [*in* (__string-reader ~s)]
     ~@body))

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
