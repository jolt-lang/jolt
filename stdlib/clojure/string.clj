;;   Portions of this file are from Clojure's src/clj/clojure/string.clj,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

; Jolt Standard Library: clojure.string
; String manipulation functions using Jolt core string interop.

(ns clojure.string
  (:refer-clojure :exclude [replace reverse]))

;; The case fns and the searches take any Object s through its toString, like
;; the reference ((upper-case :kw) is ":KW", (capitalize 1) is "1").
;;
;; A nil s puns, as (get nil k) and (nth nil i) do: a transform answers nil, a
;; predicate false, a search nil, split nil. The reference throws
;; NullPointerException there; this is a :permissive divergence
;; (known-divergences.edn). Only the subject puns: a nil substr, match,
;; replacement or pattern alongside a real string still throws as it does there.
;; A string is already its own toString, and it is what essentially every caller
;; passes. Taking the .toString anyway sent it through the whole method-dispatch
;; arm chain to reach the String surface — ~550ns on top of a ~40ns
;; string-upcase, so (upper-case "sel") spent more than 90% of its time deciding
;; how to dispatch. Every fn in this namespace coerces through here, or through
;; text-of.
(defn- to-str [s]
  (cond
    (string? s) s
    (nil? s) (throw (new NullPointerException "s"))
    :else (.toString s)))

(defn- cast-error [x to]
  (ClassCastException. (str "class " (.getName (class x)) " cannot be cast to class " to)))

(defn- text? [x] (or (string? x) (instance? CharSequence x)))

;; The other fns take a CharSequence and nothing else, as their subject, needle or
;; replacement: its text. text-of is that of a local, without a call for a string.
(defn- char-seq [s]
  (if (or (text? s) (nil? s)) (to-str s) (throw (cast-error s "java.lang.CharSequence"))))
(defmacro ^:private text-of [s] `(if (string? ~s) ~s (char-seq ~s)))

;; What index-of and last-index-of look for, a char or a String.
(defn- string-or-char [v]
  (cond
    (or (string? v) (char? v)) v
    (nil? v) (throw (NullPointerException. "value"))
    :else (throw (cast-error v "java.lang.String"))))

(declare split* index-of*)

(defn blank?
  [s]
  (if (nil? s) true
    (= 0 (count (str-trim (text-of s))))))

(defn capitalize
  [s]
  (when-not (nil? s)
    (let [s (to-str s)]
      (if (< 1 (count s))
        (str (str-upper (subs s 0 1))
             (str-lower (subs s 1)))
        (str-upper s)))))

(defn lower-case
  [s]
  (when-not (nil? s) (str-lower (to-str s))))

(defn upper-case
  [s]
  (when-not (nil? s) (str-upper (to-str s))))

(defn includes?
  [s substr]
  (and (not (nil? s)) (not (nil? (str-find (text-of substr) (to-str s))))))

(defn join
  
  ([coll] (str-join coll))
  ([separator coll] (str-join coll separator)))

;; The reference dispatches on the match's type: a char, a CharSequence or a
;; Pattern, anything else "Invalid match arg". replace casts a char match's
;; replacement to Character (taking a string too, a jolt superset) and a string
;; match's to CharSequence; replace-first
;; concatenates either replacement as given (str of nil is ""), though a string
;; match with a nil replacement still dies on its toString. A regex match takes
;; a CharSequence as the replacement text and calls anything else as a fn of the
;; match (a map or keyword included), so a char or number is a cast to IFn.
(defn- invalid-match [match]
  (IllegalArgumentException. (str "Invalid match arg: " match)))

;; What replaces a regex match, as the natives take it: a string or a fn of the match.
(defn- regex-replacement [r]
  (cond (or (string? r) (fn? r)) r
        (nil? r) (throw (NullPointerException. "replacement"))
        (text? r) (to-str r)
        (ifn? r) (fn [g] (r g))
        :else (throw (cast-error r "clojure.lang.IFn"))))

(defn replace
  [s match replacement]
  (when-not (nil? s)
    (let [s (to-str s)]
      (cond
        (char? match)
        (cond (nil? replacement) (throw (NullPointerException. "replacement"))
              ;; a string replacement too: a documented superset (the JVM casts
              ;; it to Character; known-divergences.edn :permissive)
              (or (char? replacement) (string? replacement)) (str-replace-all match replacement s)
              :else (throw (cast-error replacement "java.lang.Character")))
        (string? match) (str-replace-all match (text-of replacement) s)
        (instance? java.util.regex.Pattern match)
        (str-replace-all match (regex-replacement replacement) s)
        (text? match) (str-replace-all (to-str match) (text-of replacement) s)
        :else (throw (invalid-match match))))))

(defn replace-first
  [s match replacement]
  (when-not (nil? s)
    (let [s (to-str s)]
      (cond
        (char? match) (str-replace match (str replacement) s)
        (string? match) (str-replace match (to-str replacement) s)
        (instance? java.util.regex.Pattern match)
        (str-replace match (regex-replacement replacement) s)
        (text? match) (str-replace (to-str match) (to-str replacement) s)
        :else (throw (invalid-match match))))))

(defn reverse
  [s]
  (when-not (nil? s) (str-reverse-b (text-of s))))

(defn split
  ([s re] (split s re 0))
  ([s re limit]
   (cond
     (and (string? s) (number? limit)) (split* s re limit)
     ;; the reference casts the pattern, then the subject, then the limit
     (not (or (nil? re) (instance? java.util.regex.Pattern re))) (throw (cast-error re "java.util.regex.Pattern"))
     (nil? s) nil
     :else (let [s (text-of s)]
             (if (or (nil? limit) (number? limit))
               (split* s re limit)
               (throw (cast-error limit "java.lang.Number")))))))

(defn- split* [s re limit]
   ;; Java Pattern.split semantics: limit > 0 caps the parts (trailing empties
   ;; kept); limit < 0 splits fully and keeps trailing empties; limit 0 (the
   ;; default) splits fully then drops trailing empty strings — but a no-match
   ;; result ([input], the only 1-element case) is returned as-is. The limit is
   ;; an int parameter, so every limit goes through RT.intCast first: 0.5 is 0,
   ;; and a long past the int range is "integer overflow" whatever its sign.
   (let [limit (int limit)
         parts (vec (str-split re s (if (pos? limit) limit nil)))]
     (if (and (zero? limit) (> (count parts) 1))
       (loop [v parts] (if (and (seq v) (= "" (peek v))) (recur (pop v)) v))
       parts)))

(defn split-lines
  "Split s on \\n or \\r\\n, returning a vector of lines."
  [s]
  ;; through split, not the raw native, for the limit-0 semantics: trailing
  ;; empty strings drop, like the reference (split-lines "a\nb\n") => ["a" "b"].
  (when-not (nil? s) (split s #"\r?\n")))

(defn starts-with?
  [s substr]
  (if (nil? s)
    false
    (do
      (when (nil? substr) (throw (new NullPointerException "substr")))
      (let [s (to-str s)
            slen (count s) slen2 (count substr)]
        (and (>= slen slen2)
             (= (subs s 0 slen2) substr))))))

(defn ends-with?
  [s substr]
  (if (nil? s)
    false
    (do
      (when (nil? substr) (throw (new NullPointerException "substr")))
      (let [s (to-str s)
            slen (count s) slen2 (count substr)]
        (and (>= slen slen2)
             (= (subs s (- slen slen2)) substr))))))

(defn ^String trim
  
  [s]
  (when-not (nil? s) (str-trim (text-of s))))

(defn triml
  
  [s]
  (when-not (nil? s) (str-triml (text-of s))))

(defn trimr
  
  [s]
  (when-not (nil? s) (str-trimr (text-of s))))

(defn escape
  [s cmap]
  (when-not (nil? s) (__str-escape-by (text-of s) cmap)))

(defn index-of
  "0-based index of the first occurrence of value in s, or nil."
  ([s value]
   (when-not (nil? s) (str-find (string-or-char value) (to-str s))))
  ([s value from]
   (when-not (nil? s) (index-of* s value from))))

(defn- index-of* [s value from]
   ;; JVM String.indexOf clamps: negative from -> 0, from past the end -> nil.
   ;; Its parameter is an int, which a long is cut down to.
   ;; str-find's third argument is the start index, so the tail is scanned in
   ;; place rather than copied out first.
   (let [st (to-str s)
         from (min (max 0 (unchecked-int (long from))) (count st))]
     (str-find (string-or-char value) st from)))

(defn last-index-of
  "Return last index of value (string or char) in s, optionally
  searching backward from from-index. Return nil if value not found."
  ;; String.lastIndexOf: a backward scan (str-last-find, natives-str.ss). The
  ;; from arity answers the largest k <= from where the match STARTS (the match
  ;; may extend past from); a negative from is nil, one past the end clamps.
  ([s value]
   (when-not (nil? s)
     (let [st (to-str s)]
       (str-last-find (string-or-char value) st (count st)))))
  ([s value from]
   (when-not (nil? s)
     (str-last-find (string-or-char value) (to-str s) (unchecked-int (long from))))))

(defn re-quote-replacement
  "Escape special characters (backslash and dollar) in a regex replacement
  string so it is used literally rather than interpreted."
  [replacement]
  ;; str first: the JVM takes any CharSequence-able value — a regex passed as
  ;; the replacement quotes its pattern source (yamlscript's re templates).
  (when-not (nil? replacement)
    (apply str
      (map (fn [ch]
             (let [c (str ch)]
               (if (or (= c "\\") (= c "$")) (str "\\" c) c)))
           (seq (str replacement))))))

;; Ported from clojure.string/trim-newline (CharSequence interop replaced with
;; portable count/subs). Removes all trailing \n or \r characters.
(defn trim-newline
  "Removes all trailing newline \\n or return \\r characters from
  string.  Similar to Perl's chomp."
  [s]
  (when-not (nil? s)
    (let [s (text-of s)]
      (loop [index (count s)]
        (if (zero? index)
          ""
          (let [c (subs s (dec index) index)]
            (if (or (= c "\n") (= c "\r"))
              (recur (dec index))
              (subs s 0 index))))))))
