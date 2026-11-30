;; Regenerates the Unicode tables java.lang.Character's property and name
;; statics read, between the GENERATED markers of two lazily loaded shims:
;;
;;   host/chez/java/char-props.ss  getDirectionality, isMirrored, isIdeographic,
;;                                 the isEmoji* family, isUnicodeIdentifierStart
;;                                 and Part, isIdentifierIgnorable
;;   host/chez/java/char-names.ss  getName and codePointOf
;;
;; Chez has no bidi class, emoji or name data, and follows a newer Unicode than
;; the JDK the conformance oracle is pinned to, so every answer is read off that
;; JDK by reflection over all code points 0..0x10FFFF.
;;
;;   CHEZ=.cache/local/chezscheme-10.4.1/bin/scheme \
;;   JAVA_CMD=/opt/homebrew/opt/openjdk@21/bin/java clojure -M tools/gen-char-unicode.clj
;;
;; Run it on the JDK test/conformance/profile.edn pins (21: Unicode 15.0).
(require '[clojure.java.shell :as sh]
         '[clojure.string :as str])

(def cps (range 0 0x110000))
(def jdk (System/getProperty "java.version"))

;; ---- run tables ----------------------------------------------------------------
;; [start value] for each run of consecutive code points with one value.
(defn runs-of [f]
  (reduce (fn [acc cp]
            (let [v (f cp)]
              (if (= v (second (peek acc))) acc (conj acc [cp v]))))
          [] cps))

(defn bytes-literal [name bs]
  (str "(define " name " #vu8(\n"
       (str/join "\n" (map #(str "  " (str/join " " %)) (partition-all 24 bs)))
       "))\n"))

;; A run table as bytes: a 3-byte big-endian start, then WIDTH bytes of value.
(defn run-bytes [rs width enc]
  (mapcat (fn [[s v]]
            (concat [(bit-shift-right s 16) (bit-and (bit-shift-right s 8) 0xFF) (bit-and s 0xFF)]
                    (let [e (enc v)]
                      (if (= width 1) [e] [(bit-shift-right e 8) (bit-and e 0xFF)]))))
          rs))

(defn flags [cp]
  (let [c (int cp)]
    (reduce bit-or 0
            (map (fn [bit p] (if p (bit-shift-left 1 bit) 0))
                 (range)
                 [(Character/isMirrored c) (Character/isIdeographic c)
                  (Character/isEmoji c) (Character/isEmojiPresentation c)
                  (Character/isEmojiModifier c) (Character/isEmojiModifierBase c)
                  (Character/isEmojiComponent c) (Character/isExtendedPictographic c)
                  (Character/isUnicodeIdentifierStart c) (Character/isUnicodeIdentifierPart c)
                  (Character/isIdentifierIgnorable c)]))))

(def dir-runs (runs-of #(Character/getDirectionality (int %))))
(def flag-runs (runs-of flags))
(assert (every? #(<= -1 (second %) 254) dir-runs))

;; ---- names -----------------------------------------------------------------------
(defn block-name [cp]
  (some-> (java.lang.Character$UnicodeBlock/of (int cp)) str (.replace "_" " ")))
(defn hex [cp] (str/upper-case (Integer/toHexString cp)))

(def named (keep (fn [cp] (when-let [n (Character/getName (int cp))] [cp n])) cps))
;; the names the block rule gives: a defined code point the name table leaves out
(defn block-form? [[cp n]] (= n (str (block-name cp) " " (hex cp))))
;; names spelled from the code point: PREFIX-HEX, and the Tangut components'
;; PREFIX-NNN, numbered from 1 across their range
(defn hex-form [[cp n]]
  (let [suffix (str "-" (hex cp))]
    (when (str/ends-with? n suffix) (subs n 0 (- (count n) (count suffix))))))
(defn tangut-form [[_ n]]
  (when (re-matches #"TANGUT COMPONENT-\d{3}" n) "TANGUT COMPONENT"))

;; [start end prefix kind] over the code points each rule spells
(def rules
  (->> named
       (keep (fn [[cp n :as r]]
               (cond (block-form? r) nil
                     (hex-form r) [cp (hex-form r) "hex"]
                     (tangut-form r) [cp (tangut-form r) "dec"])))
       (reduce (fn [acc [cp p k]]
                 (let [[s e p0 k0 :as l] (peek acc)]
                   (if (and l (= cp (inc e)) (= p p0) (= k k0))
                     (conj (pop acc) [s cp p k])
                     (conj acc [cp cp p k]))))
               [])))
;; each rule must spell exactly what the JDK answers over its whole range
(doseq [[s e p k] rules, cp (range s (inc e))]
  (assert (= (Character/getName (int cp))
             (if (= k "hex") (str p "-" (hex cp)) (format "%s-%03d" p (inc (- cp s)))))
          (format "U+%04X: rule %s does not spell its name" cp p)))

(def listed (remove (fn [r] (or (block-form? r) (hex-form r) (tangut-form r))) named))
(def split-words #(str/split % #" "))
(assert (every? (fn [[_ n]] (= n (str/join " " (split-words n)))) listed) "a name with a doubled space")
(def dict (->> listed (mapcat (comp split-words second)) frequencies (sort-by (juxt (comp - val) key)) (mapv key)))
(def word-index (zipmap dict (range)))
(assert (< (count dict) 0x8000))
(assert (every? (fn [[_ n]] (<= (count (split-words n)) 15)) listed))

;; The name data, before compression:
;;   u32 word count W, u32 dictionary bytes D, u32 name count N (big-endian)
;;   D bytes: the words, each ended by a newline, most frequent first
;;   N names in code point order, each:
;;     the gap from the previous code point less one: one byte below #x80, two
;;       below #xC000 (#x80 | high bits), else #xFF and three bytes
;;     a byte: high nibble the words shared with the previous name, low nibble
;;       the words that follow
;;     each following word's index: one byte below #x80, else two (#x80 | high)
(def name-bytes
  (let [out (java.io.ByteArrayOutputStream.)
        w (fn [b] (.write out (int b)))
        u32 (fn [n] (doseq [s [24 16 8 0]] (w (bit-and (bit-shift-right n s) 0xFF))))
        dict-bytes (.getBytes (apply str (map #(str % "\n") dict)) "US-ASCII")]
    (u32 (count dict)) (u32 (count dict-bytes)) (u32 (count listed))
    (.write out dict-bytes)
    (reduce (fn [[prev pws] [cp n]]
              (let [d (- cp prev 1)
                    ws (split-words n)
                    shared (min 15 (count (take-while true? (map = pws ws))))]
                (cond (< d 0x80) (w d)
                      (< d 0x3F00) (do (w (bit-or 0x80 (bit-shift-right d 8))) (w (bit-and d 0xFF)))
                      :else (do (w 0xFF) (w (bit-shift-right d 16)) (w (bit-and (bit-shift-right d 8) 0xFF)) (w (bit-and d 0xFF))))
                (w (+ (* 16 shared) (- (count ws) shared)))
                (doseq [x (drop shared ws) :let [i (word-index x)]]
                  (if (< i 0x80) (w i) (do (w (bit-or 0x80 (bit-shift-right i 8))) (w (bit-and i 0xFF)))))
                [cp ws]))
            [-1 []] listed)
    (.toByteArray out)))

;; Chez's own bytevector-compress framing (gzip), which bytevector-uncompress
;; reads back: compressed by the Chez the build uses.
(def compressed
  (let [raw (java.io.File/createTempFile "char-names" ".bin")
        packed (java.io.File/createTempFile "char-names" ".gz")
        script (java.io.File/createTempFile "char-names" ".ss")]
    (with-open [o (java.io.FileOutputStream. raw)] (.write o ^bytes name-bytes))
    (spit script
          (str "(let* ((bv (call-with-port (open-file-input-port " (pr-str (str raw)) ") get-bytevector-all))"
               "       (z (parameterize ((compress-format 'gzip) (compress-level 'maximum)) (bytevector-compress bv))))"
               "  (call-with-port (open-file-output-port " (pr-str (str packed)) " (file-options no-fail))"
               "    (lambda (p) (put-bytevector p z))))"))
    (let [{:keys [exit err]} (sh/sh (or (System/getenv "CHEZ") "scheme") "--script" (str script))]
      (assert (zero? exit) err))
    (let [bs (java.nio.file.Files/readAllBytes (.toPath packed))]
      (map #(bit-and % 0xFF) bs))))

;; [start end name] over the blocks of every defined code point
(def blocks
  (->> cps
       (keep (fn [cp] (when-let [b (block-name cp)] [cp b])))
       (reduce (fn [acc [cp b]]
                 (let [[s e b0 :as l] (peek acc)]
                   (if (and l (= cp (inc e)) (= b b0)) (conj (pop acc) [s cp b]) (conj acc [cp cp b]))))
               [])))
;; the block rule needs a block for every defined code point
(assert (every? (fn [cp] (or (= 0 (Character/getType (int cp))) (block-name cp))) cps))

;; ---- write -----------------------------------------------------------------------
(defn splice! [file mark body]
  (let [begin (str ";; BEGIN GENERATED " mark)
        end (str ";; END GENERATED " mark)
        src (slurp file)
        a (str/index-of src begin)
        b (str/index-of src end)]
    (assert (and a b) (str "markers not found in " file))
    (spit file (str (subs src 0 a)
                    begin " (tools/gen-char-unicode.clj, JDK " jdk ") — do not edit.\n"
                    body end
                    (subs src (+ b (count end)))))))

(splice! "host/chez/java/char-props.ss" "char-props"
         (str ";; getDirectionality runs: 3-byte start, the value plus one (0 for -1)\n"
              (bytes-literal "char-directionality-runs" (run-bytes dir-runs 1 inc))
              ";; property runs: 3-byte start, 2-byte flags (char-props.ss char-prop-bit)\n"
              (bytes-literal "char-flag-runs" (run-bytes flag-runs 2 identity))))
(splice! "host/chez/java/char-names.ss" "char-names"
         (str ";; the name data (see tools/gen-char-unicode.clj), bytevector-compress'd\n"
              (bytes-literal "char-names-packed" compressed)
              ";; names spelled from the code point: (start end prefix kind)\n"
              "(define char-name-rules '(\n"
              (str/join "\n" (map (fn [[s e p k]] (str "  (" s " " e " " (pr-str p) " " k ")")) rules))
              "))\n"
              ";; the Unicode block of each defined code point: (start end name)\n"
              "(define char-name-blocks '#(\n"
              (str/join "\n" (map (fn [[s e b]] (str "  (" s " " e " " (pr-str b) ")")) blocks))
              "))\n"))
(println (count dir-runs) "directionality runs," (count flag-runs) "property runs,"
         (count listed) "names (" (count name-bytes) "bytes," (count compressed) "compressed),"
         (count rules) "rules," (count blocks) "blocks")
(shutdown-agents)
