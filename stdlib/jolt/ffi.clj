(ns jolt.ffi
  "Foreign-function interface for jolt libraries. A library loads a shared object
  and declares typed foreign functions, then exposes a Clojure API over them — no
  jolt built-in required.

      (require '[jolt.ffi :as ffi])
      (ffi/load-library {:darwin \"libsqlite3.0.dylib\" :linux \"libsqlite3.so.0\"})
      (ffi/defcfn sqlite3-open \"sqlite3_open\" [:string :pointer] :int)
      (with-open [arena (ffi/confined-arena)]
        (let [pp (ffi/alloc arena :pointer)]
          (sqlite3-open \"x.db\" pp)
          (ffi/read pp :pointer)))

  Every allocation belongs to an ARENA, which owns its lifetime, or to the
  caller, who frees it by hand. See \"arenas\" below.

  Types (keywords): :int :uint :long :ulong :int64 :uint64 :size_t :ssize_t
  :iptr :uptr :double :float :pointer :string :bool :void :uint8/:u8/:byte
  :char, plus exact scalar widths :int8/:i8, :int16/:short, :uint16/:ushort,
  :int32, :uint32.
  Exact widths use native byte order for both memory and signatures. Signed and
  unsigned names at one width expose the same stored bits; wire byte order stays
  an explicit codec or htons/ntohs concern.

  :bool is a ONE-BYTE C boolean (C99 _Bool), true or false in jolt. jolt
  truthiness decides the byte on the way out, so nil and false send 0 and every
  other value sends 1 — a C predicate answers true/false rather than the truthy
  number 0.

  A NUMBER in a :bool position throws IllegalArgumentException. 0 is truthy in
  jolt, so C's habit of 0 for false would send true:

    (set-enabled 0)            ; throws, where it would have sent true
    (set-enabled (if on? 1 0)) ; throws; pass on? itself, or (boolean on?)

  The same goes for a :bool written with write or into a layout field, and for
  a foreign-callable whose fn returns a number for a :bool result. On the way
  back a :bool is true or false, never 1 or 0, so test it with `if` rather
  than (= 1 ...).

  :string carries NULL as nil in both directions: nil as an argument reaches C
  as a null char*, which is how APIs like setlocale spell \"query instead of
  set\", and a function returning NULL reads as nil. ffi/null stays the
  :pointer spelling of NULL and is unchanged. A foreign-callable gets the same
  translation with the directions swapped, since C is the caller there: a null
  char* C passes in arrives as nil, and returning nil hands C a null char*.

  nil is the only spelling of NULL a :string position accepts. false is
  rejected rather than sent, though Chez's own `string` type would take it as
  NULL: a boolean arriving in a :string position is a mistake — a `when` that
  did not fire, a predicate result — and silently sending it would land on the
  one value C reads as \"absent\". (A boolean belongs in a :bool position, where
  it means what it says.) Every other non-string is rejected too, which the
  other foreign types already did on their own.

  A :string argument is copied, as UTF-8 with its NUL, into memory the
  collector does not move, and the copy stays alive until C returns. So a C
  function that calls back into jolt before it is done with the text (a GTK
  signal emitted ahead of the copy, a bsearch comparator) still reads what it
  was given, even when the callback collects. The copy is gone once the call
  returns, so C must not keep the pointer: pass a :pointer from string->ptr,
  or an arena-owned string, when it does.

  A struct passed or returned by value uses the same literal descriptor as
  layout, wrapped in [:by-value descriptor]. An argument value is a non-null
  caller-owned pointer to the struct bytes. An aggregate-returning callable takes
  a non-null caller-owned destination pointer as its first Jolt argument, writes
  the C return there, and returns that pointer. A callback (foreign-callable,
  callback, export!) takes the same descriptors with the roles swapped: see
  foreign-callable. A fixed aggregate may precede the variadic marker, but
  aggregate variadic arguments and aggregate-return-plus-varargs are rejected.

  (stack-args-correct?) says whether this Chez puts arguments past the
  argument registers where C reads them. Chez 10.4.1 gets some wrong once the
  registers are used up (cisco/ChezScheme#1091). On arm64 macOS it packs a
  struct of 16 bytes or less like a scalar unless it is all floats or all
  doubles, and on any arm64 it can't compile a struct over 16 bytes there. On
  x86_64 a struct of 3, 5, 6, 7, 11, 13, 14 or 15 bytes overwrites the start
  of the argument after it. jolt's release binaries carry a patched Chez, but a
  jolt built over an unpatched Chez runs without the patch and looks the same. The answer is true or
  false, probed once per process, or nil where jolt can't tell (another
  machine, a pb build, or a binary without the compiler). A library that passes
  structs by value can refuse a signature only where it would be misplaced:

      (when (false? (ffi/stack-args-correct?))
        (refuse-stack-struct-signatures!))

  LAYOUTS. (layout [:struct [[field type] ...]]) compiles a literal descriptor
  to ABI layout data. Fields may use [:array element-type positive-count];
  arrays may hold fixed-size scalars, nested structs or unions, or other fixed
  arrays. read and write take a compiled layout where they take a type: a struct
  reads as a MAP of its fields and writes from one, an array reads as a VECTOR
  and writes from any sequence of the declared length. field-offset, read-field
  and write-field reach one member by path, and integer components address array
  elements: [:params 3], [:events 1 :frame], [:matrix 1 2]. `place` resolves one
  such path ONCE into a value read and write accept where they take a type, for
  a member read in a loop.

  UNIONS. [:union [[field type] ...]] anywhere a nested struct goes. A union is
  as large as its largest member and aligned to its strictest, so a struct that
  holds one gets the offsets the compiler gives it:

      (def curl-msg
        (layout [:struct [[:msg :int]
                          [:easy :pointer]
                          [:data [:union [[:whatever :pointer] [:result :int]]]]]]))

  A union carries no tag of its own — in C the program knows which member is
  live, from a sibling field (CURLMsg) or from what it stored (epoll_data_t). So
  `read` answers a union as a POINTER to its bytes and the caller reads the
  member that applies, either through a `place` at its path or with a type of its
  own, every member starting at offset 0:

      (def msg-kind (place curl-msg :msg))
      (def msg-result (place curl-msg [:data :result]))
      (when (= (read p msg-kind) CURLMSG_DONE) (read p msg-result))

  That pointer carries no RECORDED size (see `size`): reinterpret it where copy
  or clone needs one. `write` names the member, as a pair —
  (write p curl-msg {:msg 1 :easy ffi/null :data [:result 0]}) — since the members
  overlap and writing them all would leave only the last. A union is not passed
  BY VALUE in a signature, alone or inside a struct: which member is live is the
  program's knowledge rather than the type's, and the register classification
  differs by which one it is. Declare :pointer and read the member from memory.

  TWO LIBRARIES, ONE COPY. A declared :jolt/native is dlopen'd RTLD_LOCAL, so
  its symbols reach its own defcfns and nobody else's. That is fine for a
  dependent library linked against the SHARED base — it resolves the base's
  symbols through its own handle and there is one copy of the base's globals.
  It is not fine for one linked against the base's STATIC archive: that library
  carries its own copy, so writes through one never appear in the other, and
  nothing raises. raygui built against libraylib.a is the case that named this
  — every control reads a mouse that never moves. With JOLT_WARNINGS=1 jolt
  reports a duplicate native symbol on stderr the first time such a symbol is
  bound, and defining-libraries answers which libraries supply distinct definitions. The
  fix is always to rebuild the dependent against the shared base library.

  ARENAS. An arena is a group of allocations with one lifetime: allocate into
  it, and closing it releases every block, callback and registered cleanup at
  once. Four kinds, differing only in who may use them and who closes them:

      (with-open [a (ffi/confined-arena)]     ; one thread, closed here
        ...)
      (with-open [a (ffi/shared-arena)]       ; any thread, closed here
        ...)
      (ffi/global-arena)                      ; the process; cannot be closed
      (ffi/auto-arena)                        ; released once unreachable

  A confined arena is the one to reach for inside a function: it is cheapest to
  reason about, and using it from another thread raises rather than corrupting
  memory. A shared arena is for memory that outlives the call and is released
  elsewhere. An automatic arena is released when the collector reclaims the
  arena itself, which is what a callback C may invoke from a thread jolt did not
  start needs; jolt drains reclaimed automatic arenas when arenas are next
  created or allocated in, and drain-auto-arenas! forces it.

  alloc takes a byte count, a type keyword, or a compiled layout, and the memory
  is ZEROED — a struct a caller only partly fills is the ordinary case, and
  malloc's leftovers in the rest of it are a C-visible bug that reproduces only
  under load. An integer byte count aligns to 16; a type or layout aligns
  naturally; a third argument overrides. string->ptr, clone, reinterpret,
  segment, slice and callback all take an arena in the same first position, and
  free forgets the size it recorded. reinterpret also takes babashka.ffi's
  order, (reinterpret p byte-count arena cleanup?), since a pointer and an arena
  cannot be mistaken for each other.

      (with-open [a (ffi/shared-arena)]
        (let [buf (ffi/alloc a 4096)
              name (ffi/string->ptr a \"config.toml\")
              on-event (ffi/callback a handle-event [:pointer :int] :void)]
          ...))                              ; all three released here

  (ffi/alloc n) with no arena is still the caller-owned form: it answers a
  pointer nobody tracks, freed with ffi/free. The scoped helpers below
  (with-alloc, with-out, with-layout, with-c-string, with-c-string-array) are
  that form with the free attached to a lexical scope, and remain the lightest
  way to hold one allocation across one call.

  CAUTION: do not close an arena while C still holds one of its pointers. C can
  read released memory, and nothing raises.

  The memory/library primitives (read/write/sizeof/load-library/ptr->string/
  string->ptr/null/null?) are host-provided, as are the buffer moves:
  read-bytes decodes UTF-8 and write-bytes encodes it, read-array/write-array
  move raw octets to and from a byte-array, and read-into! fills a slice of an
  EXISTING array — so a caller reading a stream whose length it already knows
  fills one buffer instead of regrowing an accumulator per chunk. All of them
  move the block in one copy, not a byte at a time.

  with-byte-array-pointer does not copy. `(with-byte-array-pointer arr f)` lends
  the whole array; `(with-byte-array-pointer arr off len f)` lends one validated
  range. Each calls the synchronous callback with its interior pointer and
  validated length. The pointer is valid only for that callback's dynamic
  extent: native code must not retain it, and the callback must not park, yield,
  or hand it to asynchronous work. A nonblocking I/O loop releases the scope
  before waiting for readiness and acquires a fresh pointer before retrying.
  The backing stays stable across allocation and collection inside a bounded
  callback, and every normal, exceptional or nonlocal exit unlocks it. The scope
  is a counted runtime lock, so fiber preemption is deferred and an explicit
  park is rejected before the scheduler commits it. Resuming a callback after a
  different nonlocal exit raises IllegalStateException before its code can
  observe the retired address.

  write-bytes takes a byte-array too, and then writes its octets exactly rather
  than encoding anything — the same block move write-array makes. Its `str`
  coercion below is for VALUES, and a byte-array is not one: rendering it would
  write the characters of \"#object[[B]\" and lose the bytes with nothing raised
  at any layer. read-bytes has no such case, since decoding is the whole of what
  it does; read-array is the half that reads data back unharmed.

  Those four COPY. byte-buffer does not: it answers a direct
  java.nio.ByteBuffer sharing the pointer's bytes, so a decoder that speaks
  ByteBuffer reads foreign memory in place and a put through the buffer is a
  write to the pointer. It keeps nothing alive — using one after the memory is
  released reads freed memory.

  string->ptr and ptr->string round-trip nil: nil answers NULL and allocates
  nothing, NULL reads back as nil, and \"\" still allocates its NUL byte and
  still reads back as \"\" — so an absent string stays distinguishable from a
  present empty one. Every other value keeps going through the `str` coercion,
  since with-c-string copies a VALUE. NULL is safe to free, so the scoped
  helpers need no special case for it.

  Where NULL is not available to mean it, a nil is rejected instead of rendered
  as \"\": a nil foreign type (read/write/sizeof), a nil name to loaded?, and a
  nil value to write-bytes, whose destination is the caller's own buffer so
  there is no pointer that could carry absence. (load-library nil) keeps its
  documented meaning — no name at all, the process's own symbols — which is an
  answer rather than a missing one.

      (let [buf (ffi/alloc 65536)
            frame (byte-array total)]
        (loop [off 0]
          (when (< off total)
            (let [n (recv fd buf 65536 0)]
              (ffi/read-into! buf :byte frame 0 off n)   ; no per-chunk array
              (recur (+ off n))))))

  foreign-fn lowers a compile-time-typed signature to a real Chez
  foreign-procedure (cfn is the same macro under babashka.ffi's name). Its
  optional trailing map accepts :blocking and :capture-native-error literal
  Booleans; capture returns [native-result error-code] atomically and requires
  a non-void scalar result. foreign-callable is the inverse — it wraps a jolt fn
  as a C-callable function pointer so C can call back into jolt (e.g. GTK signal
  handlers); free-callable releases it, and `callback` is the arena-owned form
  that needs no explicit release. pointer-fn calls the other way through a
  pointer: given a signature it answers a fn that takes a C function pointer
  first, for a function a library exposes only as a struct's callback slot.

  BABASHKA.FFI COMPATIBILITY. This namespace is a name-for-name, semantics-for-
  semantics match of babashka.ffi wherever one substrate can match the other, so
  a shim in either direction is a namespace alias plus a short list of gaps.
  Matching: the arena constructors and every arena-taking function, alloc/free,
  read/write (INCLUDING the argument order — the offset is last), sizeof,
  alignof, place, copy, clone, size, address, segment, slice, reinterpret,
  pointer?, null, null?, ptr->string, string->ptr, read-array, write-array,
  find-symbol (with or without a library), load-library, load-system-library,
  cfn, defcfn, callback, byte-buffer, with-open, both forms of the :& variadic
  marker, [:union ...] layouts, and the type keywords with :bool included.

  Where the two differ, they differ because the substrate does:

    - A jolt pointer is a raw ADDRESS (an integer), not a sized MemorySegment.
      So read and write do not bounds-check, and a zero-size pointer is not a
      thing jolt can refuse. size answers the size jolt was TOLD — by an arena
      allocation, segment or reinterpret — and 0 for everything else, so copy
      and clone still work without an explicit count on memory jolt handed out.
      pointer? answers true for any non-negative integer, because that is all a
      pointer is here.
    - cfn/foreign-fn is a MACRO: Chez's foreign-procedure needs its types at
      compile time. Computed argtypes are not available, a function-pointer
      target goes through pointer-fn (the pointer is its call's first
      argument), and the library-scoped 4-argument cfn raises rather than
      silently searching everything — jolt already resolves a declared native's
      symbols through its own handle (see TWO LIBRARIES above).
    - `callback` is likewise a macro, and takes jolt's :collect-safe option.
    - A bare :& costs a compile on the first call of each distinct tail shape.
      Both of babashka.ffi's variadic forms work — the declared tail
      [:int :int :& :int], and the bare [:string :int :&] whose tail each call
      infers from its values. What differs is what a NEW SHAPE costs: a Chez
      foreign-procedure has its types fixed when it is COMPILED, so the first
      call of each shape compiles one (about 0.8ms) and caches it. Steady-state
      cost is about +13ns a call over a declared tail. See VARIADIC below.
    - A layout is COMPILED by the `layout` macro and read and write take that
      compiled value, where babashka.ffi takes the literal [:struct ...]
      descriptor at each call. Chez builds the ABI layout with an ftype, at
      compile time, which is also why the descriptor must be a literal —
      (layout d) on a runtime value has nothing to compile. The same holds for
      the [:union ...] descriptor, which is otherwise babashka.ffi's.
    - read-array and write-array copy every scalar width as a block move, into
      a jolt array of that width or out of one, and read-into! takes a type to
      fill an existing typed array the same way. The typed read-into! and
      write-array's index-and-count form keep babashka.ffi's argument order:
      position four is a byte offset into the pointer, and an index into the
      array and a count trail it. write-array answers the element count where
      babashka.ffi answers nil. The byte forms (read-array p n) and
      (write-array p arr) are jolt's own; a count or a byte-array where
      babashka.ffi has the type keyword tells them apart.
    - babashka.ffi removed read-bytes and write-bytes in favour of read-array
      and write-array. jolt keeps both under its own meaning: they decode and
      encode UTF-8 strings rather than copy raw octets.
    - babashka.ffi removed (alloc n), free and (string->ptr s) to leave one
      ownership model, the arena. jolt keeps them, for the scoped helpers and
      for code written before arenas.
    - jolt adds: (alloc n) with no arena, the with-* scoped helpers, arena?,
      arena-open?, close-arena, drain-auto-arenas!, layout-size,
      layout-alignment, field-offset, read-field, write-field, :varargs (a
      second spelling of :&),
      :blocking, :capture-native-error, errno, export!, foreign-callable,
      free-callable, loaded?, defining-libraries, on-gc-stall, read-bytes,
      write-bytes, read-into!, and the exact-width type aliases.

  VARIADIC. :& marks the fixed/variadic boundary of a C function that takes an
  ellipsis, as it does in babashka.ffi; :varargs is jolt's older spelling of the
  same marker. It has two forms.

  DECLARE THE TAIL and the binding is one compiled call, exactly as a fixed
  signature is:

      (defcfn c-fcntl \"fcntl\" [:int :int :& :int] :int)

  LEAVE IT BARE and the binding serves every tail shape, each call reading its
  own tail off the values it is given — the more useful half for the libc
  functions the marker exists for, where the caller's arity varies:

      (defcfn c-open \"open\" [:string :int :&] :int)
      (c-open path O_RDONLY)          ; empty tail
      (c-open path flags 0644)        ; one-int tail, same binding

  Three carriers decide the tail, as in babashka.ffi: an integer, pointer,
  boolean or nil travels as a 64-bit integer; a floating-point number or ratio as
  a double; a string as a NUL-terminated C string. Anything else raises at the
  call rather than reaching C as whatever it happens to be.

  A bare marker costs a compile on the FIRST call of each distinct shape — a
  foreign-procedure's types are fixed when it is compiled, so a shape jolt has
  not seen has to be built — and a cache lookup on every call after. Measured
  end to end against a do-nothing C variadic, where a fixed binding is 20ns and
  a declared tail 20.4ns: 26.5ns with no tail, 34ns with one value, 41.5ns with
  two, and about 0.8ms once per shape. So roughly +13ns and 1.6x a declared
  tail. Declare the tail where it is always the same; leave it bare where it is
  not.

  C's default argument promotions apply to a declared tail too: pass values
  narrower than int as :int and float as :double, which includes :bool, since
  _Bool promotes to int in a variadic call. Neither form combines with :blocking
  (a varargs convention and __collect_safe cannot both be emitted), and the bare
  form additionally takes no by-value aggregate — its tail is compiled at the
  call, where an ftype the binding declared is not available."
  (:refer-clojure :exclude [with-open read]))

;; The primitives this namespace is built over are the host's, reached by their
;; reserved __ names: alloc, read, write, sizeof, string->ptr, copy, read-array,
;; write-array, read-into!, read-bytes and write-bytes are all DEFINED here, over
;; the host functions of the same name, so each needs a name its own definition
;; has not taken.
;;
;; They are called rather than captured into locals. A jolt host with no FFI
;; layer has none of them, and a top-level capture would then fail to LOAD this
;; namespace instead of failing at the first foreign call — the difference
;; between a host that cannot call C and a host that cannot read a jolt program.
;; Inside a function body the reference resolves when it runs.

;; -- docs for the host's public vars ------------------------------------------
;; The host defines these without metadata, so `doc` and editors would show
;; nothing. A host without the FFI layer has none of them and skips the entry.
;; The lookup is jolt.host/find-var: clojure.core/find-var is a tree-shake bail
;; ref, and this runs at load, so it would keep the compiler in every ffi app.
(doseq [[sym arglists doc]
        [['null nil
          "The NULL pointer, the number 0. It's a value rather than a function:
  pass ffi/null where C expects NULL."]
         ['null? '([p])
          "True when p is the NULL pointer, a number equal to 0. Anything else,
  nil included, answers false."]
         ['ptr->string '([p] [p limit])
          "Read the NUL-terminated UTF-8 C string at pointer p into a string.
  NULL answers nil, so it round-trips nil with string->ptr.

  Without limit the scan runs to the first NUL wherever it is, so a buffer
  with none is read past its end. With limit at most that many bytes are
  read, and ex-info is raised when none of them is NUL."]
         ['load-library '([] [spec])
          "Load a shared library so bindings resolve their C symbols in it.
  spec is a name the OS loader resolves (\"libz.so.1\"), a path, a sequence
  of candidates tried in order, or a per-OS map {:darwin ... :linux ...
  :windows ...} (:mac is accepted for :darwin) whose entry for this platform
  is one of those.

  Answers {:path candidate}, naming the candidate that loaded, and raises
  ex-info with :candidates when none does. The library is opened RTLD_LOCAL:
  its symbols reach jolt's own bindings ahead of the global namespace and
  never enter it. On Windows it loads into the process namespace.

  With no argument, or nil, nothing is loaded and the answer is nil, since
  the process's own symbols (libc) already resolve."]
         ['load-system-library '([name])
          "Load a library by its bare name, trying the platform's usual
  spellings from system-library-candidates in order: (load-system-library
  \"z\") tries libz.dylib and z.dylib on macOS, libz.so and its versioned
  sonames on Linux. Answers and raises as load-library does."]
         ['system-library-candidates '([name])
          "The file names load-system-library tries for the bare library name,
  in order, as a seq. On Linux they include the versioned sonames found on
  the search path, and on Windows the versioned DLLs."]
         ['loaded? '([name])
          "True when the library name loads, false when it doesn't. It loads the
  library to find out, and a library that loads stays loaded, registered as
  load-library would register it. A nil name raises."]
         ['load-native '([path])
          "Open the shared library at path as a declared :jolt/native is opened,
  RTLD_LOCAL with its handle registered for symbol resolution. Answers the
  handle, true when path is already loaded (and on Windows), or false when it
  doesn't load. load-library raises where this answers false."]
         ['load-failure-note '([candidates])
          "For library file names that didn't load, one sentence for each that
  exists on disk but failed to load, joined with \"; \", or nil when every
  candidate is simply absent. A missing-library report appends it, so a file
  that's there but broken isn't reported as not found."]
         ['find-symbol '([sym] [lib sym])
          "The address of the C symbol sym, or nil when nothing defines it. The
  declared native libraries are searched first, in declaration order, and
  then the process's own symbols, so the answer is where a binding of that
  name would go.

  With lib, a map load-library answered, only that library and its
  dependencies are searched, and a nil lib searches everything. A
  library-scoped search raises on Windows, where jolt holds no handle."]
         ['dlsym-native '([sym])
          "The address of sym in the declared native libraries loaded so far,
  searched in declaration order, or false when none resolves it. A lookup
  through a library's handle also reaches what that library links against,
  so once one is loaded a libc name can answer too. With none loaded the
  process's own symbols aren't searched. find-symbol searches both."]
         ['defining-libraries '([sym])
          "A vector with one entry for each distinct definition (address) of
  the C symbol sym among the declared native libraries, in declaration
  order. Each entry is the path of the first library whose handle resolves
  that definition, which can be one that only links against the library
  defining it. One entry is the normal answer, however many libraries use
  the symbol. Two mean two copies of its code, usually a library linked
  against another's static archive, and are worth checking for when a
  native call answers something impossible and nothing raises."]
         ['free-callable '([ptr])
          "Release a callback that foreign-callable made, so it can be
  collected. C must not call ptr after this. A pointer that isn't a live
  callback, one already freed included, is ignored. Answers nil. A
  `callback` is released by its arena instead."]
         ['register-export '([name addr])
          "Publish the C-callable address addr under the string name, for an
  embedder of a `jolt build --library` binary to look up with
  jolt_lookup(name). export! expands to this. Registering a name again
  replaces the address. Answers addr."]
         ['stack-args-correct? '([])
          "Whether this Chez puts foreign-call arguments past the argument
  registers where C reads them: true, false, or nil when this build can't
  tell (an unrecognised architecture, a pb build, a binary without the
  compiler). A Chez 10.4.1 without jolt's patches answers false, and then a
  call with more arguments than registers can pass the wrong values. The
  probe runs once per process."]]]
  (when-let [v (jolt.host/find-var "jolt.ffi" (name sym))]
    (alter-meta! v assoc :doc doc :arglists arglists)))

;; -- layouts ------------------------------------------------------------------

(defmacro layout
  "Compile a literal [:struct [[field type] ...]] or [:union [[field type] ...]]
  descriptor into immutable ABI layout data. Field names are unique unqualified
  keywords; fields are fixed-size scalars, nested structs or unions, or
  recursively nestable [:array type positive-count] descriptors. Chez supplies
  size, alignment, and offsets; array elements use integer path components, for
  example [:matrix 1 2]. Array metadata scales with the declared shape rather
  than the product of array dimensions.

  A union's members all start at its own offset, and it is as large as its
  largest and aligned to its strictest — see UNIONS in the namespace docstring
  for how read and write treat one."
  [descriptor]
  (list 'jolt.ffi/__layout descriptor))

(defn layout?
  "True for a value compiled by the layout macro."
  [x]
  (and (map? x) (= true (:jolt.ffi/layout x))))

(defn- checked-layout [layout]
  (when-not (layout? layout)
    (throw (ex-info "jolt.ffi: expected a compiled layout" {:layout layout})))
  layout)

(defn- checked-field-path [path]
  (let [p (if (keyword? path) [path] path)]
    (when-not (and (vector? p) (pos? (count p))
                   (keyword? (first p)) (nil? (namespace (first p)))
                   (every? #(or (and (keyword? %) (nil? (namespace %)))
                                (and (integer? %) (not (neg? %))))
                           p))
      (throw (ex-info "jolt.ffi: field path must start with an unqualified keyword and contain only unqualified keywords or non-negative array indices"
                      {:path path})))
    p))

(defn layout-size
  "The size in bytes of a compiled layout, padding included, as C's sizeof
  reports it."
  [layout]
  (:size (checked-layout layout)))

(defn layout-alignment
  "The alignment in bytes of a compiled layout, as C's _Alignof reports it."
  [layout]
  (:alignment (checked-layout layout)))

(def ^:private layout-index-marker :jolt.ffi/index)

(defn- resolve-field-path [layout path]
  (let [counts (:jolt.ffi/array-counts layout)
        strides (:jolt.ffi/array-strides layout)]
    (loop [parts path compact [] delta 0]
      (if (empty? parts)
        [compact delta]
        (let [part (first parts)]
          (if (integer? part)
            (let [count (get counts compact)
                  stride (get strides compact)]
              (when-not (and count stride (< part count))
                (throw (ex-info "jolt.ffi: unknown layout field path" {:path path})))
              (recur (rest parts)
                     (conj compact layout-index-marker)
                     (+ delta (* part stride))))
            (recur (rest parts) (conj compact part) delta)))))))

(defn field-offset
  "The byte offset of the field at path inside layout, as C's offsetof
  reports it. path is a keyword, or a vector of field keywords and array
  indices ([:origin :x], [:matrix 1 2]). An unknown path raises ex-info."
  [layout path]
  (let [layout (checked-layout layout)
        path (checked-field-path path)
        [compact delta] (resolve-field-path layout path)
        offsets (:jolt.ffi/offsets layout)]
    (when-not (contains? offsets compact)
      (throw (ex-info "jolt.ffi: unknown layout field path" {:path path})))
    (+ (get offsets compact) delta)))

(defn- field-type [layout path]
  (let [[compact _] (resolve-field-path layout path)
        types (:jolt.ffi/types layout)]
    (when-not (contains? types compact)
      (throw (ex-info "jolt.ffi: field path names a struct or array, not a scalar field"
                      {:path path})))
    (get types compact)))

;; -- pointers -----------------------------------------------------------------
;; A jolt pointer is the raw machine ADDRESS, the same representation a void*
;; argument and result use. It carries no size of its own, so `size` answers the
;; size jolt was TOLD: an arena allocation, `segment` with a size, or
;; `reinterpret` records one here, and everything else answers 0 exactly as a
;; pointer straight out of C does. That is enough for copy and clone to work
;; without a count on memory jolt handed out, which is the reason the table
;; exists; a per-access bounds check is not on offer and would cost a lookup on
;; every read.
;;
;; The record lives in the host (host/chez/java/ffi.ss), in a sharded
;; mutex-guarded table keyed by ADDRESS. Keyed by address is what forces an
;; entry to be removed when the memory goes away: an allocator hands the same
;; address out again, and a leftover entry would answer a size for a block that
;; never had one. So `free` forgets, and an arena forgets its blocks and views
;; when it closes.
;;
;; It is host state rather than an atom here because every allocation writes it.
;; A single atom holding a persistent map made each alloc rebuild a path through
;; the map under a CAS that every other allocating thread contended for; the
;; shards give writers on different addresses different locks.
;;
;; segment, slice and reinterpret all take an arena for the same reason. Without
;; one the declaration lasts for the life of the process, which is a leak in a
;; loop and, once the memory is released, a wrong answer — babashka.ffi has
;; neither problem because a MemorySegment carries its own size and there is no
;; side table to go stale.

(defn- remember-size! [pointer byte-count]
  (jolt.ffi/__remember-size! pointer byte-count))

(defn- forget-size! [pointer]
  (jolt.ffi/__forget-size! pointer)
  nil)

(defn- forget-sizes! [pointers]
  (jolt.ffi/__forget-sizes! pointers)
  nil)

(defn pointer?
  "True when x could be a pointer: a non-negative integer address. A jolt
  pointer is an address and nothing more, so this cannot tell one from any other
  address-shaped integer."
  [x]
  (and (integer? x) (not (neg? x))))

(defn address
  "The native address of pointer p, as a long. A jolt pointer already IS its
  address, so this is the identity on one — it exists so code written against
  either FFI reads the same."
  [p]
  (when-not (pointer? p)
    (throw (ex-info "jolt.ffi/address: not a pointer" {:pointer p})))
  p)

(defn size
  "The size of pointer p in bytes, as far as jolt knows it: what an arena
  allocated, or what segment/reinterpret declared. 0 for a pointer jolt was
  never told the size of, including every pointer returned by C."
  [p]
  ;; Anything that is not an address was never a key, and answered 0 when this
  ;; was a map lookup. Keep that rather than raising inside the host coercion.
  (if (pointer? p) (jolt.ffi/__size p) 0))

(defn- byte-count-of
  "The byte count a size argument denotes: an integer count, a type keyword's
  width, or a compiled layout's size.

  A non-positive count is rejected here rather than at the allocator, which
  answers \"0 is not a positive fixnum\" from inside Chez and names neither the
  argument nor the caller."
  [n]
  (cond
    (integer? n)
    (do (when-not (pos? n)
          (throw (ex-info "jolt.ffi: a byte count must be positive" {:size n})))
        n)
    (layout? n) (:size n)
    (keyword? n) (jolt.ffi/__sizeof n)
    :else (throw (ex-info "jolt.ffi: expected a byte count, a type keyword, or a compiled layout"
                          {:size n}))))

;; -- sizes --------------------------------------------------------------------

(defn sizeof
  "The size in bytes of a type keyword or of a compiled layout. A layout's size
  includes its padding."
  [t]
  (if (layout? t) (:size t) (jolt.ffi/__sizeof t)))

(defn alignof
  "The alignment in bytes of a type keyword or of a compiled layout. Every jolt
  scalar aligns naturally, so a type keyword's alignment is its width."
  [t]
  (if (layout? t) (:alignment t) (jolt.ffi/__sizeof t)))

;; -- arenas -------------------------------------------------------------------
;; An arena is a group of allocations with ONE lifetime. It is a map so that
;; with-open closes it through its :close entry, carrying an atom that holds the
;; group: the blocks to free, the callbacks to release, and the views whose
;; cleanup functions to run.
;;
;;   :blocks    [[usable raw] ...]  freed in reverse allocation order (LIFO, the
;;                                 order a caller built them in). `usable` is
;;                                 what the caller holds and `raw` what the
;;                                 allocator returned — they differ only for an
;;                                 over-aligned block, see arena-alloc below.
;;   :callables [addr ...]          released with free-callable
;;   :views     [[pointer f] ...]   memory jolt does NOT own: run f, free nothing
;;
;; The four kinds differ only in who may touch the arena and who closes it.
;; :confined records its creating thread and raises on use from another —
;; babashka.ffi's confined arena does the same, and the failure it prevents (two
;; threads freeing one list) has no error of its own, only a fault inside the
;; allocator. :shared is usable from any thread; the atom's swap! is what makes
;; that safe. :global and :auto cannot be closed by hand.

(defn arena?
  "True for a value from one of the arena constructors."
  [x]
  (and (map? x) (= true (get x :jolt.ffi/arena))))

(defn- checked-arena [a]
  (when-not (arena? a)
    (throw (ex-info "jolt.ffi: expected an arena from confined-arena, shared-arena, global-arena or auto-arena"
                    {:arena a})))
  a)

(defn arena-open?
  "True while arena a still owns its allocations. A global or automatic arena is
  always open; neither is ever closed by hand."
  [a]
  (:open? @(:jolt.ffi/state (checked-arena a))))

(defn- arena-usable! [a what]
  (let [a (checked-arena a)
        thread (:jolt.ffi/thread a)]
    (when-not (:open? @(:jolt.ffi/state a))
      (throw (ex-info (str "jolt.ffi/" what ": the arena is closed")
                      {:arena-kind (:jolt.ffi/kind a)})))
    (when (and thread (not= thread (jolt.host/thread-id)))
      (throw (ex-info (str "jolt.ffi/" what ": this arena is confined to the thread that created it")
                      {:arena-kind (:jolt.ffi/kind a)
                       :owner thread
                       :caller (jolt.host/thread-id)})))
    a))

;; Release one group: views first (their cleanup functions may still want to read
;; the memory), then callbacks, then the blocks in reverse allocation order.
;; Every step runs even if an earlier one threw — a cleanup function that raises
;; must not strand the rest of the group — and the first failure is re-thrown
;; once the group is empty.
(defn- attempt-release! [failure f value]
  (try
    (f value)
    (catch Throwable e
      (when-not @failure (vreset! failure e)))))

(def ^:private empty-group {:open? true :blocks [] :callables [] :views []})
(def ^:private closed-group (assoc empty-group :open? false))

(defn- take-group!
  "Close the arena of this state and answer what it held."
  [state exclusive?]
  ;; A confined arena has one legal owner, so its exchange is a
  ;; compare-and-set! rather than the CAS LOOP reset-vals! runs — one
  ;; mutex acquisition and no [old new] pair allocated. Not a bare
  ;; reset!: one owner thread is not one mutator, because fibers share
  ;; their carrier's thread-id and a sibling fiber can allocate into the
  ;; arena between the read and the publish, which a reset! would drop on
  ;; the floor unfreed. The state stays an atom either way: arena-open?
  ;; is public and may be observed from another thread.
  (if exclusive?
    (let [before @state]
      (if (compare-and-set! state before closed-group)
        before
        (first (reset-vals! state closed-group))))
    (first (reset-vals! state closed-group))))

(defn- release-group!
  ([state] (release-group! state false))
  ([state exclusive?]
   ;; The overwhelmingly common empty arena needs only an atomic close.
   (when-not (and (identical? @state empty-group) (compare-and-set! state empty-group closed-group))
     ;; Masked from the exchange to the last release (jolt.fibers/masked). In
     ;; between only this has the group, and a cleanup function can wait: a kill
     ;; of the fiber there would leave the rest of it to nobody.
     (jolt.host/fiber-masked
      (fn []
        (let [group (take-group! state exclusive?)]
          (when (:open? group)
            (let [views (:views group)
                  callables (:callables group)
                  blocks (:blocks group)]
              (if (and (empty? views) (empty? callables) (= 1 (count blocks)))
                ;; One ordinary allocation is the other dominant lexical-arena shape.
                ;; There is no later cleanup to preserve after a failure, so finally
                ;; can forget its size directly without failure aggregation or seq
                ;; traversal. The allocator's raw/usable distinction is retained.
                (let [[usable raw] (first blocks)]
                  (try (jolt.ffi/__free raw)
                       (finally (forget-size! usable))))
                ;; one local volatile records the first failure; pass cleanup
                ;; arguments directly instead of allocating one closure per release
                (let [failure (volatile! nil)]
                  (doseq [view views]
                    (when (second view)
                      (attempt-release! failure (second view) (first view))))
                  (doseq [addr callables]
                    (attempt-release! failure jolt.ffi/free-callable addr))
                  (doseq [block (reverse blocks)]
                    (attempt-release! failure jolt.ffi/__free (second block)))
                  (forget-sizes! (concat (map first blocks) (map first views)))
                  (when @failure (throw @failure))))))
          nil))))))

;; Draining is what makes an automatic arena's release observable: the collector
;; hands back the state atoms it has reclaimed, and each one still names the
;; blocks to free. Called where a program shows it is still using arenas — on
;; every arena creation and every allocation into an automatic one — so an
;; automatic arena is released promptly in code that keeps allocating, and not
;; until the process ends in code that has stopped. Nothing here runs on the
;; collector's own thread, so a cleanup function is called from ordinary jolt
;; code with the whole runtime available.
(defn drain-auto-arenas!
  "Release every automatic arena the collector has reclaimed since the last
  drain. Returns the number released. jolt calls this when arenas are created or
  allocated into; call it directly to force a release at a chosen point.

  When a cleanup function raises, the rest are released all the same and the
  first failure is raised after them."
  []
  (if (jolt.ffi/__auto-live?)
    ;; masked as release-group! is: the collector hands an arena back once
    (jolt.host/fiber-masked
     (fn []
       (let [reclaimed (jolt.ffi/__auto-reclaimed) failure (volatile! nil)]
         (doseq [state reclaimed] (attempt-release! failure release-group! state))
         (when @failure (throw @failure))
         (count reclaimed))))
    0))

(defn- new-arena [kind thread]
  (drain-auto-arenas!)
  (let [state (atom empty-group)
        arena {:jolt.ffi/arena true
               :jolt.ffi/kind kind
               :jolt.ffi/thread thread
               :jolt.ffi/state state
               :close (fn []
                        (when (or (= kind :global) (= kind :auto))
                          (throw (ex-info (str "jolt.ffi: a " (name kind) " arena cannot be closed")
                                          {:arena-kind kind})))
                        (when (and thread (not= thread (jolt.host/thread-id)))
                          (throw (ex-info "jolt.ffi: a confined arena closes on the thread that created it"
                                          {:owner thread :caller (jolt.host/thread-id)})))
                        (release-group! state (= kind :confined)))}]
    (when (= kind :auto) (jolt.ffi/__auto-guard! state))
    arena))

(defn confined-arena
  "An arena for ONE thread — the one calling this. Allocating in it or closing it
  from another thread raises. Create it in with-open:

      (with-open [a (ffi/confined-arena)]
        (let [pp (ffi/alloc a :pointer)] ...))

  This is the arena to reach for inside a function."
  []
  (new-arena :confined (jolt.host/thread-id)))

(defn shared-arena
  "An arena usable from any thread. Create it in with-open, or hand it to
  whatever closes it. Use it for memory that outlives the call that made it."
  []
  (new-arena :shared nil))

(def ^:private the-global-arena (atom nil))

(defn global-arena
  "The arena whose memory lives as long as the process. It cannot be closed."
  []
  (or @the-global-arena
      (do (compare-and-set! the-global-arena nil (new-arena :global nil))
          @the-global-arena)))

(defn auto-arena
  "An arena released once the collector reclaims the arena itself; it cannot be
  closed by hand. Keep it reachable for as long as C may use its pointers — the
  collector cannot see the copy of a pointer that C holds.

  This is the arena for a callback C may invoke from a thread jolt did not
  start, where no lexical scope can be the callback's lifetime. See
  drain-auto-arenas! for when the release actually happens."
  []
  (new-arena :auto nil))

(defn close-arena
  "Release every allocation, callback and registered cleanup in arena a; answers
  nil. This is what with-open calls.

  A second close releases nothing and is not an error. The group is swapped out
  of the arena in one step, so nothing can be freed twice however many times
  this is called — and making the second call raise would turn the legitimate
  early release inside a with-open body into an exception thrown from the
  `finally`, which replaces whatever the body was actually reporting. Closing a
  confined arena from another thread still raises, and so does closing a global
  or automatic arena at all: those are wrong, not redundant."
  [a]
  ((:close (checked-arena a)))
  nil)

;; Attaching to the group and the arena still being OPEN are one step. A shared
;; arena can be closed by another thread between arena-usable!'s check and this,
;; and a conj onto state that close has already reset attaches the value to a
;; group nothing will ever release — a leak with no error to report it. The swap
;; adds only while :open? holds; when it did not, the caller undoes whatever it
;; had already allocated and the call raises rather than returning a pointer the
;; arena is not going to free.
;; The CAS-loop attach, and the only place that allocates the update closure —
;; the confined path below builds no closure at all, and calls this only on the
;; rare loss.
(defn- arena-swap-add! [state key value]
  (first (swap-vals! state (fn [m] (if (:open? m) (assoc m key (conj (get m key) value)) m)))))

(defn- arena-add!
  ([a key value] (arena-add! a key value nil))
  ([a key value on-lost]
   (let [state (:jolt.ffi/state a)
         before (if (= :confined (:jolt.ffi/kind a))
                  ;; arena-usable! has already established the confined owner.
                  ;; Re-read here because native allocation may re-enter user
                  ;; code and close the arena before attachment.
                  (let [before @state]
                    (if (and (:open? before)
                             (not (compare-and-set! state before (assoc before key (conj (get before key) value)))))
                      ;; The publish is a compare-and-set!, not a reset!, because
                      ;; "one owner THREAD" is not "one mutator": fibers share
                      ;; their carrier's thread-id (jolt.host/thread-id is
                      ;; get-thread-id), so two fibers on one carrier both pass
                      ;; the owner check, and preemption is polled at procedure
                      ;; entries. A blind read-modify-write between them loses
                      ;; allocations, or re-opens an arena a sibling has closed
                      ;; and freed. The CAS is the same one mutex acquisition the
                      ;; reset! was; only the rare loss pays the loop.
                      (arena-swap-add! state key value)
                      before))
                  (arena-swap-add! state key value))]
     (when-not (:open? before)
       (when on-lost (on-lost))
       (throw (ex-info "jolt.ffi: the arena closed while this allocation was in flight"
                       {:arena-kind (:jolt.ffi/kind a)})))
     value)))

;; -- allocation ---------------------------------------------------------------

(defn- align-of-spec
  "The alignment an allocation size argument asks for. A type or a layout aligns
  naturally; a bare byte count aligns to 16, which is what the allocator gives
  anyway and what babashka.ffi documents for the same form."
  [n]
  (cond
    (integer? n) 16
    (layout? n) (:alignment n)
    (keyword? n) (jolt.ffi/__sizeof n)
    :else (throw (ex-info "jolt.ffi: expected a byte count, a type keyword, or a compiled layout"
                          {:size n}))))

;; An alignment is a positive power of two, as it is for babashka.ffi's alloc and
;; for the C allocators underneath both. Anything else is checked here because
;; neither of the two paths below would report it: an alignment at or under the
;; allocator's own is not used at all, so a nonsense value would be silently
;; ignored, and above it the rounding would divide by whatever was passed — 0
;; faulting inside `rem`, 24 answering a multiple of 24 that is not an alignment.
(defn- checked-alignment [alignment]
  (when-not (and (integer? alignment) (pos? alignment)
                 (zero? (bit-and alignment (dec alignment))))
    (throw (ex-info "jolt.ffi: an alignment must be a positive power of two"
                    {:alignment alignment})))
  alignment)

;; An over-aligned block (alignment above the allocator's own 16) is allocated
;; align-1 bytes longer and rounded up inside itself, so the pointer the caller
;; holds is not the pointer that gets freed. That is the whole reason a block is
;; recorded as a [usable raw] pair.
;;
;; Whatever an arena is to own is made and added to it in one masked step
;; (jolt.fibers/masked), here and in string->ptr and callback: a fiber killed
;; between the two would leave it to nobody.
(defn- arena-alloc [a byte-count alignment]
  (jolt.host/fiber-masked
   (fn []
     (let [over? (> alignment 16)
           raw (jolt.ffi/__calloc (if over? (+ byte-count alignment -1) byte-count))
           remainder (if over? (rem raw alignment) 0)
           usable (if (zero? remainder) raw (+ raw (- alignment remainder)))]
       (arena-add! a :blocks [usable raw] (fn [] (jolt.ffi/__free raw)))
       (remember-size! usable byte-count)))))

(defn alloc
  "Allocate ZEROED native memory and answer its pointer. `n` is a byte count, a
  type keyword, or a compiled layout.

      (alloc arena n)            ; owned by the arena, released when it closes
      (alloc arena n alignment)  ; the same, with the alignment spelled out
      (alloc n)                  ; owned by the CALLER, released with ffi/free

  A type or a layout aligns naturally, a byte count aligns to 16, and a third
  argument overrides. An alignment above the allocator's own is honoured by
  rounding up inside a larger block.

  Use a confined arena inside one function; use a shared arena for memory that
  outlives the call and is released elsewhere. The arena-less form is the one to
  reach for when the allocation lives exactly as long as one lexical scope —
  with-alloc, with-out and with-layout are that form with the free attached.

  If C allocates the memory, bind its allocator with defcfn and release the
  result with the matching C deallocator; reinterpret gives that pointer a size
  and, with an arena, a scope for its deallocator.

  CAUTION: do not close the arena while C still uses its memory. C can read
  released memory, and nothing raises."
  ([n] (jolt.ffi/__calloc (byte-count-of n)))
  ([arena n] (alloc arena n (align-of-spec n)))
  ([arena n alignment]
   (let [arena (arena-usable! arena "alloc")]
     (when (= :auto (:jolt.ffi/kind arena)) (drain-auto-arenas!))
     (arena-alloc arena (byte-count-of n) (checked-alignment alignment)))))

(defn string->ptr
  "Copy s to a NUL-terminated UTF-8 C string and answer its pointer. With an
  arena, the arena owns it; without one, the caller frees it.

  nil answers NULL and allocates nothing, which is how an optional C string
  argument is passed and what round-trips against ptr->string. A BYTE-ARRAY
  copies its own octets, byte for byte, then the NUL, as write-bytes does; a C
  API that reads it as a string stops at the first 0x00 it holds. Every other
  value goes through the `str` coercion, because this copies a VALUE."
  ([s] (jolt.ffi/__string->ptr s))
  ([arena s]
   (let [arena (arena-usable! arena "string->ptr")]
     (jolt.host/fiber-masked
      (fn []
        (let [p (jolt.ffi/__string->ptr s)]
          (if (jolt.ffi/null? p)
            p                                   ; nil: nothing was allocated
            (do (arena-add! arena :blocks [p p] (fn [] (jolt.ffi/__free p)))
                (remember-size! p (+ 1 (jolt.ffi/__utf8-length s)))))))))))

(defn free
  "Release a caller-owned block from `alloc` and answer nil, and forget the size
  jolt recorded for that pointer.

  Forgetting is not bookkeeping: the size table is keyed by address, an
  allocator hands the same address out again, and a leftover entry would answer
  a size for a block that never had one — which copy and clone would then use as
  a byte count. Arena memory is released by closing the arena, not by this."
  [p]
  (forget-size! p)
  (jolt.ffi/__free p)
  nil)

(defn copy
  "Copy bytes from pointer src to pointer dst; answers nil. Without n, copies
  src's known size (see `size`), and dst must be at least that large.

  The regions may overlap: the copy behaves as memmove. To copy into the middle
  of dst, slice it first — (copy src (slice dst 16) n)."
  ([src dst]
   (let [n (size src)]
     (when (zero? n)
       (throw (ex-info "jolt.ffi/copy: the source has no known size — pass a byte count, or declare one with reinterpret"
                       {:source src})))
     (jolt.ffi/__copy src dst n)))
  ([src dst n] (jolt.ffi/__copy src dst n)))

(defn clone
  "Allocate a copy of pointer src in arena and answer the new pointer. Without n
  the size comes from src's known size (see `size`), so a pointer straight out of
  C needs either an explicit count or a reinterpret first."
  ([arena src]
   (let [n (size src)]
     (when (zero? n)
       (throw (ex-info "jolt.ffi/clone: the source has no known size — pass a byte count, or declare one with reinterpret"
                       {:source src})))
     (clone arena src n)))
  ([arena src n]
   (let [dst (alloc arena n)]
     (jolt.ffi/__copy src dst n)
     dst)))

(defn segment
  "A pointer to addr. With a byte count, records that size so `size`, copy and
  clone can use it. With an arena first, the arena forgets the size when it
  closes; without one the declaration lasts for the life of the process.

  CAUTION: keep addr before size. Transposed, the size becomes the address and
  the first read can stop the process."
  ([addr] addr)
  ([addr byte-count]
   (when (arena? addr)
     (throw (ex-info "jolt.ffi/segment: the arena comes first — (segment arena addr byte-count)"
                     {:arena addr})))
   (remember-size! addr (byte-count-of byte-count)))
  ([arena addr byte-count]
   (let [arena (arena-usable! arena "segment")]
     (arena-add! arena :views [addr nil])
     (remember-size! addr (byte-count-of byte-count)))))

(defn slice
  "A pointer `offset` bytes into p. With a length — a byte count, a type
  keyword, or a compiled layout — the slice's size is recorded, so walking an
  array of structs takes the layout itself:

      (with-open [a (ffi/confined-arena)]
        (slice a arr (* i (sizeof point)) point))

  Pass the arena when slicing in a loop. Each length recorded without one is an
  entry that lives as long as the process, on an address the caller is free to
  release — see the note above `remember-size!`.

  CAUTION: keep offset before len. Transposed, the length becomes the offset."
  ([p offset] (+ p offset))
  ([p offset len]
   (when (arena? p)
     (throw (ex-info "jolt.ffi/slice: the arena comes first — (slice arena p offset len)"
                     {:arena p})))
   (remember-size! (+ p offset) (byte-count-of len)))
  ([arena p offset len]
   (let [arena (arena-usable! arena "slice")
         q (+ p offset)]
     (arena-add! arena :views [q nil])
     (remember-size! q (byte-count-of len)))))

(defn- reinterpret-in [arena p byte-count cleanup]
  (let [arena (arena-usable! arena "reinterpret")]
    (arena-add! arena :views [p cleanup])
    (remember-size! p (byte-count-of byte-count))))

(defn reinterpret
  "Declare that pointer p addresses `byte-count` bytes, and answer p. This is how
  a pointer from C gets a size, which is what `size`, copy and clone read.

      (reinterpret p byte-count)
      (reinterpret p byte-count arena)            ; babashka.ffi's order
      (reinterpret p byte-count arena cleanup)
      (reinterpret arena p byte-count)            ; jolt's order, arena first
      (reinterpret arena p byte-count cleanup)

  Both orders are accepted: an arena and a pointer are told apart by type, so
  neither can be read as the other. With an arena, the declaration is forgotten
  when the arena closes and the arena calls the optional cleanup function with
  p — the place to hand a C library's own deallocator. Without an arena the
  declaration lasts for the life of the process, so pass one when calling this
  in a loop.

  CAUTION: give the ACTUAL size. Nothing can check it, and jolt does not
  bounds-check a read; a size larger than the allocation is a read off the end.

  CAUTION: the arena frees nothing here — the memory is C's. What it releases is
  the declaration and, through the cleanup function, whatever C wants released."
  ([p byte-count]
   (when (arena? p)
     (throw (ex-info "jolt.ffi/reinterpret: expected (reinterpret p byte-count arena) or (reinterpret arena p byte-count)"
                     {:arena p})))
   (remember-size! p (byte-count-of byte-count)))
  ([a b c] (reinterpret a b c nil))
  ([a b c cleanup]
   (if (and (not (arena? a)) (arena? c))
     (reinterpret-in c a b cleanup)                ; (reinterpret p byte-count arena cleanup)
     (reinterpret-in a b c cleanup))))

;; -- reading and writing ------------------------------------------------------

(defn place?
  "True for a value from `place`."
  [x]
  (and (map? x) (= true (:jolt.ffi/place x))))

;; The sub-descriptor a compact path names, so a place at a struct or array
;; member decodes as that shape rather than only as a scalar.
(defn- descriptor-at [layout compact]
  (loop [desc (:descriptor layout) parts (seq compact)]
    (if (nil? parts)
      desc
      (let [part (first parts)]
        (when-not (vector? desc)
          (throw (ex-info "jolt.ffi: layout field path reaches past a scalar"
                          {:path compact})))
        (if (= part layout-index-marker)
          (do (when-not (= :array (nth desc 0))
                (throw (ex-info "jolt.ffi: layout field path indexes something that is not an array"
                                {:path compact})))
              (recur (nth desc 1) (next parts)))
          (do (when-not (or (= :struct (nth desc 0)) (= :union (nth desc 0)))
                (throw (ex-info "jolt.ffi: layout field path names a member of something that is not a struct or union"
                                {:path compact})))
              (let [field (first (filter (fn [f] (= part (nth f 0))) (nth desc 1)))]
                (when-not field
                  (throw (ex-info "jolt.ffi: unknown layout field path" {:path compact})))
                (recur (nth field 1) (next parts)))))))))

(defn place
  "One member of layout t, resolved ONCE, as a value read and write take where
  they take a type. `path` is a member name or a vector of member names and array
  indices reaching into nested layouts; with no path the place is the whole
  layout.

      (def parent (place bone :parent))
      (read p parent)                        ;=> 7
      (write p parent 3)
      (read p (place outer [:msgs 1 :data :result]))

  The member decodes and encodes as its own type, the way read and write do it: a
  struct as a map, an array as a vector. Resolving the path is the work a place
  removes, so make one once and keep it, as with a defcfn binding.

  A path that names nothing raises rather than answering nil: a layout is closed,
  so a member that is not in it is a mistake in the program."
  ([t] (place t nil))
  ([t path]
   (let [layout (checked-layout t)]
     (if (or (nil? path) (and (vector? path) (zero? (count path))))
       {:jolt.ffi/place true :jolt.ffi/layout layout
        :jolt.ffi/desc (:descriptor layout)
        :jolt.ffi/compact [] :jolt.ffi/delta 0}
       (let [parts (checked-field-path path)
             resolved (resolve-field-path layout parts)
             compact (nth resolved 0)]
         (when-not (contains? (:jolt.ffi/offsets layout) compact)
           (throw (ex-info "jolt.ffi/place: unknown layout field path" {:path path})))
         {:jolt.ffi/place true :jolt.ffi/layout layout
          :jolt.ffi/desc (descriptor-at layout compact)
          :jolt.ffi/compact compact :jolt.ffi/delta (nth resolved 1)})))))

;; A scalar's address is base + the member's own offset + the array indices
;; accumulated on the way in. The offsets and strides tables are the ones
;; field-offset reads, so a layout read and a read-field of the same member
;; resolve to the same byte.
(defn- decode-desc [p layout desc compact delta base]
  (cond
    (keyword? desc)
    (jolt.ffi/__read p desc (+ base delta (get (:jolt.ffi/offsets layout) compact)))

    (= :struct (nth desc 0))
    (reduce (fn [m field]
              (assoc m (nth field 0)
                     (decode-desc p layout (nth field 1)
                                  (conj compact (nth field 0)) delta base)))
            {}
            (nth desc 1))

    ;; A union carries no tag, so there is no member `read` could know to
    ;; decode: which one is live is the program's knowledge, from a sibling
    ;; field (CURLMsg) or from what it stored (epoll_data_t). So a union reads
    ;; as a POINTER to its bytes, as it does in babashka.ffi, and the caller
    ;; reads the member that applies — with a `place` at its path, or with a
    ;; type of its own, every member starting at offset 0.
    ;;
    ;; The pointer carries no RECORDED size: a jolt pointer is a bare address
    ;; and sizes live in a process-wide table (see `size`), so recording one per
    ;; union read would add an entry per element walked over an array of
    ;; structs, none of them reclaimed. `reinterpret` it where copy or clone
    ;; needs a size.
    (= :union (nth desc 0))
    (+ p base delta (or (get (:jolt.ffi/offsets layout) compact) 0))

    (= :array (nth desc 0))
    (let [element (nth desc 1)
          n (nth desc 2)
          stride (get (:jolt.ffi/array-strides layout) compact)
          child (conj compact layout-index-marker)]
      (mapv (fn [i] (decode-desc p layout element child (+ delta (* i stride)) base))
            (range n)))

    :else
    (throw (ex-info "jolt.ffi: unsupported layout descriptor" {:descriptor desc}))))

(defn- encode-desc [p layout desc compact delta base v]
  (cond
    (keyword? desc)
    (jolt.ffi/__write p desc v (+ base delta (get (:jolt.ffi/offsets layout) compact)))

    (= :struct (nth desc 0))
    (let [fields (nth desc 1)
          names (mapv (fn [f] (nth f 0)) fields)]
      (when-not (map? v)
        (throw (ex-info (str "jolt.ffi/write: a struct value is a map of " (pr-str names))
                        {:value v :fields names})))
      (doseq [nm names]
        (when-not (contains? v nm)
          (throw (ex-info (str "jolt.ffi/write: struct value misses field " (pr-str nm))
                          {:value v :fields names}))))
      (doseq [k (keys v)]
        (when-not (some (fn [nm] (= k nm)) names)
          (throw (ex-info (str "jolt.ffi/write: struct value has unknown field " (pr-str k))
                          {:value v :fields names}))))
      (doseq [field fields]
        (encode-desc p layout (nth field 1) (conj compact (nth field 0))
                     delta base (get v (nth field 0))))
      nil)

    ;; The write direction has to name the member, since the bytes overlap and
    ;; writing them all would leave only the last one. babashka.ffi spells that
    ;; as a pair, and so does this: {:data [:result 0]}.
    (= :union (nth desc 0))
    (let [fields (nth desc 1)
          names (mapv (fn [f] (nth f 0)) fields)]
      (when-not (and (sequential? v) (= 2 (count (vec v))))
        (throw (ex-info (str "jolt.ffi/write: a union value is a pair of a member name and its value, "
                             "one of " (pr-str names))
                        {:value v :fields names})))
      (let [member (nth (vec v) 0)
            member-value (nth (vec v) 1)
            field (first (filter (fn [f] (= member (nth f 0))) fields))]
        (when-not field
          (throw (ex-info (str "jolt.ffi/write: union value names unknown member " (pr-str member))
                          {:value v :fields names})))
        (encode-desc p layout (nth field 1) (conj compact member) delta base member-value))
      nil)

    (= :array (nth desc 0))
    (let [element (nth desc 1)
          n (nth desc 2)
          stride (get (:jolt.ffi/array-strides layout) compact)
          child (conj compact layout-index-marker)]
      ;; A jolt array as well as a sequence: an FFI caller often already has an
      ;; int-array or a byte-array in hand, and babashka.ffi takes a Java array
      ;; here for the same reason.
      (when-not (or (sequential? v) (array? v))
        (throw (ex-info (str "jolt.ffi/write: an array value is a sequence of " n " elements")
                        {:value v :count n})))
      (let [values (vec v)]
        (when-not (= n (count values))
          (throw (ex-info (str "jolt.ffi/write: an array value needs " n " elements, got " (count values))
                          {:value v :count n})))
        (dotimes [i n]
          (encode-desc p layout element child (+ delta (* i stride)) base (nth values i))))
      nil)

    :else
    (throw (ex-info "jolt.ffi: unsupported layout descriptor" {:descriptor desc}))))

(defn- composite-parts [t what]
  (cond
    (place? t) [(:jolt.ffi/layout t) (:jolt.ffi/desc t)
                (:jolt.ffi/compact t) (:jolt.ffi/delta t)]
    (layout? t) [t (:descriptor t) [] 0]
    :else (throw (ex-info (str "jolt.ffi/" what
                               ": the type must be a type keyword, a compiled layout, or a place")
                          {:type t}))))

(defn read
  "Read a value of type t from pointer p, at byte offset `off` (default 0).

  t is a type keyword, a compiled layout, or a place. A layout reads a struct as
  a map of its fields, an array as a vector, and a union as a POINTER to its
  bytes — a union carries no tag, so the member that is live is the caller's to
  know; a place is one member of a layout with its path already resolved.

  A jolt pointer carries no size, so nothing here is bounds-checked: reading past
  an allocation reads whatever is there."
  ([p t] (if (keyword? t)
           (jolt.ffi/__read p t 0)
           (let [parts (composite-parts t "read")]
             (decode-desc p (nth parts 0) (nth parts 1) (nth parts 2) (nth parts 3) 0))))
  ([p t off] (if (keyword? t)
               (jolt.ffi/__read p t off)
               (let [parts (composite-parts t "read")]
                 (decode-desc p (nth parts 0) (nth parts 1) (nth parts 2) (nth parts 3) off)))))

(defn write
  "Write v as type t to pointer p, at byte offset `off` (default 0); answers nil.

  t is a type keyword, a compiled layout, or a place. A struct value is a map
  holding each of the layout's fields and no others; an array value is any
  sequence of the declared length; a union value is a PAIR of a member name and
  its value, [:result 0], since the members overlap.

  Note the argument order: the VALUE comes before the offset, as it does in
  babashka.ffi."
  ([p t v] (if (keyword? t)
             (jolt.ffi/__write p t v 0)
             (let [parts (composite-parts t "write")]
               (encode-desc p (nth parts 0) (nth parts 1) (nth parts 2) (nth parts 3) 0 v))))
  ([p t v off] (if (keyword? t)
                 (jolt.ffi/__write p t v off)
                 (let [parts (composite-parts t "write")]
                   (encode-desc p (nth parts 0) (nth parts 1) (nth parts 2) (nth parts 3) off v)))))

(defn read-field
  "Read the field at path of the layout-shaped memory at pointer, by the
  field's declared type and its offset (field-offset's path)."
  [pointer layout path]
  (let [layout (checked-layout layout)
        path (checked-field-path path)]
    (jolt.ffi/__read pointer (field-type layout path) (field-offset layout path))))

(defn write-field
  "Write value to the field at path of the layout-shaped memory at pointer,
  by the field's declared type and its offset (field-offset's path)."
  [pointer layout path value]
  (let [layout (checked-layout layout)
        path (checked-field-path path)]
    (jolt.ffi/__write pointer (field-type layout path) value (field-offset layout path))))

;; -- scalar array moves -------------------------------------------------------
;; A copy of one scalar type between foreign memory and a jolt array of that
;; width. The type gives the WIDTH and nothing else, so the bits land as they
;; are: :uint32 above Integer/MAX_VALUE reads back negative in an int-array,
;; exactly as a memcpy into a Java int[] does, which is what makes a round trip
;; through these byte-exact.
;;
;; Every width moves as one block. The one-byte widths are read-array /
;; write-array below the dispatch, a single foreign block copy into the byte
;; array's bytevector. The wider ones are the host's __read-into-typed! and
;; __write-array-typed: one block copy through a bytevector, decoded into (or
;; encoded from) the array's flvector or fxvector backing. The host only fills
;; or drains an array it is handed; a fresh read-array is the carrier's
;; constructor and then the fill. __write-array-typed answers false for what it
;; does not handle — a vector of values, a long array widened to hold a bignum
;; — and the element loop does the copy instead.
;; :string cannot be copied at all — its elements are pointers to bytes
;; elsewhere, which a copy cannot follow.
(defn- byte-type? [t]
  (case t
    (:int8 :i8 :uint8 :u8 :byte :char :bool) true
    false))

;; The carriers are constants: building one per call (it holds the array
;; constructor, so it is not a literal the compiler can hoist) was a large share
;; of a small write-array.
(def ^:private byte-carrier {:width 1})
(def ^:private float-carrier
  {:width 4 :ctor float-array :read-type :float :write-type :float :float? true})
(def ^:private double-carrier
  {:width 8 :ctor double-array :read-type :double :write-type :double :float? true})
(def ^:private short-carrier
  {:width 2 :ctor short-array :read-type :int16 :write-type :uint16 :mask 0xffff})
(def ^:private int-carrier
  {:width 4 :ctor int-array :read-type :int32 :write-type :uint32 :mask 0xffffffff})
(def ^:private long-carrier
  {:width 8 :ctor long-array :read-type :int64 :write-type :uint64 :signed-type :int64})

(defn- array-carrier [t]
  (cond
    (= t :double) double-carrier
    (byte-type? t) byte-carrier
    (= t :float) float-carrier
    (or (= t :string) (= t :void) (not (keyword? t)))
    (throw (ex-info (str "jolt.ffi: read-array and write-array copy scalars; "
                         (if (= t :string)
                           ":string elements are pointers to bytes elsewhere, which a copy cannot follow"
                           (str "cannot copy " (pr-str t))))
                    {:type t}))
    :else
    (let [w (jolt.ffi/__sizeof t)]
      (case w
        2 short-carrier
        4 int-carrier
        8 long-carrier
        (throw (ex-info (str "jolt.ffi: cannot copy " (pr-str t) " as an array element")
                        {:type t :width w}))))))

(defn- read-array-typed [p t n off]
  (let [carrier (array-carrier t)]
    (if (nil? (:ctor carrier))
      (jolt.ffi/__read-array (+ p off) n)
      ;; A negative n is the constructor's NegativeArraySizeException, as it is
      ;; for (double-array -1).
      (let [arr ((:ctor carrier) n)]
        (jolt.ffi/__read-into-typed! (+ p off) (:read-type carrier) arr 0 n)
        arr))))

;; One element, written so the BITS land as they are: a value wider than its
;; element folds into it rather than raising, which is the write half of "the type
;; gives the width and nothing else".
(defn- write-array-element [p carrier v off]
  (let [element (:write-type carrier)]
    (cond
      (:float? carrier) (jolt.ffi/__write p element v off)
      (:mask carrier) (jolt.ffi/__write p element (bit-and v (:mask carrier)) off)
      ;; Eight bytes has no fixnum mask to fold with — 0xffffffffffffffff is a
      ;; bignum and bit-and refuses it — so the SIGN picks the type instead. The
      ;; two cover the whole 64-bit range between them and store the same bits.
      (neg? v) (jolt.ffi/__write p (:signed-type carrier) v off)
      :else (jolt.ffi/__write p element v off))))

;; The typed array moves follow babashka.ffi's argument order (its ADR 0004):
;; the pointer, the type, the array, then an optional BYTE offset into the
;; pointer, then optionally an index into the array and a count. Position four
;; is a byte offset in every typed form, so a call carried between the two
;; libraries never reads an index there.
;;
;; index and n select arr[index, index+n); a nil n is the whole array. The range
;; is checked here, before anything is written, so the host, the element loop and
;; the one-byte route all see a range within the array.
(defn- check-array-range
  ([who arr index n] (check-array-range who arr index n (count arr)))
  ([who arr index n cap]
   (when-not (and (number? index) (number? n)
                  (<= 0 index) (<= 0 n) (<= (+ index n) cap))
     (throw (ex-info (str "jolt.ffi/" who ": range outside the array")
                     {:index index :length n :capacity cap})))))

(defn- write-array-typed [p t arr off index n]
  (let [carrier (array-carrier t)
        cap (count arr)
        n (if (nil? n) cap n)]
    (check-array-range "write-array" arr index n cap)
    (if (nil? (:ctor carrier))
      (jolt.ffi/__write-array (+ p off) arr index n)
      ;; The host's block encode takes the :read-type too: it picks the width
      ;; and the family, and the encode keeps the low bits whatever the sign.
      (or (jolt.ffi/__write-array-typed (+ p off) (:read-type carrier) arr index n)
          (let [width (:width carrier)]
            (dotimes [i n]
              (write-array-element p carrier (nth arr (+ index i)) (+ off (* i width))))
            n)))))

(defn read-array
  "Copy elements out of foreign memory into a fresh jolt array.

      (read-array p n)             ; n raw octets -> a byte-array (jolt's form)
      (read-array p t n)           ; n elements of type t -> an array of its width
      (read-array p t n offset)    ; the same, starting `offset` bytes in

  The typed forms are babashka.ffi's: the pointer, the type, the count, then
  an optional byte offset into the pointer.

  The typed form answers a byte-array for the one-byte types, a short-array,
  int-array or long-array for the 2-, 4- and 8-byte integer and pointer types,
  and a float-array or double-array for :float and :double. For an array of
  structs, or for elements decoded the way read decodes them, use read with an
  [:array t n] layout instead."
  ([p n] (jolt.ffi/__read-array p n))
  ([p t n] (read-array-typed p t n 0))
  ([p t n off] (read-array-typed p t n off)))

(defn write-array
  "Copy a jolt array's elements into foreign memory; answers the element count.

      (write-array p arr)                        ; every octet of a byte-array (jolt's form)
      (write-array p t arr)                      ; arr's elements as type t
      (write-array p t arr offset)               ; the same, starting `offset` bytes into p
      (write-array p t arr offset index count)   ; only arr[index, index+count)

  The array must be the one for the type's width, as read-array answers it,
  except that :float and :double each write from a float-array or a
  double-array. A value wider than its element truncates to the element, since
  the copy carries bits and not a range.

  index and count let a staging array sized for the largest batch be written
  part full, without first copying its used part into a right-sized array. A
  range outside the array throws before anything is written. offset is always
  a byte offset into p, as in babashka.ffi. To write a slice of a byte-array,
  give it a one-byte type: (write-array p :byte arr 0 index count)."
  ([p arr] (jolt.ffi/__write-array p arr))
  ([p a b]
   (if (keyword? a)
     (write-array-typed p a b 0 0 nil)
     (throw (ex-info "jolt.ffi/write-array: expected (write-array p t arr)"
                     {:second a}))))
  ;; (write-array p arr off n), with off an index into a byte-array, was removed
  ;; for babashka.ffi's order, where position four is a byte offset into p. The
  ;; old call raises, naming its replacement, rather than meaning something else.
  ([p a b c]
   (if (keyword? a)
     (write-array-typed p a b c 0 nil)
     (throw (ex-info (str "jolt.ffi/write-array takes a type before the array: "
                          "(write-array p :byte arr 0 index count) writes a slice of a byte-array")
                     {:second a}))))
  ([p t arr off index n]
   ;; A slice of a byte-array is what the removed (write-array p arr off n)
   ;; became, so it goes to the primitive here, without another six-argument
   ;; call: the primitive checks the array and the range itself.
   (cond
     (or (identical? t :byte) (byte-type? t))
     (jolt.ffi/__write-array (+ p off) arr index (if (nil? n) (count arr) n))

     (keyword? t) (write-array-typed p t arr off index n)
     :else (throw (ex-info "jolt.ffi/write-array: expected (write-array p t arr offset index count)"
                           {:second t})))))

(defn- read-into-typed! [p t arr off index n]
  (let [carrier (array-carrier t)
        n (if (nil? n) (count arr) n)]
    (check-array-range "read-into!" arr index n)
    (if (nil? (:ctor carrier))
      (jolt.ffi/__read-into! (+ p off) arr index n)
      (jolt.ffi/__read-into-typed! (+ p off) (:read-type carrier) arr index n))))

(defn read-into!
  "Copy elements out of foreign memory into an EXISTING jolt array; answers the
  element count. write-array in the other direction.

      (read-into! p t arr)                      ; fill all of arr with elements of type t
      (read-into! p t arr offset)               ; the same, starting `offset` bytes into p
      (read-into! p t arr offset index count)   ; count elements into arr[index, index+count)

  The typed forms fill the array read-array answers for t — an int-array for
  :int32 — so a loop that reads the same buffer every frame refills one array
  rather than allocating one per read. :float and :double each fill a
  float-array or a double-array: a :float widens exactly into a double-array,
  and a :double rounds to single into a float-array, as aset rounds it. offset
  is always a byte offset into p, as in babashka.ffi; a one-byte type fills a
  byte-array, so (read-into! p :byte arr 0 index count) reads a slice into one.
  A range outside the array, or an array that cannot hold the type's elements,
  throws before anything is written."
  ([p t arr]
   (if (keyword? t)
     (read-into-typed! p t arr 0 0 nil)
     (throw (ex-info "jolt.ffi/read-into!: expected (read-into! p t arr)"
                     {:second t}))))
  ;; (read-into! p arr off n), with off an index into a byte-array, was removed
  ;; for babashka.ffi's order, where position four is a byte offset into p. The
  ;; old call raises, naming its replacement, rather than meaning something else.
  ([p a b c]
   (if (keyword? a)
     (read-into-typed! p a b c 0 nil)
     (throw (ex-info (str "jolt.ffi/read-into! takes a type before the array: "
                          "(read-into! p :byte arr 0 index count) reads a slice into a byte-array")
                     {:second a}))))
  ([p t arr off index n]
   ;; See write-array: the byte slice goes straight to the primitive.
   (cond
     (or (identical? t :byte) (byte-type? t))
     (jolt.ffi/__read-into! (+ p off) arr index (if (nil? n) (count arr) n))

     (keyword? t) (read-into-typed! p t arr off index n)
     :else (throw (ex-info "jolt.ffi/read-into!: expected (read-into! p t arr offset index count)"
                           {:second t})))))

(defn read-bytes
  "Decode n octets at pointer p as a string; answers that string.

      (read-bytes p n)             ; n octets -> a String

  The decode is UTF-8, as (String. bytes) decodes it: a leading byte order mark
  is kept as U+FEFF, and a sequence that is not valid UTF-8 becomes U+FFFD, so
  any n octets answer a string rather than raising. That substitution is LOSSY
  for data that is not text. When the bytes are data, read-array answers a
  byte-array and decodes nothing.

  n frames the read in OCTETS, not characters, so a string whose encoding is
  longer than its character count reads back with the count write-bytes
  returned, not with (count s)."
  [p n]
  (jolt.ffi/__read-bytes p n))

(defn write-bytes
  "Copy a value's bytes into foreign memory; answers the octet count.

      (write-bytes p \"hi\")                    ; a string's UTF-8 octets
      (write-bytes p (byte-array [104 105]))  ; a byte-array's octets, exactly

  A BYTE-ARRAY writes its own octets, byte for byte, the way write-array does:
  0x00 and 0xff included, nothing decoded on the way, no interpretation of what
  the bytes mean. read-array reads them back unchanged; read-bytes would have to
  decode them, so it is the wrong half of the pair for data.

  ANYTHING ELSE is rendered by `str` first and that text's UTF-8 octets written,
  so a number or a keyword writes what you would print. nil is rejected rather
  than rendered as \"\": the destination is the caller's own buffer, so absence
  has no NULL to mean it with, and writing 0 octets is the answer \"\" already
  has.

  Neither path writes a NUL terminator. For a NUL-terminated copy in fresh
  memory, use string->ptr, which answers both kinds of value the same way."
  [p v]
  (if (bytes? v)
    (jolt.ffi/__write-array p v)
    (jolt.ffi/__write-bytes p v)))

(defn with-byte-array-pointer
  "Synchronously call f with a zero-copy pointer to a byte-array and the lent
  length. With two arguments, lend the whole array. With four arguments, lend
  the validated range beginning at off and spanning len bytes.

  The pointer is valid only during f: native code must not retain it, and f
  must not park, yield, or hand it to asynchronous work. Fiber preemption is
  deferred while f runs; an explicit park is rejected before the scheduler
  commits it. Every normal, exceptional, or nonlocal exit unlocks the backing,
  and a stale continuation cannot re-enter the retired scope. A nonblocking
  I/O loop must leave the scope before waiting for readiness and acquire a new
  pointer before retrying."
  ([arr f]
   (jolt.ffi/__with-byte-array-pointer arr f))
  ([arr off len f]
   (jolt.ffi/__with-byte-array-pointer arr off len f)))

(defn byte-buffer
  "A java.nio.ByteBuffer view of `len` bytes at pointer p — a byte count, a type
  keyword, or a compiled layout.

      (ffi/byte-buffer p 4096)
      (ffi/byte-buffer p frame)              ; a layout's worth

  The buffer and the native memory SHARE THE SAME BYTES, as they do in
  babashka.ffi: a put through the buffer is a write to the pointer, and a write
  C makes is visible to the next get. Nothing is copied, so this is the cheap way
  to hand a decoder that speaks ByteBuffer a window onto foreign memory —
  read-bytes, read-array and read-into! remain the block moves that copy OUT into
  a jolt value.

  It is a DIRECT buffer, so hasArray answers false and array raises, exactly as
  they do on the JVM. Multi-byte accessors (getInt and the sibling widths) are
  big-endian, which is java.nio's default and all jolt shims.

  CAUTION: the buffer keeps nothing alive. It holds an address, not a reference
  to an arena or an allocation, so using one after the memory is freed reads
  memory that is no longer yours — the same rule babashka.ffi states for its own."
  [p len]
  (jolt.ffi/__byte-buffer p (byte-count-of len)))

;; -- scoped helpers -----------------------------------------------------------

(defn- helper-binding [macro-name binding]
  (when-not (and (vector? binding) (= 2 (count binding))
                 (symbol? (first binding)))
    (throw (IllegalArgumentException. (str "jolt.ffi/" macro-name " requires [pointer value] binding"))))
  binding)

(defmacro with-arena
  "Bind a confined arena for the body and close it on the way out — with-open
  with the constructor spelled in. Every allocation made in the arena is released
  when the body ends, however it ends."
  [binding & body]
  (when-not (and (vector? binding) (= 1 (count binding)) (symbol? (first binding)))
    (throw (IllegalArgumentException. "jolt.ffi/with-arena requires a single-symbol binding, [arena]")))
  (let [arena (first binding)]
    `(let [~arena (jolt.ffi/confined-arena)]
       (try ~@body (finally (jolt.ffi/close-arena ~arena))))))

(defmacro with-open
  "clojure.core/with-open under the name babashka.ffi gives it, so
  (ffi/with-open [a (ffi/confined-arena)] ...) reads the same against either
  library: the arenas it binds are closed, last first, however body exits."
  [bindings & body]
  `(clojure.core/with-open ~bindings ~@body))

(defmacro with-alloc
  "Allocate byte-count bytes for pointer, evaluate body, and free exactly once.
  The pointer is valid only within body and must not escape the lexical scope."
  [binding & body]
  (let [[pointer byte-count] (helper-binding "with-alloc" binding)]
    `(let [~pointer (jolt.ffi/alloc ~byte-count)]
       (try ~@body (finally (jolt.ffi/free ~pointer))))))

(defmacro with-out
  "Lexically allocate one scalar value of scalar-type."
  [binding & body]
  (let [[pointer scalar-type] (helper-binding "with-out" binding)]
    `(jolt.ffi/with-alloc [~pointer (jolt.ffi/sizeof ~scalar-type)] ~@body)))

(defmacro with-layout
  "Lexically allocate one instance of a compiled layout."
  [binding & body]
  (let [[pointer layout] (helper-binding "with-layout" binding)]
    `(jolt.ffi/with-alloc [~pointer (jolt.ffi/layout-size ~layout)] ~@body)))

(defmacro with-c-string
  "Copy value to a lexical NUL-terminated C string, by string->ptr's rules: a
  byte-array's own octets, anything else as UTF-8. A nil value binds NULL
  rather than an empty string, which is how an optional C string argument is
  passed; freeing it is still a no-op."
  [binding & body]
  (let [[pointer value] (helper-binding "with-c-string" binding)]
    `(let [~pointer (jolt.ffi/string->ptr ~value)]
       (try ~@body (finally (jolt.ffi/free ~pointer))))))

(defmacro with-c-string-array
  "Build a lexical pointer array of count NUL-terminated UTF-8 strings. The
  values expression is evaluated once. Partially built arrays are cleaned up if
  conversion fails. Neither the array nor its member pointers may escape body.
  A nil member is a NULL entry, which is what an argv/envp-shaped array wants;
  it is tracked and freed like any other member, freeing NULL being a no-op."
  [binding values & body]
  (let [[pointer count-expr] (helper-binding "with-c-string-array" binding)]
    `(let [values# (vec ~values)
           count# ~count-expr]
       (when-not (= count# (count values#))
         (throw (ex-info "jolt.ffi: C string array count does not match values"
                         {:count count# :value-count (count values#)})))
       (let [~pointer (jolt.ffi/alloc (* count# (jolt.ffi/sizeof :pointer)))
             owned# (atom [])]
         (try
           (doseq [[index# value#] (map-indexed vector values#)]
             (let [string-pointer# (jolt.ffi/string->ptr value#)]
               (swap! owned# conj string-pointer#)
               (jolt.ffi/write ~pointer :pointer string-pointer#
                               (* index# (jolt.ffi/sizeof :pointer)))))
           ~@body
           (finally
             (doseq [string-pointer# @owned#]
               (jolt.ffi/free string-pointer#))
             (jolt.ffi/free ~pointer)))))))

;; -- foreign functions --------------------------------------------------------
;; foreign-fn binds C symbol `csym` to a typed callable. Expands to the __cfn
;; special form (always fully-qualified, so an :as alias on jolt.ffi resolves):
;; the analyzer/back end turn it into a Chez foreign-procedure.
;; An optional trailing :blocking marks a call that may block (accept/recv/...),
;; so it's emitted collect-safe and won't pin the garbage collector. It is not
;; only about latency: a thread inside a call that is NOT :blocking stays ACTIVE
;; for the whole call, and the stop-the-world collector waits for every active
;; thread. So if anything else needs to collect while this call is parked in C,
;; it waits until the call returns — including a :collect-safe callback arriving
;; on one of the library's own threads, which is how a request/response pair
;; through one native library wedges itself (see foreign-callable below, and
;; issue #973).
;; Two things that sentence takes for granted are worth saying out loud. It
;; assumes the call RETURNS: one that does not, such as a UI run loop or an
;; event pump entered through the FFI, holds every other thread off the
;; collector for the rest of the process's life. And it assumes somebody
;; notices: nothing crashes, the parked thread looks perfectly healthy, and what
;; stops is work on other threads, arbitrarily far from the call responsible —
;; which is what the runtime's stall report exists to point back at: two seconds
;; into a collection that a thread has not reached a safe point for, stderr says
;; so and names this option (see foreign-callable below). Mark anything that can
;; block indefinitely.
;; A :string ARGUMENT cannot combine with :blocking; pass a
;; :pointer (string->ptr, or an arena-owned string) in that position.
;; A :& (or :varargs — the same marker, jolt's older spelling) inside the argtype
;; vector declares a VARIADIC libc function and marks the boundary: the types
;; before it are the fixed (named) parameters, the types after it are the
;; concrete variadic arguments the binding always passes. The call is emitted
;; with the variadic calling convention (__varargs_after n, n = fixed-arg count)
;; — required on Apple arm64, which passes variadic arguments on the stack; a
;; fixed-arity binding silently corrupts them. fcntl is (int fd, int cmd, ...):
;;   (ffi/defcfn c-fcntl "fcntl" [:int :int :& :int] :int)
;; C's default argument promotions still apply after the marker: pass values
;; narrower than int as :int (and float as :double), not as an exact narrow type
;; — which includes :bool, since _Bool promotes to int in a variadic call.
;;
;; With NO types after it the marker is BARE — babashka.ffi's other variadic
;; form, where the tail belongs to the call rather than to the binding and each
;; call infers its own from the values it is given:
;;   (ffi/defcfn c-open "open" [:string :int :&] :int)
;;   (c-open path O_RDONLY)         ; empty tail
;;   (c-open path flags 0644)       ; one-int tail, same binding
;; A foreign-procedure's types are fixed when it is COMPILED, so this lowers to a
;; dispatcher over a per-binding cache rather than to one procedure: the first
;; call of each distinct tail shape compiles a foreign-procedure for it and every
;; call after that finds it. Three carriers keep the shape space small (integer/
;; pointer/boolean/nil, double, C string) — see jolt-ffi-varargs-* in
;; host/chez/java/ffi.ss for the table and the measured costs. Declaring the tail
;; stays about 1.6x cheaper per call, so declare it where it does not vary.
;; An options map may instead combine :blocking with
;; :capture-native-error. Capture returns [native-result error-code] (result
;; first), with the error slot read in the foreign-call return path. The analyzer
;; validates the literal map and rejects capture on :void.
(defn- cfn-form [csym argtypes rettype args who]
  (let [n (count args)]
    (cond
      (zero? n)
      (list 'jolt.ffi/__cfn csym argtypes rettype)

      (and (= n 1) (= (first args) :blocking))
      (list 'jolt.ffi/__cfn csym argtypes rettype :blocking)

      (and (= n 1) (map? (first args)))
      (list 'jolt.ffi/__cfn csym argtypes rettype (first args))

      :else
      (throw (ex-info (str "jolt.ffi/" who ": trailing option must be "
                           ":blocking or an options map; got " (vec args))
                      {:jolt/ffi-option args})))))

(defmacro foreign-fn
  "A jolt fn calling the C function named csym. csym is a literal string,
  argtypes a literal vector of type keywords and descriptors, and rettype a
  type, all fixed at compile time. A :& in argtypes declares a variadic
  function: the types before it are the named parameters, the types after it
  the variadic arguments every call passes, and a bare :& lets each call
  supply its own.

  The optional last argument is :blocking, for a call that may wait (C can't
  then hold a :string argument, so pass a :pointer), or a map of literal
  booleans, :blocking and :capture-native-error. Capture makes the fn answer
  [result error-code] and needs a non-void scalar result. defcfn defs a
  binding as a var, and cfn is babashka.ffi's name for this macro."
  [csym argtypes rettype & args]
  (cfn-form csym argtypes rettype args "foreign-fn"))

;; The babashka.ffi name for the same thing. It is a MACRO here, not a function:
;; Chez's foreign-procedure needs its argument and result types at COMPILE time,
;; so a literal signature is the whole reason the emitted binding is a real typed
;; call and not an interpreter. The consequences are worth naming, because they
;; are what a shim in either direction runs into:
;;   - argtypes must be a literal vector; a computed signature has nowhere to go.
;;   - the target must be a literal C symbol name. A C function reached only
;;     through a pointer (a callback slot in a struct the library hands over)
;;     is called with pointer-fn below, which takes the same signature.
;;   - the 4-argument library-scoped form raises. jolt already resolves a
;;     declared native's symbols through its OWN dlopen handle, ahead of the
;;     global namespace, which is the guarantee the library argument buys in
;;     babashka.ffi — see TWO LIBRARIES, ONE COPY in the namespace docstring.
;;     Silently searching everything instead would answer the wrong library's
;;     symbol on exactly the setup the argument exists to protect.
(defmacro cfn
  "babashka.ffi's name for foreign-fn: (cfn \"c_symbol\" argtypes rettype),
  with the same optional :blocking or options map last. The library-scoped
  (cfn lib sym argtypes rettype) raises, since a declared :jolt/native
  already resolves its own symbols through its own handle."
  [& args]
  (let [args (vec args)
        n (count args)]
    (when (< n 3)
      (throw (ex-info "jolt.ffi/cfn: expected (cfn csym argtypes rettype) and an optional trailing option"
                      {:args args})))
    (when-not (string? (nth args 0))
      (throw (ex-info "jolt.ffi/cfn: the first argument must be a literal C symbol name. A library-scoped (cfn lib sym argtypes rettype) has no jolt equivalent: a declared :jolt/native already resolves its own symbols through its own handle."
                      {:args args})))
    (cfn-form (nth args 0) (nth args 1) (nth args 2) (vec (drop 3 args)) "cfn")))

;; Nothing is cached between calls: the foreign procedure is built against each
;; call's pointer, so one binding serves every pointer of that C type.
(defmacro pointer-fn
  "A jolt fn that calls a C function through a pointer. It takes the C
  function pointer first and then the signature's arguments, marshalled as
  cfn marshals them:

    ;; typedef void (*reply_fn)(const Read*, const Reply*);
    (def call-reply (ffi/pointer-fn [:pointer :pointer] :void))
    (call-reply (ffi/read read-ptr :pointer reply-offset) read-ptr reply-ptr)

  This reaches a function a library hands over only as a pointer, such as a
  callback slot in a struct. The signature is a compile-time literal, as
  cfn's is, and the pointer is any runtime jolt.ffi pointer. A NULL pointer,
  or nil, raises NullPointerException instead of calling address zero.

  The trailing :blocking or options map, :bool, the float widths and
  [:by-value [:struct ...]] arguments and results mean what they mean for
  cfn. A by-value result takes its destination pointer second, after the
  function pointer. A declared variadic tail (:& followed by types) works,
  and a bare :& is refused."
  [argtypes rettype & args]
  (let [n (count args)]
    (cond
      (zero? n)
      (list 'jolt.ffi/__cfn-pointer argtypes rettype)

      (and (= n 1) (or (= (first args) :blocking) (map? (first args))))
      (list 'jolt.ffi/__cfn-pointer argtypes rettype (first args))

      :else
      (throw (ex-info (str "jolt.ffi/pointer-fn: trailing option must be "
                           ":blocking or an options map; got " (vec args))
                      {:jolt/ffi-option args})))))

(defn- def-cfn-form [name docstring attrs args]
  (when (< (count args) 3)
    (throw (ex-info "jolt.ffi/defcfn: expected a C symbol, an argtype vector and a return type"
                    {:name name})))
  (when (and attrs (contains? attrs :library))
    (throw (ex-info "jolt.ffi/defcfn: :library has no jolt equivalent — a declared :jolt/native resolves its own symbols through its own handle, ahead of the global namespace"
                    {:name name})))
  (let [tail (vec (drop 3 args))
        option? (and (pos? (count tail))
                     (or (= :blocking (nth tail 0)) (map? (nth tail 0))))
        option (if option? [(nth tail 0)] [])
        tail (if option? (vec (rest tail)) tail)
        binding (cfn-form (nth args 0) (nth args 1) (nth args 2) option "defcfn")
        ;; A bare binding of a :float or :double result always answers that
        ;; kind, so the var declares it (:jolt/num-ret) and arithmetic over a
        ;; call unboxes it. A wrapper fn answers whatever it returns, and a
        ;; :capture-native-error binding answers a [result errno] vector.
        ret (nth args 2)
        num-ret (when (and (contains? #{:float :double} ret)
                           (zero? (count tail))
                           (not (and option? (map? (nth option 0))
                                     (get (nth option 0) :capture-native-error))))
                  ret)
        attrs (if num-ret (assoc (or attrs {}) :jolt/num-ret num-ret) attrs)
        named (if attrs (with-meta name (merge (or (meta name) {}) attrs)) name)
        value (if (zero? (count tail))
                binding
                (let [raw (nth tail 0)]
                  (when-not (symbol? raw)
                    (throw (ex-info "jolt.ffi/defcfn: the wrapper form names the raw binding with a symbol after the return type"
                                    {:name name :got raw})))
                  (list 'clojure.core/let (vector raw binding)
                        (cons 'clojure.core/fn (cons name (vec (rest tail)))))))]
    (if docstring
      (list 'def named docstring value)
      (list 'def named value))))

;; A docstring and a C symbol are both strings, so the C symbol is found by the
;; shape around it rather than by counting from either end: it is the first
;; string FOLLOWED BY THE ARGTYPE VECTOR. Everything before it is the optional
;; docstring and attribute map, in that order.
(defmacro defcfn
  "(defcfn name docstring? attr-map? \"c_symbol\" [argtypes] rettype
           [:blocking | {opts}]? [raw-name & fn-tail]?)

  Def name as a binding of the C function c_symbol, with foreign-fn's
  signature and trailing option. The docstring and attribute map are
  babashka.ffi's and land on the var, so ^:private works. :library in the
  attribute map raises, for the reason cfn's library argument does.

  The wrapper form binds the raw C function to the local raw-name and defs
  name as a jolt fn over it, for an out-parameter or an error code callers
  shouldn't see:

    (defcfn open-db
      \"sqlite3_open_v2\" [:string :pointer :int :string] :int
      open-native
      [filename flags]
      (with-open [arena (ffi/confined-arena)]
        (let [pdb (ffi/alloc arena :pointer)
              code (open-native filename pdb flags nil)]
          (if (zero? code)
            (ffi/read pdb :pointer)
            (throw (ex-info \"open failed\" {:code code}))))))

  raw-name doesn't enter the namespace. The wrapper may have several arities."
  [name & args]
  (let [args (vec args)
        csym-index (first (keep-indexed
                           (fn [i x]
                             (when (and (string? x)
                                        (< (inc i) (count args))
                                        (vector? (nth args (inc i))))
                               i))
                           args))]
    (when (nil? csym-index)
      (throw (ex-info "jolt.ffi/defcfn: expected a C symbol name followed by an argtype vector and a return type"
                      {:name name})))
    (let [prefix (vec (take csym-index args))
          docstring (when (and (pos? (count prefix)) (string? (nth prefix 0))) (nth prefix 0))
          rest-prefix (if docstring (vec (rest prefix)) prefix)
          attrs (when (and (pos? (count rest-prefix)) (map? (nth rest-prefix 0)))
                  (nth rest-prefix 0))]
      (when-not (= (count rest-prefix) (if attrs 1 0))
        (throw (ex-info "jolt.ffi/defcfn: only a docstring and an attribute map may precede the C symbol"
                        {:name name :before prefix})))
      (def-cfn-form name docstring attrs (vec (drop csym-index args))))))

;; :collect-safe gets the callback IN. What it cannot do is collect on its
;; behalf: the reactivated thread allocates like any other, and an allocation
;; that reaches a trip point has to stop the world. If the thread that called
;; into C is parked in a foreign call that is NOT :blocking, it never reaches a
;; safe point, so that collection — and the callback with it — waits for the
;; call to return. When the call is waiting for the callback's answer (a client
;; read served by the same library's dispatch thread) the two wait for each
;; other, and what surfaces is the call's own timeout, on the FIRST request and
;; the more reliably the more the callback allocates. Mark the outbound call
;; :blocking and the deadlock cannot form. This is issue #973, and
;; test/chez/ffi-foreign-thread-test.sh is the shape.
;;
;; That timeout is the C API's rather than jolt's. A library whose call carries
;; a deadline reports one, and that is what the gate above observes;
;; pthread_join, pthread_cond_wait, dispatch_semaphore_wait under
;; DISPATCH_TIME_FOREVER, WaitForSingleObject under INFINITE and every other
;; "wait until it is done" entry point have none, and with one of those left
;; unmarked the process would simply stop. What can surface instead is the
;; runtime's own report (issue #1046), opt-in since #1292: with JOLT_GC_STALL=1
;; set (or JOLT_GC_STALL=<seconds> for another threshold), two seconds into a
;; collection that is waiting for a thread to reach a safe point, stderr says so — how many
;; threads it waits for, whether a :collect-safe callback is in progress (the
;; thread waiting for the collection is then the one the parked call is waiting
;; for), and to mark the outbound call :blocking. The wait then goes on, so a
;; call that does return completes the collection as before; a call that never
;; returns leaves the process where it was, with the cause on stderr.
;; test/chez/ffi-gc-stall-test.sh pins the report. A stack sample shows the
;; same picture: the calling thread in the C wait, the callback's thread in
;; S_condition_wait.
;;
;; A :collect-safe callback cannot RETURN :string (it hands C an address as it
;; deactivates); return a :pointer. A :string ARGUMENT is fine — C owns those
;; bytes. The restriction is the mirror of :blocking's, which is on arguments.
;;
;; STRUCTS BY VALUE. An argument or the result may be [:by-value [:struct ...]],
;; the descriptor foreign-fn takes. For a by-value ARGUMENT the fn receives a
;; pointer to the bytes C passed. That memory is C's: it is valid only until
;; the callback returns, so read what you need (read-field, read with the
;; layout) before returning, and copy it if it must outlive the call. Nothing is
;; copied for you. A by-value RESULT works like foreign-fn's with the roles
;; swapped: the fn receives a pointer to C's destination as its FIRST argument,
;; ahead of the arguments C passed, writes the struct there, and whatever it
;; returns is ignored. It is valid for the same duration. This holds for
;; :collect-safe, callback and export! too. A union is not passed by value, alone
;; or inside a struct, in a callback any more than in foreign-fn. On the gambit
;; target, which has no ffi tier, making a by-value callback raises
;; UnsupportedOperationException.
;;
;; libghostty-vt's paste reader takes two structs by value,
;; bool read_clipboard(void *userdata, GhosttyString mime, GhosttyWriter writer):
;;   (def string-layout (ffi/layout [:struct [[:ptr :pointer] [:len :size_t]]]))
;;   (ffi/foreign-callable
;;     (fn [userdata mime writer]
;;       (let [text (ffi/read-bytes (ffi/read-field mime string-layout :ptr)
;;                                  (ffi/read-field mime string-layout :len))]
;;         (boolean (seq text))))
;;     [:pointer
;;      [:by-value [:struct [[:ptr :pointer] [:len :size_t]]]]
;;      [:by-value [:struct [[:write :pointer] [:userdata :pointer]]]]]
;;     :bool)
;; and a callback returning a struct writes it through the first argument:
;;   (ffi/foreign-callable
;;     (fn [dest year] (ffi/write-field dest date-layout :year year))
;;     [:int32]
;;     [:by-value [:struct [[:year :int32] [:month :uint8] [:day :uint8]]]])
;;   (g-signal-connect button "clicked"
;;                     (ffi/foreign-callable on-click [:pointer :pointer] :void :collect-safe)
;;                     ffi/null)
;;
;; C calls a host procedure, and a var is not one, though (#'f x) works
;; everywhere else. So a callback over a var, or over anything else that is
;; callable without being a fn, gets a fn that makes the call. A var is then
;; looked up on each call, which is what babashka.ffi code passes #'f for: C
;; calls the current definition after a redefinition. A fn is handed over as
;; it is, and a literal (fn ...) form is not touched at all. What cannot be
;; called raises here, where C calling it could only end the process.
(defn- callable-target
  "The form __ccallable gets for the function expression f."
  [f argtypes rettype]
  (if (or (and (seq? f) (contains? #{'fn 'fn* 'clojure.core/fn} (first f)))
          (not (vector? argtypes)))
    f
    (let [by-value? (and (vector? rettype) (= :by-value (first rettype)))
          params (vec (repeatedly (cond-> (count argtypes) by-value? inc)
                                  #(gensym "arg")))
          target (gensym "callback-fn")]
      `(let [~target ~f]
         (cond
           (fn? ~target) ~target
           (ifn? ~target) (fn ~params (~target ~@params))
           :else (jolt.ffi/__not-callable! ~target))))))

(defn __not-callable!
  "Internal. What a callback macro raises for a value C could not call."
  [f]
  (throw (IllegalArgumentException.
          (str "jolt.ffi: a callback needs a function or a var, got " (pr-str f)))))

(defn- callable-form
  "The __ccallable form foreign-callable, callback and export! share."
  [f argtypes rettype opt]
  (when-not (contains? #{nil :collect-safe} opt)
    (throw (IllegalArgumentException.
            (str "jolt.ffi: a callback's only option is :collect-safe, got " (pr-str opt)))))
  (list* 'jolt.ffi/__ccallable (callable-target f argtypes rettype) argtypes rettype
         (when opt [opt])))

(defmacro foreign-callable
  "Wrap the jolt fn f as a C function pointer, so C can call back into jolt
  (a signal handler, a qsort comparator). Answers the pointer. argtypes and
  rettype take foreign-fn's type keywords: what C passes arrives as jolt
  values, and f's answer goes back to C. The pointer stays valid until
  free-callable releases it. `callback` makes one its arena releases.

  f may be a var: (foreign-callable #'f ...) calls whatever f is at each
  call, so C sees a redefinition. A fn is fixed at the one you passed.

  Pass :collect-safe last when C can call it on a thread that isn't an active
  jolt thread at that moment: one the runtime never started (a dispatch
  queue, a library's own pthread), or a jolt thread parked in a :blocking
  call such as a GTK main loop. Without it the process dies with a memory
  fault no handler can catch. It costs an activation per call, so leave it
  off for a callback C only calls on the thread that called into C. A
  :collect-safe callback can't return :string, so return a :pointer.

  An argument may be [:by-value [:struct ...]]: f gets a pointer to C's
  bytes, valid until it returns. A by-value result comes to f as a
  destination pointer, ahead of C's arguments, for f to write the struct to."
  [f argtypes rettype & [opt]]
  (callable-form f argtypes rettype opt))

(defn on-gc-stall
  "Take the stalled-collection report (see the :collect-safe notes above)
  instead of stderr. f receives a map:

    {:seconds   the threshold that was passed
     :threads   how many threads have not reached a safe point
     :callbacks how many :collect-safe callbacks are in progress
     :message   the report the runtime would have written}

  once per stalled collection. Installing f is opt-in on its own: it runs
  whether JOLT_GC_STALL is set or not. :seconds sets its threshold (a positive
  number; default JOLT_GC_STALL's, else 2). (on-gc-stall nil) restores the
  default: written to stderr when JOLT_GC_STALL is set, otherwise nothing.

  f runs on a thread that is waiting for the collection, while every other
  thread is stopped or parked: it may allocate and write to a file or port,
  but it must not wait on another thread, a lock, a promise or a future.
  Anything it throws is dropped. Answers false on a target without the watch
  (where no report is ever made), true otherwise."
  ([f] (on-gc-stall f nil))
  ([f {:keys [seconds]}]
   (when-not (or (nil? f) (ifn? f))
     (throw (IllegalArgumentException. "on-gc-stall: f must be a function or nil")))
   (when-not (or (nil? seconds) (and (number? seconds) (pos? seconds) (< seconds 86400)))
     (throw (IllegalArgumentException.
             (str "on-gc-stall: :seconds must be a positive number of seconds, got " (pr-str seconds)))))
   (boolean (jolt.ffi/__gc-stall-reporter! f seconds))))

(defn __arena-callback
  "Internal. The callable entry point make answers, owned by the arena, which
  releases it. `callback` expands to this around __ccallable."
  [arena make]
  (let [arena (arena-usable! arena "callback")]
    (jolt.host/fiber-masked
     (fn []
       (let [addr (make)]
         (arena-add! arena :callables addr (fn [] (jolt.ffi/free-callable addr))))))))

;; A macro for the same reason cfn is.
(defmacro callback
  "foreign-callable's pointer, owned by arena and released when it closes,
  so there's no free-callable to remember. The other arguments are
  foreign-callable's, so f may be a var here too.

  Choose the arena for the thread that calls back. A shared arena lets C call
  it from any thread, including one jolt never started. A confined arena
  suits a callback C only calls during a call you make, such as a comparison
  function. An automatic arena releases the pointer once the arena is
  unreachable, and the collector can't see the copy C holds, so use one only
  when your own reference outlives every call C can make.

  CAUTION: C can call the pointer until its arena releases it and not one
  instruction longer. Unregister the callback with the C library first."
  [arena f argtypes rettype & [opt]]
  (list 'jolt.ffi/__arena-callback arena
        (list 'clojure.core/fn [] (callable-form f argtypes rettype opt))))

;; Expands to a register-export of a __ccallable, so the callable is built with
;; compile-time-typed argtypes and registered by name.
(defmacro export!
  "Publish the jolt fn f as a C entry point under the string name, for
  `jolt build --library`. An embedder finds it with jolt_lookup(\"name\")
  after jolt_library_init. argtypes, rettype and :collect-safe are
  foreign-callable's:

    (export! \"add\" (fn [x y] (+ x y)) [:int :int] :int)"
  [name f argtypes rettype & [opt]]
  (list 'jolt.ffi/register-export name (callable-form f argtypes rettype opt)))

;; -- errno --------------------------------------------------------------------
;; errno is a PER-THREAD slot behind a libc function on every platform jolt
;; runs on: __error on macOS, __errno_location on glibc/musl, __errno on
;; bionic (Android), _errno on Windows (ucrt). Each returns the calling
;; thread's &errno, so reading through it is correct under threads — and under
;; fibers, whose syscall and errno read both run on the fiber's carrier thread.
;; A global cell would be wrong the moment two threads made syscalls. The
;; foreign-procedure form is created lazily on first call, so declaring all of
;; them is safe; errno resolves and caches the live one.
;;
;; Bionic cannot be told apart by name — it reports os.name "Linux" while the
;; glibc spelling has no entry there — so the Linux arm RESOLVES the accessor
;; on first use: the glibc foreign-procedure raises its no-entry error on
;; bionic, and __errno is taken instead.
;;
;; Read it IMMEDIATELY after the failing call: anything that can enter the
;; runtime between the call and the read — an allocation, a park, another FFI
;; call — may make a syscall of its own and overwrite the slot.
(defcfn c-errno-location
  "glibc and musl's errno accessor, answering the calling thread's &errno.
  errno picks the platform's accessor, so call that instead."
  "__errno_location" [] :pointer)
(defcfn c-error-location
  "macOS's errno accessor, answering the calling thread's &errno. errno
  picks the platform's accessor, so call that instead."
  "__error" [] :pointer)
(defcfn c-errno-msvc
  "Windows's errno accessor, answering the calling thread's &errno. errno
  picks the platform's accessor, so call that instead."
  "_errno" [] :pointer)
(defcfn c-errno-bionic
  "Android's errno accessor, answering the calling thread's &errno. errno
  picks the platform's accessor, so call that instead."
  "__errno" [] :pointer)
(defcfn c-strerror
  "libc's strerror: the description of error code e. errno-message calls it."
  "strerror" [:int] :string)

(def ^:private errno-loc
  ;; What is cached is the ACCESSOR, never its result. Each call answers the
  ;; calling thread's slot, and a pointer taken once would read the first
  ;; caller's errno from every thread after it (the thread row in
  ;; test/chez/jolt-ffi-errno-test.clj is what catches that).
  (delay
    (case (System/getProperty "os.name")
      "Mac OS X" c-error-location
      "Windows"  c-errno-msvc
      (try (c-errno-location) c-errno-location
           (catch Throwable _
             ;; no entry on bionic (Android/Termux)
             c-errno-bionic)))))

(defn errno
  "The calling thread's errno, read through the platform's thread-local
  accessor. Read it immediately after the failing foreign call — any
  intervening call into the runtime can overwrite the slot."
  []
  (jolt.ffi/__read ((force errno-loc)) :int 0))

(defn errno-message
  "strerror's description of errno code e; with no argument, of the current
  errno."
  ([] (errno-message (errno)))
  ([e] (c-strerror e)))
