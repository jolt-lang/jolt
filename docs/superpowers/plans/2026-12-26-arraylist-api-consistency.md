# ArrayList API Consistency Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add the two confirmed, reasonable missing JDK 21 methods to Jolt's existing `ArrayList`: an independent `clone()` and `toArray(IntFunction)` through the shared collection conversion logic.

**Architecture:** Keep the change inside the existing ArrayList/LinkedList method tables in `host/chez/java/host-static-classes.ss`. Add ArrayList-only cloning, and replace its direct array conversion with the shared helper that already implements both `toArray(T[])` and `toArray(IntFunction)`. Pin behavior with JVM-certified corpus rows.

**Tech Stack:** Chez Scheme, Clojure/Jolt, JDK 21 conformance oracle, Jolt `make` gates.

**Spec:** `docs/superpowers/specs/2026-12-26-api-manifest-and-reference-design.md`

## Global Constraints

- This is the only Java method-implementation batch in the initial delivery; Optional and text methods are follow-up work.
- Match JDK 21 behavior and use `test/chez/corpus.edn` as the self-contained regression gate.
- Preserve existing `toArray()` and `toArray(T[])` behavior, including reuse, growth, trailing nil, and `ArrayStoreException`.
- Keep cloning specific to `java.util.ArrayList`; do not accidentally give it the wrong concrete class or add it to unrelated collection classes.
- Reuse `cd-to-array`; do not create a second `IntFunction` conversion implementation.

## Review Focus

- A list whose head offset and modification count changed still clones only its logical elements into independent backing storage; mutation on either list leaves the other unchanged (Task 1, Step 1).
- The generator is called with `0`, including for a non-empty list, and its returned runtime array type is preserved (Task 2, Step 1).
- A generator result that cannot hold the elements raises `ArrayStoreException`, while array and nil arguments keep their prior behavior (Task 2, Steps 1 and 3).
- `LinkedList`, which shares the ArrayList method table, retains its concrete class and gains the same collection-default conversion without affecting `ArrayList.clone` (Tasks 1 and 2, Step 1).
- Repeated clones do not share structural modification state, so edits to a clone do not invalidate an iterator over the original (Task 1, Step 1).

---

### Task 1: Independent ArrayList.clone

**Files:**
- Modify: `test/chez/corpus.edn` near the existing ArrayList cases at lines 7568-7569
- Modify: `host/chez/java/host-static-classes.ss:614-636`

**Interfaces:**
- Consumes: `al->list`, which returns logical elements in iteration order; `make-arraylist`, which creates fresh backing storage with the `arraylist` tag.
- Produces: `(.clone array-list)` -> a new `java.util.ArrayList` with equal elements, independent storage, and fresh structural-modification state.

- [ ] **Step 1: Add the failing JVM-certified corpus case**

Add a row named `"ArrayList.clone copies the logical list into independent storage"` with this expression and expected result:

```clojure
(let [a (java.util.ArrayList. [0 1 2])
      _ (.removeFirst a)
      it (.iterator a)
      b (.clone a)]
  (.add b 4)
  [(.getName (class b))
   (= a b)
   (identical? a b)
   (vec a)
   (vec b)
   (.next it)
   (.next it)])
;; => ["java.util.ArrayList" false false [1 2] [1 2 4] 1 2]
```

The original iterator remains valid because only the clone changed structurally. Confirm the expected value on JDK 21 before using it.

- [ ] **Step 2: Run the corpus and verify the new case fails**

Run: `make corpus`
Expected: FAIL for the new row with no matching `clone` method; existing rows retain their results.

Run: `make certify`
Expected: the JVM certifies the new expected value.

- [ ] **Step 3: Implement ArrayList-only cloning**

In `host/chez/java/host-static-classes.ss`, add a `clone` entry to the methods registered only for the `arraylist` tag at line 636, not to the shared `arraylist-methods` value reused by `linkedlist`.

The implementation returns `(make-arraylist (al->list self))`. This preserves logical order after front removals and creates a new state vector and backing vector.

- [ ] **Step 4: Run focused verification**

Run: `make corpus && make certify && make hostregistry && make hostarity`
Expected: all commands PASS; the new clone row agrees with JDK 21 and no registry or arity checks regress.

- [ ] **Step 5: Commit**

```bash
git add host/chez/java/host-static-classes.ss test/chez/corpus.edn
git commit -m "Add independent ArrayList clone"
```

### Task 2: Collection.toArray(IntFunction) Through Shared Defaults

**Files:**
- Modify: `test/chez/corpus.edn` near the existing `toArray` and inherited collection cases at lines 7569 and 8236-8239
- Modify: `host/chez/java/host-static-classes.ss:608`

**Interfaces:**
- Consumes: `(cd-to-array elems args)` from `host/chez/java/coll-defaults.ss:50-53` and `jolt-fi-call` for Clojure functions or `java.util.function.IntFunction` implementations.
- Produces: `(.toArray collection generator)` -> the array returned by `generator.apply(0)`, filled in encounter order; existing array overloads are unchanged.

- [ ] **Step 1: Add failing JVM-certified conversion cases**

Add one row covering both Clojure-function adaptation and a reified `IntFunction`, plus the shared `LinkedList` path and array-store checking:

```clojure
(let [a (java.util.ArrayList. [1 2])
      strings (java.util.ArrayList. ["1" "2"])
      calls (atom [])
      out (.toArray a (fn [n]
                        (swap! calls conj n)
                        (make-array Number n)))
      reified (.toArray strings
                        (reify java.util.function.IntFunction
                          (apply [_ n] (make-array String n))))
      linked-out (.toArray (java.util.LinkedList. [1 2])
                           (fn [n] (object-array n)))
      failure (try
                (.toArray a (fn [n] (make-array String n)))
                (catch ArrayStoreException _ :array-store))]
  [(= (class out) (Class/forName "[Ljava.lang.Number;"))
   (= (class reified) (Class/forName "[Ljava.lang.String;"))
   (= (class linked-out) (Class/forName "[Ljava.lang.Object;"))
   (mapv vec [out reified linked-out])
   @calls
   failure])
;; => [true true true [[1 2] ["1" "2"] [1 2]] [0] :array-store]
```

Render the class checks as `(= (class out) (Class/forName "[Ljava.lang.Number;"))` and the corresponding String/Object names so the expected EDN contains only booleans and values. Also retain the Task 1 clone row unchanged.

- [ ] **Step 2: Run the corpus and verify only the new behavior fails**

Run: `make corpus`
Expected: FAIL for `toArray(IntFunction)` with the existing cast to `Object[]`; all pre-existing array overload rows still pass.

Run: `make certify`
Expected: JDK 21 certifies the new expected values, including `ArrayStoreException`.

- [ ] **Step 3: Delegate ArrayList's conversion to the shared helper**

In `host/chez/java/host-static-classes.ss:608`, replace the direct `jcoll-to-array` call with:

```scheme
(cons "toArray" (lambda (self . args) (cd-to-array (al->list self) args)))
```

Because `linkedlist-methods` appends `arraylist-methods`, both classes use the same default conversion. No edit to `jcoll-to-array` or `cd-to-array` is needed.

- [ ] **Step 4: Run focused verification**

Run: `make corpus && make certify && make hostarity && make unit`
Expected: all commands PASS, including prior `toArray` reuse, growth, nil, and array-store cases.

- [ ] **Step 5: Run the full Jolt gate**

Run: `make ci`
Expected: PASS with a complete gate receipt. Investigate only failures caused by this change; report unrelated pre-existing failures separately.

- [ ] **Step 6: Review the final diff and commit**

Check that only the intended Scheme and corpus files changed and generated logs or receipts are not staged.

```bash
git diff --check
git status --short
git add host/chez/java/host-static-classes.ss test/chez/corpus.edn
git commit -m "Support ArrayList toArray generator overload"
```
