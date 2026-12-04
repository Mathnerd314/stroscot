# Finalizer external quotes — 2026-12-03

Status: done, deep probe. First ApplicabilityBridges in the DB.
Seed file: `seed-finalizer-quotes-2026-12-03.sql` (applied to `stroscot-knowledge.db`).
Pre-pass backup: `/tmp/stroscot-knowledge-backup-quotes.db`.
All passages below were read on the primary source page (browser.open, 2026-12-04 UTC)
and are exact quotes, not paraphrase. Haddock backticks are code formatting,
removed in plain-text storage in the DB.

## Counts

| Table | Before | After | Added |
|---|---|---|---|
| source | 14 | 20 | 6 |
| passage | 19 | 29 | 10 |
| claim | 48 | 51 | 3 new, 2 updated unchecked → source-checked |
| claim_link | 15 | 25 | 10 |
| decision_claim | 20 | 24 | 4 |
| applicability_bridge | 0 | 5 | 5 (first in the DB) |
| decision / spec_clause / test / task | 19 / 11 / 6 / 40 | unchanged | — |

`PRAGMA integrity_check` → ok. Rebuild from schema + all three seed files
(finalizer, breadth, quotes) into a temp DB reproduces the live DB counts
exactly for source / passage / claim / applicability_bridge, and the
`pas:haskell-bracket-mask` text is identical.

Finalizer claims: **8 of 8 now source-checked** (was 3 checked, 2 unchecked).
Unchecked claims overall: 24 of 48 → 22 of 51.

## 1. GHC touch# / touchForeignPtr — VERIFIED

Source: GHC base library documentation, base-4.14.1.0, `GHC.ForeignPtr`
— https://downloads.haskell.org/~ghc/8.10.2/docs/html/libraries/base-4.14.1.0/GHC-ForeignPtr.html

> "This function ensures that the foreign object in question is alive at the given place in the sequence of IO actions. In particular withForeignPtr does a touchForeignPtr after it executes the user action."
> — `touchForeignPtr`

> "Hence, touchForeignPtr must be used wherever it has to be guaranteed that the pointer lives on - i.e., has another usage occurrence."
> — `unsafeForeignPtrToPtr`

Bridge `brg:finalizer-ghc-pin` → `spec:finalizer-frontier`, status conditional.
Term mapping: touchForeignPtr pin → still_using(f) pin; ForeignPtr finalizer →
Stroscot finalizer cleanup; "alive at this point in the IO sequence" → "live until frontier".
**Non-transfer, recorded in the bridge:** GHC gives *no* ordering guarantee
between finalizers on separate objects and warns against using touch to express
finalizer dependencies; GHC finalizers may run late / never promptly, in a
separate thread. Stroscot's definite frontier and LIFO at a shared frontier are
stronger than GHC. GHC permits touch inside a finalizer; Stroscot prohibits
self-still_using outright.
Adaptation: compiler computes the frontier from liveness instead of the
programmer placing touches.

## 2. Tofte–Talpin region inference — VERIFIED

Source: Tofte & Talpin, "A Theory of Stack Allocation in Polymorphically Typed
Languages", Technical Report 93/15, Copenhagen, 1993-07-09
— http://elsman.com/mlkit/pdf/93.15.pdf

> "We present a stack-allocation scheme for the call-by-value lambda calculus typed according to Milner’s polymorphic type discipline. All the values a program produces, including function closures, are put into regions at runtime. Regions are allocated and deallocated in a stack-like manner. Region inference and effect inference is used to infer where regions can be allocated and deallocated."
> — Abstract

> "The main result of this report is that region inference is safe, a result which entails that regions really can be deallocated, when region inference says they can."
> — Abstract

Bridge `brg:finalizer-tofte-talpin` → `spec:finalizer-frontier`, status conditional.
Term mapping: region → finalizer lifetime range; letregion allocation/deallocation
→ frontier insertion; region inference (type + effect) → liveness analysis on
imperative CPS CFG.
**Non-transfer:** Tofte–Talpin is for the typed call-by-value lambda calculus
with region-annotated programs; Stroscot has no regions, no region polymorphism,
and cleanups are arbitrary IO, not just freeing a region. Dynamic allocation in
loops and control flow depending on memory are outside the 1993 scheme.
Adaptation: replace region inference with liveness analysis over the Sea-of-Nodes
CFG; frontier is a set of program points, not a letregion scope.

## 3. Rust MIR drop elaboration — VERIFIED (with one sub-gap)

Source: Rust Compiler Development Guide, "Drop elaboration"
— https://rustc-dev-guide.rust-lang.org/mir/drop-elaboration.html

> "One valid model for these rules is to keep a boolean flag (a “drop flag”) for every structural path that is used at any point in the function. This flag is set when its path is initialized and is cleared when the path is moved from. When a Drop occurs, we check the flags for every obligation associated with the target of the Drop and call the associated Drop impl for those that are still applicable. This process—transforming the newly built MIR with its imprecise Drop and DropAndReplace terminators into one with drop flags—is known as drop elaboration."

> "When a local variable goes out of scope (Drop), or when a structural path is overwritten via assignment (DropAndReplace), we check for any drop obligations for that variable or path. Unless that obligation has been released by this point, its associated Drop implementation will be called."

Bridge `brg:finalizer-rust-drops` → `spec:finalizer-frontier`, status conditional.
Term mapping: drop obligation → finalizer liveness obligation; drop flag →
liveness/frontier condition; Drop/DropAndReplace terminators → frontier insertion
points; Static/Dead/Conditional/Open → statically-known / conditional frontier cases.
**Non-transfer:** Rust drops are for values with Drop impls in a lexical scope /
MIR CFG with ownership; Stroscot cleanups are arbitrary IO, not tied to a value's
ownership, and the resource is a pure value with an imperative shadow — no
ownership to track.
Adaptation: use the drop-flag idea as the mechanism for conditional frontiers;
do not import Rust ownership / borrow checking.

**GAPPED — Rust "early drops":** no primary quote was found in this probe.
Searched the Rust Reference, the rustc-dev-guide drop-elaboration page, and
general search; the hits were forum posts and a GitHub commit about temporary
scopes, not a primary statement that values may be dropped early. The
finalizers.md assertion "Same as Rust's early drops" therefore remains an
Allan assertion, not a sourced claim, and is recorded as such in
`clm:finalizer-rust-drops.not_established`. Do not cite it as grounded until a
primary source is found (candidate: Rust Reference, Destructors scope, or
RFC 320, "Non-zeroing dynamic drops", cited by the dev guide — not opened in
this probe).

## 4. C++ destructor placement / reverse-construction — VERIFIED

Sources:
- cppreference.com, "Destructors"
  — https://en.cppreference.com/mwiki/index.php?title=cpp/language/destructor&oldid=172275
- Oracle C++ Compiler documentation, §3.14 "Order of the Destruction of Static Objects"
  — https://docs.oracle.com/cd/E19957-01/816-2459/Ch3.Std.html

> "For both user-defined or implicitly-defined destructors, after executing the body of the destructor and destroying any automatic objects allocated within the body, the compiler calls the destructors for all non-static non-variant data members of the class, in reverse order of declaration, then it calls the destructors of all direct non-virtual base classes in reverse order of construction (which in turn call the destructors of their members and their base classes, etc), and then, if this object is of most-derived class, it calls the destructors of all virtual bases."
> — cppreference, "Destruction sequence"

> "The C++ standard requires that static objects be destroyed in the reverse order of their construction."
> — Oracle, §3.14

Bridge `brg:finalizer-cpp-lifo` → `spec:finalizer-lifo`, status conditional.
Term mapping: C++ destructor order (reverse construction) → Stroscot cleanup
order at a shared frontier (LIFO); construction order → finalizer creation order;
scope exit → frontier point.
**Non-transfer:** C++ order is lexical / scope-based and per-object; Stroscot's
frontier is computed, data-dependent, possibly many points, and a shared frontier
is not a scope exit. C++ destructors must not throw during unwinding
(std::terminate); Stroscot's cleanup-throwing policy is still open (exceptions.md).
Adaptation: adopt LIFO as the ordering rule only; placement comes from
liveness/frontier analysis, not from lexical scope.
Note: the C++ standard itself is paywalled; cppreference + Oracle's statement of
what the standard requires are the best public primary-adjacent sources used here.

## 5. Haskell finally / bracket masking — VERIFIED

Source: GHC base library source, `Control.Exception.Base` (base-4.13.0.0)
— https://downloads.haskell.org/ghc/8.8.1/docs/html/libraries/base-4.13.0.0/src/Control-Exception-Base.html

> "When you want to acquire a resource, do some work with it, and then release the resource, it is a good idea to use 'bracket', because 'bracket' will install the necessary exception handler to release the resource in the event that an exception is raised during the computation. If an exception is raised, then 'bracket' will re-raise the exception (after performing the release)."
> — `bracket` documentation

Implementation, same file (exact code, stored as `pas:haskell-bracket-mask`):

```
bracket before after thing =
  mask $ \restore -> do
    a <- before
    r <- restore (thing a) `onException` after a
    _ <- after a
    return r
```

`finally` is the same pattern (`mask $ \restore -> …`, same file).

Bridge `brg:finalizer-haskell-masking` → `spec:finalizer-frontier`, status conditional.
Term mapping: bracket acquire/release/use → allocate_finalizer / still_using /
cleanup; mask → async-exception masking during cleanup; finally → cleanup runs
even if the body raises.
**Non-transfer:** Haskell bracket/finally are IO-monad combinators with a runtime
masking state; Stroscot cleanups run on the imperative CPS CFG with a dynamic
finalizer stack and unwinder — masking is a runtime property, not a source
combinator. What happens when a cleanup itself throws is explicitly OPEN in
finalizers.md and owned by exceptions.md.
Adaptation: implement masking in the runtime/unwinder (dynamic finalizer stack
pops LIFO under mask), not as a source-level bracket; do not import Haskell's IO
masking state machine.

## What is still missing for critical mass (schema v0.1 §4 checklist)

- SpecClause in final wording: **done** — 3 clauses, adopted.
- Claims grounded in exact Passages: **done for the five precedents** — 8/8
  finalizer claims source-checked, 10 new passages, 5 bridges.
- ApplicabilityBridge per borrowed rationale: **done** — 5 bridges, all conditional,
  each with term mapping, satisfied assumptions, uncovered mismatches, and
  required adaptation.
- Gaps still open, named: **Rust early drops** (no primary quote, see §3);
  **cleanup throwing mid-frontier** (owned by exceptions.md, unwinding policy
  still open); **algorithmic test harnesses TBD** (`test:finalizer-frontier-algo`,
  `test:finalizer-soundness` — prose only, no runner).
- Conformance tests: drafted (`cab`/`bac`, self-ban rejection), no runner yet.
- **Not yet critical mass:** the decision is grounded, but it is not yet
  implementable-and-checkable — the algorithmic tests have no harness, and the
  cleanup-throwing gap is an open decision elsewhere. The next probe should be
  either (a) a primary Rust early-drops quote (Rust Reference destructors scope
  or RFC 320), or (b) the frontier algorithmic test harness, which is what turns
  the grounded decision into a checkable one.
