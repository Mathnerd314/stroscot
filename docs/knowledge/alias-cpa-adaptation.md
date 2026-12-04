# Folding Cliff's alias analysis into the CPAchecker destructor algorithm

Companion code: `prototype/alias_cpa.py` (stdlib only, run it:
`python3 prototype/alias_cpa.py` — exit 0, `VERIFICATION PASSED`,
22 checks). It reuses `destructor_toy.py` and `son_free.py`
without modifying them.

Sources: Cliff Click, "Ownership analysis architecture review",
2026-11-23 (`git show 83c4ba3` in SeaOfNodes/Simple; the file was
deleted from the `ch33_wip` head in d9a46e5); Simple chapter 33,
`chapter33/docs/memory-management.md` (Allocation2);
`docs/automatic-memory-management-survey.md`; Stroscot
`docs/Architecture/Verification.md` (CPAchecker);
`docs/LanguageSemantics/AdvancedFeatures/Resource-Management.md`
(the destructor `transform`).

## The problem with the toy as it stood

The toy's CPA state is `(pc, active destructors)` and its free
decision is may/must-use only: free when `could_call(Use)` is
false. That is necessary but not sufficient. It says nothing about
aliases. A program can stop using a destructor's node and still
hold a live pointer to its storage through a field, a saved local,
or a returned reference — and the toy would free it anyway.

Cliff's review states the missing half precisely: the task is
**points-to analysis and reference liveness**, feeding region
inference and safe-storage-reuse checks, and "alias analysis
supplies much of the evidence, but cannot by itself determine when
storage can be reclaimed." This doc folds that half into the CPA
algorithm, as a working prototype.

## Abstract domain

The CPA abstract state is now:

```
(pc, points-to map, live refs, active destructors)
```

- **Points-to map** (flow-sensitive — facts distinguish program
  points, following field contents at a memory version):
  - `vars`: local name → set of abstract objects
  - `fields`: (abstract object, field) → set of abstract objects
  - An abstract object is `(site, recency)` where `site` is an
    allocation site (`alloc:<node_id>`, plus `grow-out:<node_id>`
    for summary-allocated storage) and recency is `MR`
    (most-recent object from that site) or `OLD` (summary of all
    older objects from that site). Non-loop sites only produce MR.
- **Live refs** (backward liveness): the set of locals that may be
  read later, plus the set of field names that may be loaded later.
  Liveness is computed as a separate backward fixpoint and
  consulted at decision time; it is not carried in the forward CPA
  state. That is the split Cliff's review asks for: one account of
  how references and memory change, with separate consumers for
  placement and deletion.
- **Active destructors**: as in the toy (`new` adds, `useForever`
  / `del` / `free` removes).

## Transfer / merge / stop

- **Transfer** per statement kind:
  - `alloc x`: if the site is in a loop, demote the previous MR
    object of that site to OLD everywhere (vars and fields,
    including field *keys*), then `x = {(site, MR)}`.
  - `x = y`: copy the points-to set.
  - `x = y.f`: union the field contents of every possible base.
  - `y.f = z`: strong or weak update (below).
  - `f(args)`: apply the procedure summary (below); no inlining.
  - `new` / `use` / `print` / `input` / `del`: no points-to change
    (they change active destructors, liveness, or nothing).
- **Merge** (same `pc`): join points-to sets by union (vars and
  fields), union active destructors, union liveness.
- **Stop** (coverage): a state is covered if an already-reached
  state at the same `pc` has a superset points-to map (per var and
  per field) **and** a superset active set. A state with a *smaller*
  points-to set is more precise and is not covered by a bigger one
  — coverage goes the same direction as in the toy, but the
  comparison is over the alias facts, not just the destructor set.

## Strong vs weak update

The rule implemented is Cliff's, not the naive one:

> A strong update does NOT require that an object have only one
> pointer to it. It requires that the analysis establish WHICH
> concrete storage cell is overwritten. Several aliases can all
> observe that same overwrite. Conversely, a points-to set
> containing one abstract allocation-site node may represent many
> concrete objects, so "set size one" alone does not justify a
> strong update.

In this prototype the cell is established exactly when the base is
a single **MR** object: the most-recently-allocated object of a
site is one concrete object, whether or not the site is in a loop —
that is what recency abstraction buys. An OLD summary object never
qualifies. When the cell is established, the field is *replaced*
(strong update); otherwise the new value is *unioned* with the old
contents (weak update), and the decision is logged with its reason.

Worked proof in the code (example 1): after `v.buf = next`, the
flow-sensitive field fact is `v.buf = {buf2}` — the old buffer is
forgotten. The flow-*insensitive* union over all program points
(Allocation2-style) is `{buf1, buf2}` and cannot tell that the
field no longer contains `old`. Only flow-sensitivity plus the
strong update can. That is exactly the gap Cliff's review
describes: "`Allocation` accumulates both buffers in the field's
possible contents. `ArrayDelete` then follows memory SSA to recover
that the field no longer contains `old`." Here no second pass is
needed — the flow-sensitive state already knows.

## Recency abstraction

One abstract object per allocation site conflates successive
objects from a loop. The prototype splits each loop site into MR
(newest) and OLD (summary of the rest), demoting on re-allocation.
Example 3 (allocating in a loop, building a list) shows:

- At the print, `head` is the MR object (or the initial object, if
  the loop ran zero times), and `(MR, next)` reaches a separate OLD
  summary object holding all earlier iterations.
- The OLD objects are freeable before the print: no may-use of them
  remains, and `head.next` is never loaded after the loop, so no
  live alias can reach them.
- The MR object is *refused* at the same point: it is live as
  `head` and will be used by the print. The free decision is
  therefore **per abstract object**, not per destructor — a
  loop-site destructor owns two objects with different lifetimes,
  and collapsing them into one decision would lose exactly the
  distinction recency exists to make.
- A control variant where `print head.next.value` follows proves
  the refusal side: the OLD objects are then refused, because a
  live field path reaches them.
- Without recency, MR and OLD collapse into one object that is
  live as `head`, so nothing could be freed at all.

## Procedure summaries

A summary is an incoming → outgoing memory transformation, not a
body to inline:

```
grow(v):  may_change   = [(v, buf)]        # field may be written
          definitely_overwrites = False     # no-growth path keeps it
          may_consume  = [(v, buf)]        # old buffer may be reclaimed
          fresh_site   = "grow-out"        # outgoing buffer's site
```

At a call site the summary is applied as a weak update (the field
may or may not be replaced), and the incoming buffer is recorded
as may-be-consumed. Two consequences are demonstrated (example 2):

- After two `grow(v)` calls, `v.buf` may still hold the original
  buffer, and freeing it is **refused** — with a saved alias live,
  and also with no saved alias at all. Only the summary can lift
  that refusal, not the absence of locals.
- The outgoing buffer may *be* the incoming buffer on the
  no-growth path: the fresh `grow-out` name denotes a possibly
  identical concrete object. A new analysis name must not imply a
  physically distinct allocation — the prototype records the
  may-alias explicitly instead of inventing a second object.
- The contrast case, `grow_def` (a contract that definitely
  overwrites), performs a strong update, and the old buffer is
  then freeable. The summary's contract, not the call count or the
  names, decides the free.

## The free decision

Free `d` at a point iff **both**:

1. **No may-use remains** — the toy's `could_call(Use)`, now
   computed points-to-aware (a `use v.buf` uses whatever `v.buf`
   points to *at that point*, not whatever it pointed to
   syntactically), and
2. **No live alias can reach the storage after this point** — the
   liveness proof. Reachability is computed from live vars,
   following only fields that will actually be loaded in the future.
   A dead local holding the old pointer does **not** block a free.

Example 1 is the demonstration: `old.del()` is safe because the
field was strong-updated away from `old`, `old`'s only remaining
use is the `del` itself, and no live alias reaches `buf1` after it
— while freeing just after `v.buf = next` is refused, because
`old` is still live (its `.del()` is ahead). The two decisions
differ only in liveness, which is the point.

For **arrays** the bar is higher, per Cliff: no alias at all may
survive deletion, live or dead — old access must be proven ended
before physical recycling. The prototype implements this as a
separate `is_array` rule (reachable from *any* root in the state,
not just live ones). Non-array deletion, by contrast, only makes
the slot eligible for reuse under historical-value rules: old
references remain usable and type-safe, and the backing slot must
still outlive those aliases. The prototype's non-array decisions
use the liveness rule; the array rule is implemented but not
exercised by a dedicated example yet (see open items).

## Cliff's proof obligations, mapped to CPA checks

| Storage choice (review) | What must be established | CPA check in the prototype |
|---|---|---|
| Fixed storage in a frame | Size, enough slots for simultaneously needed objects, frame lifetime covering every access | Multiplicity is NOT yet computed (open item). Lifetime = may-use + liveness at the frame exit; slot count needs the per-instance counting the review calls for |
| Growing stack tip | Lifetime compatibility + allocation order compatible with contiguous growth | Recency + the loop analysis: an OLD object retained through a field path blocks reclamation of the tip; ordering constraints are visible as live field paths, not yet as a separate check |
| Recycled non-array slots | Type-safe reuse while old aliases remain valid; backing storage outlives those aliases | Free decision (a)+(b) above; old references remain usable under historical-value rules — the prototype frees the *destructor*, the slot's reuse is a lowering concern |
| Recycled arrays | No usable access to the old array survives deletion | `is_array` rule: no alias reachable from any root |
| Require a rewrite | Analysis cannot establish a supported arrangement | REFUSE decisions, each with its reason (live alias, may-use remains, weak update) — the rewrite is requested, not silently approximated |

## What the CPA state carries that Allocation2's Site/Ref discard

Cliff's diagnosis of the current code: "we discard information in
one analysis and reconstruct it in another," with two reference
representations (`Site` and `Ref`), two resolution mechanisms, and
two forms of call substitution, bridged by `arrayOwned`, outgoing
call versions, and loop-entry versions. The prototype carries, in
one state, what those two representations split apart:

- **Flow-sensitive field contents** — Allocation2's `H(Site,
  field)` is flow-insensitive (union of everything stored into a
  field); the CPA state keeps field contents per program point, so
  a strong update's forgetting survives instead of being
  reconstructed later by following memory SSA (the `ArrayDelete`
  recovery the review describes).
- **Reference liveness** — Allocation2 has no liveness; the
  review's "no aliases is stronger than needed" has nowhere to
  live in it. The CPA state pairs every points-to fact with the
  liveness fact that decides whether it matters.
- **Recency** — Allocation2 notes recency as "an optional future
  precision improvement"; here MR/OLD is in the abstract object
  itself, so loop iterations are distinguishable in the state
  rather than recovered by loop-entry versions.
- **Call summaries as memory transformations** — instead of two
  forms of call substitution, one summary shape (may-change /
  definitely-overwritten / may-consume / fresh site) applied at
  the call site, with the may-alias between outgoing and incoming
  made explicit.

What the prototype does *not* do, and Allocation2 does: it has no
interprocedural analysis over real call graphs, no separate
compilation, no escape analysis, and no storage selection. It is a
single-procedure CPA with hand-written summaries for `grow` — the
place where the alias facts and the lifetime proof meet, not a
replacement for Allocation2.

## What remains open

- **Procedure summaries across real calls.** Summaries here are
  hand-written. Deriving them from callee bodies (fields that may
  change vs definitely overwritten, storage that may be consumed,
  returned refs, preconditions/guarantees) is the next step, along
  with matched call/return paths (a shared callee's return must not
  be connected to arbitrary callers).
- **Loop-entry versions.** The prototype's recency demotion is a
  transfer-step rule; Cliff's loop versions and the interaction
  with loop-carried field contents at the loop head need the same
  treatment at the join, not only at the allocation.
- **Array deletion proof, exercised.** The `is_array` rule is
  implemented; no example yet demonstrates an array being refused
  and then freed after the last access is proven ended.
- **Multiplicity / slot counting.** One allocation site can produce
  arbitrarily many simultaneously needed objects; the prototype
  proves *when* objects die, not *how many* are live at once. The
  fixed-storage proof obligation needs that count.
- **Frame / LCA lifetimes.** The free decision is per program
  point; mapping those points onto containing frames (function
  activation, loop iteration, SESE region) and their cleanup
  boundaries is not done here.
- **Lowering.** The prototype decides frees; it does not insert
  them into a SoN graph. The `Free` node from `son_free.py`
  (`[ctrl, mem, ptr(New)]`) is the intended consumer: the CPA
  decision supplies the insertion point, the points-to map supplies
  the `ptr` input, and the liveness proof is what authorizes the
  node to exist at all.
- **Strong-update soundness at joins.** MR is treated as a
  singleton per path; a store on a path whose MR came from a join
  of two different concrete objects is handled soundly here only
  because each path's MR is one object — the join case for
  *different* MR objects across paths deserves an explicit proof
  obligation in the doc for the Java port.

## Verification (run `python3 prototype/alias_cpa.py`)

22 checks, all passing, exit 0:

1. **Cliff's tiny example** — strong update forgets `old` from
   `v.buf` (flow-sensitive `{buf2}` vs flow-insensitive
   `{buf1, buf2}`); `old.del()` is FREE; freeing just after the
   store is REFUSED (`old` still live).
2. **Two grows** — weak update keeps the incoming buffer in
   `v.buf`; free REFUSED with a saved alias live, REFUSED again
   with no saved alias, FREE under the definitely-overwriting
   `grow_def` contract.
3. **Loop allocation** — MR vs OLD split; OLD freeable before the
   print, MR refused there, both freeable after; the
   `head.next.value` variant refuses OLD until after that print.
4. **Regression** — the alias-aware CPA reproduces the toy's free
   orders exactly: cab/bac `then: [b, a], else: [a, b]`, linked
   list `[d3, d2, d1]`, with the toy still running `bac` / `cab`
   and `1, 2, 3, free Node(3), Node(2), Node(1)` with no leak.

## Decisions — Allan, Dec 3, 2026, 22:32 MST

- **Separate compilation: a summary node.** Look at the CFG and make a
  summary node per compilation unit / procedure — incoming→outgoing memory
  transformation (fields may-change vs definitely-overwritten, storage that
  may be consumed, returned refs, preconditions/guarantees). Lifetime facts
  survive through the summary, not through re-analysis.
- **Array deletion: Cliff's custom semantics are zeroing.** Per
  `memory-management.md` §5, "zero first, optimize later": deletion clears
  ALL fields, references and scalars, including final fields; bulk zeroing
  is the initial implementation. Between deletion and reuse a stale
  non-array reference sees zeroed fields and stays type-safe/readable, so
  deletion does not by itself end the backing slot's lifetime. Arrays are
  stricter: physical recycling / header reuse needs proof of no usable
  stale access first. The CPA free insertion avoids stale access by
  construction — a free is inserted only where no usable future reference
  remains, so no stale access can occur at the frontier; the array case
  just uses the stricter proof.
- **Lowering, first pass: just alloc/free.** No region/stack lowering yet.
  Get more complex later with region / stack non-escape analysis, where
  the CPA proof authorizes replacing heap+free with a frame slot or stack
  tip.
- **Diagnostics: error if the program is too complex.** No elaborate
  rewrite paths for the toy — if the CPA cannot prove a lifetime, the
  compiler errors. Sufficient for the demo; richer diagnostics later.

## Stack escape and region analysis — Allan, Dec 3, 2026, 22:45 MST

Implemented in `prototype/stack_region.py` (stdlib only, 95 checks,
exit 0).  The goal: malloc/free is the *default* in Stroscot, and
this pass removes malloc/free where it is provably safe, replacing
them with stack allocation or region allocation.  The allocators are
the optimisation, not the correctness story — the opposite default
from Cliff's Simple, which defaults to stack/region.  The decision
procedure is nevertheless Cliff's storage-selection tree
(`memory-management.md` §4), because the facts that justify a
decision are the same either way.

### Escape: definition

A site escapes its frame iff its object can be reached after the
frame ends.  Roots: returned from the procedure, stored into a
global root, passed to an opaque callee.  Then a fixpoint over the
points-to map: an object stored into a field of an escaping object
escapes the same way.  Escape *kind* matters, and the decision
depends on it:

- escapes via **return** → lifetime lifting: the object is
  allocated in the *caller's* region (the hole passed down), not
  on the heap.  The factory's summary node carries the returned
  graph (returned objects + field facts at the return point); the
  factory's internal locals do not leak.
- escapes via **global / opaque callee** → stays heap, freed at
  the CPA frontier if one exists.
- stored into / reachable from an object of **unknown provenance**
  → undecidable.  Per the diagnostics decision (error if too
  complex), the compiler errors — UNSUPPORTED, no C emitted.

### Region formation

Sites are grouped by a common lifetime boundary:

- **frame region** — non-escaping sites whose lifetimes end
  at/before frame exit (e.g. the growing array's open tip).
- **loop region** — a loop site's objects accumulate (each
  iteration's object survives into the next via the chain) and the
  region resets at the loop-exit frontier, after the last use.
- **iteration region** — a loop site whose *every* object (MR and
  OLD) is dead inside the body: the region resets at the end of
  each iteration.
- **caller region** — a factory's sites, reclaimed at the caller's
  frontier after its last use.

### Decision table (per site, with reasons)

| decision | §4 candidate | required facts |
|---|---|---|
| FIXED_SLOT | fixed slot in the LCA frame | known size, singleton relative to the frame, lifetime within the frame |
| OPEN_TIP | grow at an available open tip | dynamic size (unknown length), non-escaping |
| REGION | region allocation, reclaimed at its boundary | non-singleton (loop site) or grouped; boundary = iteration end or loop exit |
| CALLER_REGION | region allocation, region owned by the caller | escapes via return |
| HEAP | free-list/buddy — keep heap + free | escapes via global / opaque callee, or no freeable point found |
| UNSUPPORTED | no plan justified — error | unknown provenance |

"Another growth stack" (competing live growth obstructing one tip)
is a rule, not yet exercised: two live open tips get a second
region buffer.

### The iteration-region check, and a wrong turn

The first attempt judged "dead inside the body" on a
cut-backedge (one-iteration) view.  That is wrong: cutting the
body -> while edge also severs the path body -> while -> exit, so
a site whose objects are used *after* the loop (via the head)
wrongly looked dead inside the body — the accumulating loop was
misclassified as an iteration region.  The correct check is a BFS
over the *full* CFG from the candidate point: a use of the site's
objects reachable without first passing an allocation of the same
site means the objects are still live; an allocation blocks the
search, because uses beyond it are uses of a *fresh* object.  A
return of a variable holding the site's objects counts as a use.
This is the per-instance liveness proof (MR vs OLD), not a
per-site one — exactly the distinction recency abstraction exists
to make.

### What the CPA state already supplied vs what was added

Supplied: flow-sensitive points-to, strong/weak update, recency,
liveness, the free decision.  Added: the escape fixpoint over the
points-to map (with escape kinds), the per-site frontier via
`decide_free_objs` plus the BFS dead-after-reallocation check,
region formation by boundary, the ProcSummary node (one node per
procedure: returned objects + field facts at the return point,
applied at the call site through a `factorycall` transfer hook),
an `opaque` hook (unknown provenance) with weak updates on
unknown bases, and the C lowering (stack locals, bump region with
poison-on-reset so a use after reset is observable).

### Lowering, first pass

Stack locals for FIXED_SLOT; a bump allocator (`../demo/region.h`,
`../demo/region.c`) with an explicit reset at the boundary for
REGION / OPEN_TIP / CALLER_REGION; tracked malloc/free retained
for HEAP.  Region reset poisons the buffer (debug aid).  No
region/stack non-escape lowering beyond this yet.

### Verification (run `python3 prototype/stack_region.py`)

95 checks, all passing, exit 0.  Per-site decisions, all as
expected:

| program | sites | decisions |
|---|---|---|
| doubly-linked list | n1, n2, n3 | FIXED_SLOT ×3 — output `1 2 3`, 0 heap allocs |
| cab/bac (both inputs) | a, b | FIXED_SLOT ×2 — output `bac` / `cab` exactly |
| binary tree factory | root, left, right, ll, lr | CALLER_REGION ×5 — output `4 2 5 1 3`, 0 heap allocs |
| loop, per-iteration | t | REGION (iteration) — output `1 1 1 done`, 0 heap allocs |
| loop, accumulating (EX3) | head, m | FIXED_SLOT, REGION (loop) — output `1`, 0 heap allocs |
| growing array | buf | OPEN_TIP — output `grew 5: 0 4`, 0 heap allocs |
| escaping to a global | n | HEAP — output `9 9 free Node(9)`, allocs=2 frees=2 |
| unknown provenance | n | UNSUPPORTED — diagnostic, no C emitted |

Every optimised program compiles clean (`gcc -Wall -Wextra`),
its output matches its heap baseline (modulo `free ...`
bookkeeping lines, which are allocator output, not program
output), and the heap sites balance allocs == frees.

### Findings and what remains

- **Bug found in `../demo/track.c` (not fixed here, out of
  scope):** it never removes a pointer from its dead set on
  realloc, so when glibc returns a just-freed address for the
  next same-size allocation it aborts with a bogus "DOUBLE
  FREE".  The first program to trip it is the loop heap baseline
  (malloc/free of one Node per iteration).  The verifier compiles
  heap baselines against a fixed copy in `/tmp` (one loop added
  to `tracked_malloc`); the demo file itself is untouched and
  should be fixed the same way.
- **Separate-compilation summary node carrying region/escape
  facts.** The factory summary carries the returned graph; it
  does not yet carry the factory's region/escape facts for the
  *caller's* decision (the caller currently re-derives the
  region from the summary's field facts).  The summary should
  carry, per site: escape kind, region, and the frontier.
- **Multiplicity / slot counting for fixed slots.** The
  fixed-slot decision still assumes one live object per site per
  frame; a site that can produce several simultaneously live
  objects in one frame needs a count, not just a singleton test.
- **Growing-array tip.** The open-tip decision is implemented
  for one dynamic array; competing live growth (two open tips,
  the "another growth stack" row) has a rule but no exercised
  program.
- **Lowering.** The SoN `Free` node is still the consumer for
  heap sites; stack/region sites need the corresponding SoN
  representation (a frame slot / region destination on the New
  node), and the region reset needs a node on the control chain
  at the boundary.
