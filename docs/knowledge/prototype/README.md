# Destructor toy — source-to-source demo

Run: `python3 destructor_toy.py` (stdlib only, no dependencies).

## What it does

1. **Parse** a tiny program. No `free` calls in the source at all.
2. **Build the CFG** — the control-flow automaton from
   `docs/Architecture/Verification.md`.
3. **Explore it with the CPAchecker algorithm** — transfer / merge /
   stop operators, reachable abstract states `(pc, active destructors)`,
   coverage check stops exploration of a covered state.
4. **Answer `could_call(Use)` / `will_definitely_call(Use)`** by
   backward may / must analysis over the CFG.
5. **Source-to-source transform**: insert `free` calls at the
   live→dead frontier — the first point where it is statically known
   that `use` will not be called again. At a shared frontier, frees
   run in reverse creation order (LIFO).
6. **Run the transformed program** in the tiny interpreter, which
   raises on double free and reports leaks.

## Demos

1. **cab / bac** — the worked example from
   `docs/LanguageSemantics/AdvancedFeatures/Resource-Management.md`.
   Two destructors, one conditional use. Transformed:
   - input true: `free b; free a; print "c"` → `bac`
   - input false: `print "c"; use a; free a; use b; free b` → `cab`
   The first is the shared-frontier LIFO case; the second is
   free-after-last-use, in use order.
2. **Doubly-linked list** — nodes with `prev` and `next` links both
   ways, traversed once, then freed in reverse creation order
   (`Node(3)`, `Node(2)`, `Node(1)`), no leak.
   Rust's borrow checker rejects a doubly-linked list with plain
   `&mut` links — two mutable borrows of the same node — so the
   usual Rust code is `Rc<RefCell<Node>>` (runtime checks, refcounting,
   cycles leak unless `Weak` is used) or `unsafe`. Here there is no
   borrow checker: nodes are plain values, links go both ways, and
   the destructor analysis inserts the frees.

## Next: Cliff Click's Simple

The obvious next language is Cliff Click's Simple
([SeaOfNodes/Simple](https://github.com/SeaOfNodes/Simple)) — a small,
strongly-typed imperative language with control flow, built as a
Sea-of-Nodes compiler tutorial (Java repo most complete, 24 chapters:
control flow ch. 5, loops ch. 7–8, memory ch. 10). That is the
baseline this needs: an imperative language with control flow, nothing
more. And if Cliff is interested in implementing the destructor
analysis in Simple, he will solve the problems Allan knows are in
this toy — the hard parts are the compiler ones, not the analysis
idea. Open question before porting: which chapter is the right base,
and whether Simple has the heap / struct features a linked-list demo
needs.

### Chapter 33 — the interesting branch

The interesting chapter is the work-in-progress `ch33_wip` branch
(head `ddab8b8`, Dec 3, 2026, "restructure parsing vs loading").
It has a 1,249-line automatic-memory-management survey
(`docs/automatic-memory-management-survey.md`) with an agreed base
design (2026-11-17: inferred regions, borrowing, allocation-destination
inference, `new T(args)` infers placement, `new(destination) T(args)`
selects a region), and a current implementation, Allocation2, that
runs after Opto and computes allocation-site points-to sets, reference
field relationships, escapes, and incoming field counts — but does
*not* yet prove ownership, choose frame lifetimes, lower a storage
policy, or implement recycling. The earlier allocation planner and
deletion checker were removed in the Nov 28–30 Allocation2 redo.

That gap is exactly what the destructor / CPA analysis would fill:
Allocation2 gives the points-to facts; the CPA analysis would give
the lifetime proof (could / will `use` be called again?) that
authorizes reclamation. Implementing on his branch is an option,
not yet decided — the branch is moving fast, and a separate pass on
top of Allocation2's facts may be safer than landing inside a WIP
redesign.

One more convergence: the survey says to compare candidates using
deliberately troublesome programs, including "a returned tree, a
doubly linked graph" — the same doubly-linked demo this toy uses.

## What it is not

A toy, not a compiler. No loops, no functions, no heap aliasing
beyond the `free n` pairing, and the "use" of a node is any mention
of it. The point is the shape of the argument: the destructor
question is a CPA reachability / liveness question on the CFA, and
once it is answered that way, the `free` calls fall out of the
transform — they are not written by hand.
