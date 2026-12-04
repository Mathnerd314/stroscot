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

## What it is not

A toy, not a compiler. No loops, no functions, no heap aliasing
beyond the `free n` pairing, and the "use" of a node is any mention
of it. The point is the shape of the argument: the destructor
question is a CPA reachability / liveness question on the CFA, and
once it is answered that way, the `free` calls fall out of the
transform — they are not written by hand.
