# Demo: explicit frees, inserted by analysis

For the Friday Coffee Compiler Club — a demo Allan can show Cliff.
Everything here is real: the frees were inserted by the CPA analysis in
`../prototype/`, the C was compiled with `gcc -Wall -Wextra`, and the
programs were actually run. Nothing is mocked.

## Rebuild and run

```sh
cd docs/knowledge/demo
python3 emit_c.py     # regenerate the C from the toy transform
./build.sh            # gcc -Wall -Wextra -O0 -g  ->  linked_list cab_bac tree
./run_all.sh          # rebuild + run everything + re-render SVGs + regenerate demo.html
```

Or one program at a time:

```sh
./linked_list
./cab_bac 1    # input true  -> bac
./cab_bac 0    # input false -> cab
./tree
```

Open `demo.html` in a browser for the assembled presentation.

## What each file is

| File | What it is |
|---|---|
| `emit_c.py` | Source-to-source transform: toy program -> `destructor_toy.transform()` (CPA live→dead frontier) -> real C. The free orders come from the verified toy transform, never hand-edited. Also writes the CFG DOT diagrams. |
| `linked_list.c` | Generated. Doubly-linked list, 3 nodes, links both ways; frees `d3, d2, d1` after the print. |
| `cab_bac.c` | Generated. Destructor-order example; `bac` on input true, `cab` on false. |
| `tree.c` | **Hand-written**, not generated — the toy parser has no functions/loops. Binary tree built by a factory and returned; freed post-order after the traversal. Shaped by the same CPA reasoning; see its header comment. |
| `track.h` / `track.c` | malloc/free accounting: counts allocs/frees, aborts on double free or free of an untracked pointer, `atexit` report asserts `allocs == frees`. **This is the leak check** — no valgrind is installed on this machine. |
| `dtor.h` | The toy destructors in C: a destructor is a heap object; `dtor_free` runs its action (print a label / free its node) and frees the destructor itself, so destructors are counted too. |
| `build.sh` / `run_all.sh` | Build, and rebuild + run + capture outputs + re-render + regenerate the page. |
| `gen_page.py` | Generates `demo.html` from the real `.c` sources and captured outputs. |
| `demo.html` | The assembled demo page: framing, source, transformed C, real run output, counts, graphs. |
| `*_cfg.dot` / `*_cfg.svg` | Control-flow / free-frontier diagram per program (DOT, rendered with graphviz `dot`). |
| `son_*.svg` | Sea-of-Nodes before/after graphs, rendered from `../prototype/son_*.dot` with `dot -Tsvg`. Free nodes are red in the after-graphs. |
| `*.out` / `*.track` | Captured real run output and alloc/free counts. |

## Verified results (this run)

| Program | Real output | allocs | frees |
|---|---|---|---|
| `linked_list` | `1 2 3`, then `free Node(3), Node(2), Node(1)` | 6 (3 nodes + 3 destructors) | 6 |
| `cab_bac 1` | `b a c` (bac) | 2 | 2 |
| `cab_bac 0` | `c a b` (cab) | 2 | 2 |
| `tree` | inorder `4 2 5 1 3`, then `free Node(4), Node(5), Node(2), Node(3), Node(1)` | 5 | 5 |

Every run ends with `[track] OK: allocs == frees, no double free, no leak`.
Compiled clean under `-Wall -Wextra`. All 9 DOT files render with `dot`
(6 Sea-of-Nodes + 3 CFG diagrams).

## What the demo proves vs what it does not

**Proves:** the CPA live→dead frontier can be computed on real control
flow; the frees inserted at it are exactly the frees a programmer would
write; the resulting C runs correctly with every allocation matched by a
free. It works on the case Rust's borrow checker rejects (doubly-linked
list), on the returned-tree factory pattern, and the destructor order
comes out right on both paths of cab/bac.

**Does not prove / does not claim:**

- The toy parser handles loops or functions — it doesn't. `tree.c` is
  hand-written C shaped by the same CPA reasoning, and is labelled as
  such in the file, the page, and here. There is no Sea-of-Nodes graph
  for the tree yet, for the same reason.
- Region/stack lowering — first pass is alloc/free only. The CPA proof
  is what would later authorize replacing heap+free with a frame slot
  or stack tip; that lowering is not built.
- Separate-compilation summaries — the summary-node design is in
  `../alias-cpa-adaptation.md`, not implemented.
- The leak check is a malloc/free counter, not valgrind (not installed).
  It catches leaks (allocs != frees), double frees (abort), and frees
  of untracked pointers (abort); it does not catch use-after-free or
  out-of-bounds access.
- The C here is a *demonstration* of the transform's output, not a
  Stroscot compiler: the toy language is a handful of statement forms,
  and the emitter maps each one to C by hand.

## Next work (not done here)

1. Sea-of-Nodes graph for the tree program (needs functions in the
   SoN builder).
2. A `FreeNode` in Simple chapter 33 itself, consuming the CPA
   decision (see `../alias-cpa-adaptation.md`).
3. Summary nodes for separate compilation.
4. Region/stack non-escape lowering as the allocator optimization.
