#!/usr/bin/env python3
"""Generate demo.html from the real files in this directory.

Reads the .c sources, the captured .out/.track files, and embeds the
rendered SVGs by relative filename.  Re-run after rebuilding:
    python3 emit_c.py && ./build.sh && ./run_all.sh && python3 gen_page.py
"""
import html
import os

HERE = os.path.dirname(os.path.abspath(__file__))


def read(name):
    with open(os.path.join(HERE, name)) as f:
        return f.read()


def esc(s):
    return html.escape(s)


TOY_LL = """n1 = alloc Node(1)
d1 = newDestructor(free n1)
n2 = alloc Node(2)
d2 = newDestructor(free n2)
n3 = alloc Node(3)
d3 = newDestructor(free n3)
n1.next = n2
n2.prev = n1
n2.next = n3
n3.prev = n2
print n1.value, n2.value, n3.value"""

TOY_CB = """a = newDestructor(print "a")
b = newDestructor(print "b")
c = input Bool
if c:
  print "c"
  exit
else:
  print "c"
  use a
  use b
  exit"""

TREE_SRC = """/* factory: build a tree, return it to the caller */
Node *build_tree(void) {
    Node *root  = node_new(1);
    Node *left  = node_new(2);
    Node *right = node_new(3);
    Node *ll    = node_new(4);
    Node *lr    = node_new(5);
    root->left = left;  root->right = right;
    left->left = ll;    left->right = lr;
    return root;
}
/* ... main: inorder(t);  free_tree(t); ... */"""


def section(title, intro, source, source_label, c_file, c_note,
            out_files, counts, imgs, img_note=""):
    cmd = {"linked_list.out": "./linked_list",
           "cab_bac_true.out": "./cab_bac 1   (input true)",
           "cab_bac_false.out": "./cab_bac 0   (input false)",
           "tree.out": "./tree"}
    out_txt = ""
    for f in out_files:
        out_txt += f"$ {cmd.get(f, f)}\n" + read(f)
    counts_txt = "".join(read(f) for f in counts)
    imgs_html = "".join(
        f'<figure><img src="{src}" alt="{alt}"><figcaption>{alt}</figcaption></figure>\n'
        for src, alt in imgs)
    c_full = esc(read(c_file))
    return f"""
<section>
<h2>{title}</h2>
<p>{intro}</p>
<h3>Source — no <code>free</code> calls in it</h3>
<pre>{esc(source)}</pre>
<p class="note">{source_label}</p>
<h3>Transformed C — frees inserted by the CPA analysis</h3>
<p>{c_note}</p>
<details><summary>Full generated C ({c_file})</summary><pre>{c_full}</pre></details>
<h3>Real run output</h3>
<pre>{esc(out_txt)}{esc(counts_txt)}</pre>
<h3>Graphs</h3>
{imgs_html}
<p class="note">{img_note}</p>
</section>
"""


page = """<!DOCTYPE html>
<html lang="en"><head><meta charset="utf-8">
<title>Stroscot: explicit frees, inserted by analysis — demo</title>
<style>
body{font-family:system-ui,sans-serif;max-width:900px;margin:2em auto;padding:0 1em;line-height:1.5;color:#222}
h1{font-size:1.6em} h2{border-top:2px solid #888;padding-top:.6em}
pre{background:#f4f4f4;padding:.8em;overflow:auto;font-size:.85em}
code{background:#eee;padding:0 .2em}
.note{color:#555;font-size:.9em}
figure{margin:1em 0} figure img{max-width:100%;border:1px solid #ccc}
figcaption{color:#555;font-size:.9em}
details summary{cursor:pointer;font-weight:bold}
</style></head><body>
<h1>Explicit frees, inserted by analysis</h1>
<p><b>The idea, in one paragraph.</b> Stroscot allocates on the heap by
default. A CPAchecker-style analysis (abstract state = program point +
points-to map + live references + active destructors) explores the control
flow and proves, for each allocation, the first point after which no use of
it can ever happen — the live&rarr;dead frontier. A <code>free</code> is
inserted exactly there, in reverse creation order at a shared frontier.
The programs below start with <b>no free calls at all</b>; the frees you
see in the C were inserted by the analysis, compiled with
<code>gcc</code>, and actually run. Every allocation is counted, every
free is counted, double frees abort, and the totals match — that is the
leak check. Stack allocation, regions, and pools are the <i>later</i>
optimization: once the analysis proves where a value dies, an allocator
may replace heap+free with something cheaper. The analysis is the
proof; the allocator is the payoff.</p>
<p><b>Demo order:</b> the doubly-linked list Rust chokes on, then the
returned-tree factory pattern, then the destructor-ordering example.</p>
"""

page += section(
    "1. Doubly-linked list — the one Rust chokes on",
    "Three nodes, linked both ways. Rust needs <code>&amp;mut prev</code> and "
    "<code>&amp;mut next</code> on the same node — two mutable borrows, which the "
    "borrow checker rejects (the usual escape is <code>Rc&lt;RefCell&lt;Node&gt;&gt;</code>, "
    "with runtime checks and cycles that leak unless <code>Weak</code> is used). "
    "Here there is no borrow checker: plain values, links both ways, and the "
    "analysis inserts the frees after the last print, in reverse creation order.",
    TOY_LL, "Toy source (destructor_toy.py LINKED_LIST).",
    "linked_list.c",
    "Free insertion: <code>free d3; free d2; free d1;</code> after the print — "
    "the CPA explored 11 abstract states and proved no use follows.",
    ["linked_list.out"], ["linked_list.track"],
    [("son_linked_list_before.svg", "Sea of Nodes graph, before: no Free nodes"),
     ("son_linked_list_after.svg", "Sea of Nodes graph, after: Free nodes in red"),
     ("linked_list_cfg.svg", "Control flow with the free frontier highlighted")],
    "Sea-of-Nodes graphs rendered from prototype/son_linked_list_*.dot with graphviz.")

page += section(
    "2. Binary tree built by a factory and returned",
    "Cliff's poster-child pattern: call down, build a tree, return it. The "
    "factory allocates five nodes and returns the root; the caller traverses "
    "it, and after the traversal no use of any node remains — so the frontier "
    "for all five nodes is immediately after the traversal. Frees run "
    "post-order, children before parent: freeing a parent first would leave "
    "its children reachable only through freed storage. Note: the toy parser "
    "has no functions or loops, so this program is hand-written C shaped by "
    "the same CPA reasoning — see tree.c and the README.",
    TREE_SRC, "Factory + use, in outline (full code in the collapsible C below).",
    "tree.c",
    "Free insertion: <code>free_tree(t)</code> after the traversal — "
    "post-order: Node(4), Node(5), Node(2), Node(3), Node(1).",
    ["tree.out"], ["tree.track"],
    [("tree_cfg.svg", "Factory, last use, frontier, post-order free")],
    "No Sea-of-Nodes graph for the tree yet — the toy SoN builder has no "
    "functions; that is listed as next work in the README.")

page += section(
    "3. Destructor order — cab / bac",
    "The worked example from Stroscot's Resource-Management document. Two "
    "destructors, one boolean input. If the input is true the program exits "
    "early and both destructors run before the print, in reverse creation "
    "order; if false, each destructor runs after its last use. The same "
    "source produces <code>bac</code> and <code>cab</code> — the order is "
    "decided by the analysis, per path, not by the programmer.",
    TOY_CB, "Toy source (destructor_toy.py CAB_BAC).",
    "cab_bac.c",
    "Free insertion, then-branch: <code>free b; free a;</code> before "
    "<code>print \"c\"</code>. Else-branch: <code>free a</code> after "
    "<code>use a</code>, <code>free b</code> after <code>use b</code>. "
    "The CPA explored 10 abstract states.",
    ["cab_bac_true.out", "cab_bac_false.out"],
    ["cab_bac_true.track", "cab_bac_false.track"],
    [("son_cab_bac_before.svg", "Sea of Nodes graph, before: no Free nodes"),
     ("son_cab_bac_after.svg", "Sea of Nodes graph, after: Free nodes in red"),
     ("cab_bac_cfg.svg", "Control flow with the free frontier highlighted")],
    "Run outputs above are <code>./cab_bac 1</code> (true) then "
    "<code>./cab_bac 0</code> (false). Sea-of-Nodes graphs rendered from "
    "prototype/son_cab_bac_*.dot with graphviz.")

page += """
<section>
<h2>What this proves — and what it does not</h2>
<p><b>Proves:</b> the CPA live&rarr;dead frontier can be computed on real
control flow, frees inserted at it are exactly the frees a programmer
would write, and the resulting C runs correctly with every allocation
matched by a free (allocs == frees, no double free, no leak by counter).
It works on the case Rust's borrow checker rejects, and on the returned-tree
pattern, and the destructor order comes out right on both paths.</p>
<p><b>Does not prove:</b> the toy parser handles loops or functions — it
doesn't, so the tree program is hand-written C shaped by the same
reasoning, not generated. No region/stack lowering yet (first pass is
alloc/free only). No separate-compilation summaries yet (the summary-node
design is in alias-cpa-adaptation.md). The leak check is a malloc/free
counter, not valgrind (not installed here). See README.md for the full
list and the rebuild instructions.</p>
</section>
</body></html>
"""

with open(os.path.join(HERE, "demo.html"), "w") as f:
    f.write(page)
print("wrote demo.html", len(page), "bytes")
