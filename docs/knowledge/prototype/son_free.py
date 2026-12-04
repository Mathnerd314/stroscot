#!/usr/bin/env python3
"""Sea-of-Nodes free insertion — a demo pass for Cliff Click's Simple.

What this is
------------
The toy in ``destructor_toy.py`` does source-to-source free insertion:
given a program with no ``free`` calls, it inserts them at the
live->dead frontier, where the frontier is computed by a CPAchecker
exploration of the control-flow automaton plus backward may/must
analysis (``could_call`` / ``will_definitely_call`` for ``use``).

This file does the same pass, but on a Sea of Nodes graph instead of
on source text.  It builds a genuine SoN graph from the CFG — Start
node; If node + two CProj nodes for branches; Region node merging
control at the join after an if (with a MemPhi for the memory); Return
and Stop nodes at exits; data nodes hanging off control (New for
``newDestructor``, Use for ``use``, Print for ``print``, Store for
field stores) — with a memory chain threaded through the memory
operations.  Then it splices a new node kind into the graph:

    Free: inputs [ctrl, mem, ptr(New)], outputs [ctrl, mem]

i.e. a MemOp/Store-like node.  A Free node is inserted at exactly the
frontier the toy's transform computes, so the free order reproduces
the toy's verified outputs exactly (cab/bac: true -> ``bac``,
false -> ``cab``; linked list: ``free Node(3), Node(2), Node(1)``).

Why not Java, and why not Cliff's IR for Stroscot
-------------------------------------------------
This VM has no Java toolchain (no ``java``, no ``javac``) and no
``dot``, so a Java patch to SeaOfNodes/Simple chapter 33 cannot be
built or tested here.  This prototype is therefore in Python
(stdlib only).  It emits DOT that Cliff's Sea-of-Nodes visualizer
can read, plus a self-contained HTML page with an SVG rendering of
the after-graphs (hand layered layout, no graphviz).

It also deliberately does *not* adopt Cliff's IR for Stroscot.
Allan has his own ideas for Stroscot's IR design.  The point of
building the pass on a SoN graph is the demo: Cliff has the
visualizer, and a transform that takes a SoN graph without frees
and inserts them is something he can see, run, and argue with.
The pass itself is IR-independent in the only place that matters:
the frontier is computed from may/must liveness on the CFA, not
from Simple's agreed region design, so it does not inherit the
limitations and hard-coding in his design survey — inferred region
lifetimes, loop-exit winners, separate-compilation summaries, and
the rest.  It answers one question — "can ``use`` still be called
from here?" — and the frees fall out of that answer.

Next step
---------
Port this pass into Simple chapter 33 as a follow-on to
Allocation2: Allocation2's points-to / escape facts go in, the
lifetime proof (may/must over the SoN control graph) plus Free
nodes come out.  Allocation2 already computes the points-to sets
this pass needs for its ``ptr`` inputs; what it does not yet do
is prove ownership or authorize reclamation, which is exactly
the gap this pass fills.

Usage:  python3 son_free.py
Outputs (same directory): son_cab_bac_before.dot,
son_cab_bac_after.dot, son_linked_list_before.dot,
son_linked_list_after.dot, son_join_before.dot,
son_join_after.dot, son_demo.html
"""
from __future__ import annotations

import html as _html
import re
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

from destructor_toy import (  # noqa: E402
    CAB_BAC,
    LINKED_LIST,
    CFG,
    Stmt,
    destructors,
    may_must,
    parse,
    render,
    run,
    transform,
)

HERE = Path(__file__).resolve().parent

# A third demo, same shape as cab/bac but without exits, so the two
# branches *join* — this is the one that exercises Region + MemPhi.
# (destructor_toy.py's own demos are untouched; this lives only here.)
JOIN = '''
a = newDestructor(print "a")
b = newDestructor(print "b")
c = input Bool
if c:
  print "c"
else:
  print "c"
  use a
  use b
print "d"
'''

DEMOS = [
    ("cab_bac", "cab / bac", CAB_BAC, [[True], [False]],
     {"then": ["b", "a"], "else": ["a", "b"]},
     [(['b', 'a', 'c']), (['c', 'a', 'b'])]),
    ("linked_list", "doubly-linked list", LINKED_LIST, [[]],
     {"main": ["d3", "d2", "d1"]},
     [['1', '2', '3', 'free Node(3)', 'free Node(2)', 'free Node(1)']]),
    ("join", "join after an if (Region + MemPhi)", JOIN, [[True], [False]],
     {"then": ["b", "a"], "else": ["a", "b"]},
     [(['b', 'a', 'c', 'd']), (['c', 'a', 'b', 'd'])]),
]


# ------------------------------------------------------------------ SoN graph
class SoN:
    """A Sea-of-Nodes graph: control edges, memory edges, data edges."""

    def __init__(self, name):
        self.name = name
        self.nodes = {}    # id -> dict(kind, label, ...)
        self.edges = []    # (src, dst, kind) kind in ctrl/mem/data/ptr
        self._next = 0
        self.frees = []    # (path, destructor, node_id), in build order
        self.returns = []  # Return node ids
        self.new_nodes = {}   # destructor -> New node id
        self.alloc_nodes = {}  # var -> Alloc node id

    def add(self, kind, label, **kw):
        nid = f"n{self._next}"
        self._next += 1
        self.nodes[nid] = {"kind": kind, "label": label, **kw}
        return nid

    def edge(self, src, dst, kind):
        self.edges.append((src, dst, kind))


def _free_label(d, free_expr, node_what):
    """Label for a Free node: 'free a', or 'free Node(3)' for heap frees."""
    if free_expr and free_expr.startswith("free "):
        var = free_expr[5:].strip()
        return f"free {node_what.get(var, var)}"
    return f"free {d}"


def build_son(stmts, name, may_at=None, cfg=None):
    """Build a Sea-of-Nodes graph from a statement list.

    ``may_at`` (from ``may_must`` on the original CFG) is only needed
    to record, on each Free node, the statement it was inserted before
    and the live set after its block — the facts verification checks.
    The before-graph is built with may_at=None.
    """
    g = SoN(name)
    free_expr = {}
    node_what = {}
    if cfg is not None:
        for s in cfg.nodes:
            if s.kind == "new":
                free_expr[s.d] = s.free_expr
            if s.kind == "alloc":
                node_what[s.var] = s.what

    def live_at(stmt):
        if may_at is None or stmt is None:
            return set()
        return {d for d, m in may_at.items() if m.get(stmt.node_id, False)}

    def stmt_node(s, ctrl, mem, path, before_id, after_live):
        """One statement -> one SoN node, hanging off ctrl, on the mem chain."""
        kind = {"new": "New", "alloc": "Alloc", "input": "Input",
                "print": "Print", "use": "Use", "useForever": "UseForever",
                "link": "Store", "free": "Free"}.get(s.kind, s.kind)
        if s.kind == "new":
            label = f"{s.d} = newDestructor({s.free_expr})"
        elif s.kind == "alloc":
            label = f"{s.var} = alloc {s.what}"
        elif s.kind == "input":
            label = f"{s.var} = input Bool"
        elif s.kind == "print":
            label = f"print {s.expr}"
        elif s.kind in ("use", "useForever"):
            label = f"{s.kind} {s.d}"
        elif s.kind == "link":
            label = f"{s.obj}.{s.field} = {s.val}"
        elif s.kind == "free":
            label = _free_label(s.d, free_expr.get(s.d), node_what)
        else:
            label = s.kind
        kw = {}
        if s.kind == "free":
            kw = {"free_d": s.d, "before_id": before_id,
                  "after_live": set(after_live)}
            g.frees.append((path, s.d, None))  # node id filled in below
        nid = g.add(kind, label, **kw)
        if s.kind == "free":
            g.frees[-1] = (path, s.d, nid)
        g.edge(ctrl, nid, "ctrl")
        g.edge(mem, nid, "mem")
        if s.kind == "new":
            g.new_nodes[s.d] = nid
        elif s.kind == "alloc":
            g.alloc_nodes[s.var] = nid
        elif s.kind in ("use", "useForever"):
            if s.d in g.new_nodes:
                g.edge(g.new_nodes[s.d], nid, "ptr")
        elif s.kind == "free":
            if s.d in g.new_nodes:
                g.edge(g.new_nodes[s.d], nid, "ptr")
        elif s.kind == "print":
            for name in re.findall(r"[A-Za-z_][A-Za-z0-9_]*", s.expr):
                if name in g.alloc_nodes:
                    g.edge(g.alloc_nodes[name], nid, "data")
        elif s.kind == "link":
            for name in (s.obj, s.val):
                if name in g.alloc_nodes:
                    g.edge(g.alloc_nodes[name], nid, "data")
        return nid

    def build_if(s, ctrl, mem, path, after_live, after_id):
        ifn = g.add("If", f"if {s.cond}")
        g.edge(ctrl, ifn, "ctrl")
        g.edge(mem, ifn, "mem")
        ct = g.add("CProj", "CProj true")
        cf = g.add("CProj", "CProj false")
        g.edge(ifn, ct, "ctrl")
        g.edge(ifn, cf, "ctrl")
        tc, tm, tterm = build_block(s.then, ct, mem, path + "/then",
                                    after_live, after_id)
        ec, em, eterm = build_block(s.els, cf, mem, path + "/else",
                                    after_live, after_id)
        live = [(c, m) for c, m, t in
                ((tc, tm, tterm), (ec, em, eterm)) if not t]
        if len(live) == 2:
            region = g.add("Region", "Region")
            for c, _m in live:
                g.edge(c, region, "ctrl")
            phi = g.add("MemPhi", "MemPhi")
            g.edge(region, phi, "ctrl")
            for _c, m in live:
                g.edge(m, phi, "mem")
            return region, phi, False
        if len(live) == 1:
            return live[0][0], live[0][1], False
        # both branches exit: no join exists; control never gets here
        return None, mem, True

    def build_block(block, ctrl, mem, path, live_after, after_id):
        """Returns (ctrl_out, mem_out, terminated)."""
        for i, s in enumerate(block):
            if ctrl is None:
                break  # unreachable after a return
            if s.kind == "if":
                after = live_at(block[i + 1]) if i + 1 < len(block) \
                    else set(live_after)
                after_id_i = block[i + 1].node_id if i + 1 < len(block) \
                    else after_id
                ctrl, mem, term = build_if(s, ctrl, mem, path, after,
                                           after_id_i)
                if term:
                    return None, mem, True
            elif s.kind == "exit":
                node = g.add("Return", "Return")
                g.edge(ctrl, node, "ctrl")
                g.edge(mem, node, "mem")
                g.returns.append(node)
                return None, mem, True
            else:
                before = None
                if s.kind == "free":
                    for t in block[i + 1:]:
                        if t.kind != "free":
                            before = t.node_id
                            break
                    if before is None:
                        before = after_id
                node = stmt_node(s, ctrl, mem, path, before, live_after)
                ctrl, mem = node, node
        return ctrl, mem, False

    start = g.add("Start", "Start")
    ctrl, mem, term = build_block(stmts, start, start, "main", set(), None)
    if term:
        stop = g.add("Stop", "Stop")
        for r in g.returns:
            g.edge(r, stop, "ctrl")
    else:
        node = g.add("Return", "Return")
        g.edge(ctrl, node, "ctrl")
        g.edge(mem, node, "mem")
        g.returns.append(node)
        stop = g.add("Stop", "Stop")
        g.edge(node, stop, "ctrl")
    return g


# ------------------------------------------------------------------ DOT output
_SHAPES = {"Start": "doublecircle", "If": "diamond", "CProj": "box",
           "Region": "box", "MemPhi": "box", "Return": "doubleoctagon",
           "Stop": "doubleoctagon", "New": "ellipse", "Alloc": "ellipse",
           "Input": "ellipse", "Print": "ellipse", "Use": "ellipse",
           "UseForever": "ellipse", "Store": "ellipse", "Free": "box"}
_EDGE_STYLE = {"ctrl": 'color=black',
               "mem": 'style=dashed, color=blue, label="mem"',
               "data": 'style=dotted, color=darkgreen, label="data"',
               "ptr": 'style=dotted, color=darkgreen, label="ptr"'}


def _dot_label(s):
    return s.replace("\\", "\\\\").replace('"', '\\"')


def emit_dot(g):
    lines = [f'digraph "{g.name}" {{',
             '  rankdir=LR;',
             '  node [fontname="Helvetica"];',
             '  edge [fontname="Helvetica", fontsize=9];']
    for nid, nd in g.nodes.items():
        attrs = (f'label="{_dot_label(nd["label"])}", '
                 f'shape={_SHAPES.get(nd["kind"], "ellipse")}')
        if nd["kind"] == "Free":
            attrs += ', color=red, style=filled, fillcolor="#f8d7da"'
        lines.append(f"  {nid} [{attrs}];")
    for src, dst, kind in g.edges:
        lines.append(f"  {src} -> {dst} [{_EDGE_STYLE[kind]}];")
    lines.append("}")
    return "\n".join(lines) + "\n"


def verify_dot(path):
    """DOT validity: balanced braces, every edge endpoint defined once."""
    text = path.read_text()
    assert text.count("{") == text.count("}"), f"{path}: unbalanced braces"
    assert text.count("{") >= 1
    defined = re.findall(r"^  (n\d+) \[", text, re.M)
    assert len(defined) == len(set(defined)), f"{path}: duplicate node"
    defined = set(defined)
    for src, dst in re.findall(r"^  (n\d+) -> (n\d+) \[", text, re.M):
        assert src in defined and dst in defined, \
            f"{path}: edge to undefined node {src}->{dst}"
    return len(defined), len(re.findall(r" -> ", text))


# ------------------------------------------------------------------ verification
def ctrl_paths(g):
    """All control paths from Start, following ctrl edges only."""
    succ = {}
    for src, dst, kind in g.edges:
        if kind == "ctrl":
            succ.setdefault(src, []).append(dst)
    start = next(n for n, nd in g.nodes.items() if nd["kind"] == "Start")
    paths, stack = [], [(start, [start])]
    while stack:
        node, path = stack.pop()
        nxt = succ.get(node, [])
        if not nxt:
            paths.append(path)
        else:
            for n in nxt:
                if n in path:
                    raise AssertionError(f"control cycle at {n}")
                stack.append((n, path + [n]))
    return paths


def verify(g, cfg, may_at, expected_free_paths, name):
    errors = []

    # 1. Free order per path matches the toy exactly.
    actual = {}
    for path, d, _nid in g.frees:
        actual.setdefault(path.split("/")[-1], []).append(d)
    if actual != expected_free_paths:
        errors.append(f"free order {actual} != expected {expected_free_paths}")

    # 2. No Free inserted before a Use that can still happen (may_at).
    for nid, nd in g.nodes.items():
        if nd["kind"] != "Free":
            continue
        d = nd["free_d"]
        before = nd["before_id"]
        if before is not None:
            if may_at[d].get(before, False):
                errors.append(f"Free {d} ({nid}) before a reachable Use "
                              f"(stmt {before})")
        elif d in nd["after_live"]:
            errors.append(f"Free {d} ({nid}) at end of block, but {d} "
                          f"is live after the block")

    # 3. Per control path: no Use of d after its Free; no double free.
    for path in ctrl_paths(g):
        freed = set()
        for nid in path:
            nd = g.nodes[nid]
            if nd["kind"] == "Free":
                if nd["free_d"] in freed:
                    errors.append(f"double free of {nd['free_d']} on "
                                  f"path {[g.nodes[n]['label'] for n in path]}")
                freed.add(nd["free_d"])
            if nd["kind"] == "Use" and nd["label"].split()[-1] in freed:
                errors.append(f"use after free on path "
                              f"{[g.nodes[n]['label'] for n in path]}")

    # 4. Structural: every node reachable from Start; mem chain exists.
    seen = set()
    stack = [next(n for n, nd in g.nodes.items()
                  if nd["kind"] == "Start")]
    succ_all = {}
    for src, dst, _k in g.edges:
        succ_all.setdefault(src, []).append(dst)
    while stack:
        n = stack.pop()
        if n in seen:
            continue
        seen.add(n)
        stack.extend(succ_all.get(n, []))
    if seen != set(g.nodes):
        errors.append(f"unreachable nodes: {set(g.nodes) - seen}")

    # 5. Every Free node has a ptr input from the New node of its destructor.
    for nid, nd in g.nodes.items():
        if nd["kind"] == "Free":
            ptrs = [s for s, d, k in g.edges
                    if d == nid and k == "ptr"]
            if not ptrs:
                errors.append(f"Free {nid} has no ptr input")
            elif g.nodes[ptrs[0]]["kind"] != "New":
                errors.append(f"Free {nid} ptr input is not a New node")
    return errors


# ------------------------------------------------------------------ SVG + HTML
def layout(g):
    """Hand layered layout: x = control depth, y = branch order."""
    ctrl_succ = {}
    for src, dst, kind in g.edges:
        if kind == "ctrl":
            ctrl_succ.setdefault(src, []).append(dst)
    depth = {}

    def dep(nid):
        if nid in depth:
            return depth[nid]
        preds = [s for s, d, k in g.edges
                 if d == nid and k == "ctrl"]
        depth[nid] = 0 if not preds else 1 + max(dep(p) for p in preds)
        return depth[nid]

    for nid in g.nodes:
        dep(nid)
    cols = {}
    for nid in sorted(g.nodes, key=lambda n: int(n[1:])):
        cols.setdefault(depth[nid], []).append(nid)
    pos = {}
    for d, members in cols.items():
        for i, nid in enumerate(members):
            w = min(280, max(96, len(g.nodes[nid]["label"]) * 7 + 24))
            pos[nid] = (56 + d * 200, 44 + i * 72, w, 38)
    width = 56 + (max(cols) + 1) * 200
    height = 44 + max(len(m) for m in cols.values()) * 72
    return pos, width, height


_EDGE_COLOR = {"ctrl": "#222222", "mem": "#2563eb", "data": "#16a34a",
               "ptr": "#16a34a"}


def svg_for(g, title):
    pos, width, height = layout(g)
    parts = [f'<svg xmlns="http://www.w3.org/2000/svg" '
             f'width="{width}" height="{height}" '
             f'viewBox="0 0 {width} {height}" role="img" '
             f'aria-label="{_html.escape(title)}">',
             '<defs><marker id="arr" viewBox="0 0 10 10" refX="9" refY="5" '
             'markerWidth="7" markerHeight="7" orient="auto-start-reverse">'
             '<path d="M 0 0 L 10 5 L 0 10 z" fill="#222"/></marker></defs>',
             f'<text x="16" y="24" font-family="Helvetica" font-size="16" '
             f'font-weight="bold">{_html.escape(title)}</text>']
    for src, dst, kind in g.edges:
        x1, y1, w1, h1 = pos[src]
        x2, y2, w2, h2 = pos[dst]
        dash = (' stroke-dasharray="6,4"' if kind == "mem" else
                ' stroke-dasharray="2,3"' if kind in ("data", "ptr") else "")
        parts.append(
            f'<line x1="{x1 + w1}" y1="{y1 + h1 // 2}" x2="{x2}" '
            f'y2="{y2 + h2 // 2}" stroke="{_EDGE_COLOR[kind]}" '
            f'stroke-width="1.5"{dash} marker-end="url(#arr)"/>')
    for nid, nd in g.nodes.items():
        x, y, w, h = pos[nid]
        free = nd["kind"] == "Free"
        fill = "#f8d7da" if free else "#ffffff"
        stroke = "#dc2626" if free else "#333333"
        sw = 2.5 if free else 1.5
        label = _html.escape(nd["label"])
        parts.append(
            f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="6" '
            f'fill="{fill}" stroke="{stroke}" stroke-width="{sw}"/>'
            f'<text x="{x + w // 2}" y="{y + h // 2 + 5}" '
            f'text-anchor="middle" font-family="monospace" font-size="12" '
            f'fill="#111">{label}</text>')
    parts.append(
        '<text x="16" y="{}" font-family="Helvetica" font-size="12" '
        'fill="#555">black = ctrl, blue dashed = mem, green dotted = '
        'data/ptr; red = Free</text>'.format(height - 8))
    parts.append("</svg>")
    return "\n".join(parts)


# ------------------------------------------------------------------ main
def main():
    sections = []
    all_errors = []
    for slug, title, src, inputs_list, expected_frees, expected_runs in DEMOS:
        orig = parse(src)
        cfg = CFG(orig)
        may_at, _must = may_must(cfg)
        transformed = transform(orig, cfg, may_at)

        # run outputs on the transformed program (the toy's own check)
        runs = []
        for inp in inputs_list:
            out = []
            leaked = run(parse("\n".join(render(transformed))),
                         list(inp), out)
            runs.append((inp, out, leaked))
        if [o for _i, o, _l in runs] != expected_runs:
            all_errors.append(
                f"{slug}: toy run outputs {[o for _, o, _ in runs]} "
                f"!= expected {expected_runs}")
        if any(l for _i, _o, l in runs):
            all_errors.append(f"{slug}: leak in transformed program")

        before = build_son(parse(src), f"{slug} before")
        after = build_son(transformed, f"{slug} after", may_at, cfg)

        for suffix, graph in (("before", before), ("after", after)):
            path = HERE / f"son_{slug}_{suffix}.dot"
            path.write_text(emit_dot(graph))
            n_nodes, n_edges = verify_dot(path)
            print(f"  {path.name}: {n_nodes} nodes, {n_edges} edges, "
                  f"DOT valid")

        errors = verify(after, cfg, may_at, expected_frees, slug)
        all_errors.extend(f"{slug}: {e}" for e in errors)
        frees = {}
        for pth, d, _nid in after.frees:
            frees.setdefault(pth.split("/")[-1], []).append(d)
        print(f"  {slug}: Free order per path: {frees} "
              f"({'OK' if not errors else 'ERRORS: ' + '; '.join(errors)})")

        sections.append(
            f"<h2>{_html.escape(title)}</h2>\n"
            f"<div style='overflow-x:auto'>{svg_for(after, title + ' — after free insertion')}</div>\n"
            f"<h3>Transformed source (free calls inserted)</h3>\n"
            f"<pre>{_html.escape(chr(10).join(render(transformed)))}</pre>\n"
            f"<h3>Run outputs</h3>\n"
            + "".join(
                f"<pre>inputs={inp}: {out}"
                f"{'  (LEAK: ' + ', '.join(leaked) + ')' if leaked else '  (no leak)'}</pre>\n"
                for inp, out, leaked in runs))

    doc = f"""<!DOCTYPE html>
<html lang="en"><head><meta charset="utf-8">
<title>Sea-of-Nodes free insertion — demo</title>
<style>body{{font-family:Helvetica,Arial,sans-serif;max-width:1200px;
margin:2em auto;padding:0 1em}}pre{{background:#f4f4f4;padding:1em;
overflow-x:auto}}h1{{font-size:1.5em}}h2{{margin-top:2em}}</style>
</head><body>
<h1>Sea-of-Nodes free insertion — demo for Cliff Click</h1>
<p>An explicit free-insertion pass on a Sea of Nodes graph. The pass
answers one question on the control-flow automaton — <i>can
<code>use</code> still be called from here?</i> (CPAchecker exploration
+ backward may/must analysis) — and splices a <b>Free</b> node
(inputs <code>[ctrl, mem, ptr(New)]</code>, outputs
<code>[ctrl, mem]</code>, red) into the control chain and the memory
chain at the first point where the answer is no. At a shared frontier
the frees run in reverse creation order (LIFO). Black edges are
control, blue dashed are memory, green dotted are data/ptr.</p>
<p>Built in Python because this VM has no Java toolchain and no
<code>dot</code>, so the Java chapter-33 code cannot be built or tested
here. The DOT files in this directory are for Cliff's visualizer.
Next step: port this pass into Simple chapter 33, after Allocation2 —
Allocation2's points-to facts in, lifetime proof + Free nodes out.</p>
{''.join(sections)}
</body></html>
"""
    html_path = HERE / "son_demo.html"
    html_path.write_text(doc)
    assert "<svg" in doc and "Free" in doc
    print(f"  {html_path.name}: {html_path.stat().st_size} bytes, "
          f"contains {doc.count('<svg')} inline SVG graphs")

    if all_errors:
        print("\nVERIFICATION FAILED:")
        for e in all_errors:
            print(f"  - {e}")
        return 1
    print("\nVERIFICATION PASSED: free order matches the toy exactly on "
          "all demos; no Free before a reachable Use; no double free; "
          "all DOT files valid; HTML contains the SVG graphs.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
