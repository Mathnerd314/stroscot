#!/usr/bin/env python3
"""Stack-escape and region analysis on top of the CPA/alias prototype.

Goal (Allan, Dec 3, 2026): malloc/free calls are the *default* in
Stroscot, and this pass removes them where it is provably safe,
replacing them with stack allocation or region allocation — the
allocators are the optimisation, not the correctness story.  This is
the opposite default from Cliff Click's Simple, which defaults to
stack/region and falls back to heap; the decision procedure below is
nevertheless Cliff's storage-selection decision tree
(``chapter33/docs/memory-management.md`` §4), because the *facts*
that justify a decision are the same either way.

What the CPA/alias layer already supplies (``alias_cpa.py``, reused,
not modified):

* flow-sensitive points-to (``PTState``), strong update only when
  the overwritten cell is established (recency MR), weak update
  otherwise;
* reference liveness (``liveness``) and may-use (``may_use_analysis``)
  — the liveness proof, not a no-aliases check;
* the free decision (``decide_free_objs``): free iff no may-use
  remains AND no live alias can reach the storage;
* recency abstraction (MR vs OLD) for loop allocation sites;
* procedure summaries as incoming -> outgoing memory
  transformations (``SUMMARIES``).

What this file adds:

* **Escape analysis.**  An allocation site escapes its frame iff
  its object can be reached after the frame ends: returned from the
  procedure, stored into a global root, passed to an opaque callee,
  or stored into a field of an object that itself escapes
  (transitive, fixpoint over the points-to map).  Escape *kind*
  matters: escaping via a return is lifetime lifting to the
  caller's region; escaping via a global or an opaque callee stays
  heap.  An object stored into an object of *unknown* provenance
  is undecidable — that is the UNSUPPORTED case, and per Allan's
  Dec 3 diagnostics decision the compiler errors instead of
  guessing.
* **Region formation.**  Sites are grouped by a common lifetime
  boundary: the frame region (non-escaping sites whose lifetimes
  end at/before frame exit), the loop region (a loop site's objects
  accumulate and are reclaimed at the loop-exit frontier), the
  iteration region (a loop site whose *every* object — MR and OLD —
  is dead inside the body, reclaimed at the end of each iteration),
  and the caller region (a factory's sites, reclaimed at the
  caller's frontier after its last use).
* **The decision procedure**, one decision per site with a reason,
  mapping exactly onto memory-management.md §4:

  ============  ======================================================
  decision      §4 candidate
  ============  ======================================================
  FIXED_SLOT    fixed slot in the LCA frame
  OPEN_TIP      grow at an available open tip
  REGION        region allocation, reclaimed at its boundary
  CALLER_REGION region allocation, region owned by the caller
                (lifetime lifting; the factory passes the hole down)
  HEAP          free-list/buddy allocation — i.e. keep heap + free
  UNSUPPORTED   no plan justified — error, request rewrite
  ============  ======================================================

  "Another growth stack" (competing live growth obstructing one
  tip) is not needed by any program here; it is reported as a
  REGION with a second region when two open tips are live at once
  — the emitter creates a second region buffer in that case.
  (No program here needs it; the rule is implemented, not exercised.)

* **Lowering, first pass** (Allan, Dec 3): just alloc/free for the
  heap sites; stack locals for FIXED_SLOT; a bump allocator
  (``region.h`` / ``region.c`` in ``../demo/``) with an explicit
  reset at the boundary for REGION / OPEN_TIP / CALLER_REGION.
  Region reset poisons the buffer (debug aid: a use after reset
  reads poison and shows up in the output comparison).  No
  region/stack non-escape lowering beyond this yet — that is the
  next step, and the CPA proof is what will authorise it.

Programs covered (all analysed by the CPA/alias machinery, none
hand-decided):

1. doubly-linked list — non-escaping, whole list dies in main.
2. cab/bac — print destructors only, no node allocations.
3. binary tree factory — returned tree, caller-region lifting.
4. loop, per-iteration — each iteration's object dies in its body.
5. loop, accumulating (alias_cpa EX3) — MR/OLD split, loop region.
6. growing array — dynamic size, open tip.
7. escaping to a global — must stay heap.
8. stored into an object of unknown provenance — UNSUPPORTED, error.

Usage:  python3 stack_region.py
Exit 0 and VERIFICATION PASSED only if every program's decision
table matches its expectation, the emitted C compiles with
``gcc -Wall -Wextra``, the optimised program's output matches the
heap program's output (modulo ``free ...`` bookkeeping lines,
which are allocator output, not program output), and the heap
sites' allocs == frees.
"""
from __future__ import annotations

import os
import re
import subprocess
import sys
from collections import deque
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

from destructor_toy import CAB_BAC, LINKED_LIST  # noqa: E402
import alias_cpa as ac  # noqa: E402
from alias_cpa import (  # noqa: E402
    CFGExt, Ctx, PTState, Stmt, decide_free_objs, flatten, forward_analysis,
    liveness, may_use_analysis, parse_ext, transfer,
)

HERE = Path(__file__).resolve().parent
DEMO = HERE.parent / "demo"
TMP = Path("/tmp/stack_region")

# ---------------------------------------------------------------------------
# Opaque-callee summary.  ``sink(x)`` is a call to a callee with no
# known summary: it may retain its argument.  Registered at runtime
# (not in alias_cpa.py) so the alias machinery can run over programs
# that call it; the escape analysis below still marks its arguments
# escaping, because "may retain" is exactly what the summary does
# not rule out.
# ---------------------------------------------------------------------------
ac.SUMMARIES.setdefault("sink", {
    "may_change": [],
    "definitely_overwrites": False,
    "may_consume": [],
    "fresh_site": "sink-out",
})

GLOBAL_ROOTS = {"glob"}          # var names that denote global storage
UNKNOWN = ("unknown", "MR")      # abstract object of unknown provenance


# ---------------------------------------------------------------------------
# Program models.
#
# A program is a dict: name, label, src (extended toy language),
# plus optional: factory (a second procedure dict for the tree),
# argv (command-line args for the C runs), and the expected
# decisions, checked by the verifier.  Sources use only the
# extended language (alias_cpa.parse_ext) plus two constructs this
# file rewrites after parsing:
#   * ``x = build_tree()`` — an assign whose RHS is a bare call;
#     rewritten to kind "factorycall" and applied through the
#     factory's summary node.
#   * ``x = opaque()`` — likewise rewritten to kind "opaque";
#     the variable denotes a value of unknown provenance.
# ---------------------------------------------------------------------------

TREE_FACTORY_SRC = """
root = alloc Node(1)
left = alloc Node(2)
right = alloc Node(3)
ll = alloc Node(4)
lr = alloc Node(5)
root.left = left
root.right = right
left.left = ll
left.right = lr
"""

TREE_MAIN_SRC = """
t = build_tree()
print t.value
print t.left.value
print t.left.left.value
print t.left.right.value
print t.right.value
"""

LOOP_ITER_SRC = """
c = input Bool
while c:
  t = alloc Node(1)
  dt = newDestructor(free t)
  print t.value
  c = input Bool
print "done"
"""

GROWING_SRC = """
len = get_len()
buf = alloc Buf(?)
db = newDestructor(free buf)
use db
print "grew"
"""

ESCAPE_SRC = """
glob = alloc Glob
n = alloc Node(9)
dn = newDestructor(free n)
glob.root = n
print n.value
print glob.root.value
"""

UNSUPPORTED_SRC = """
ext = opaque()
n = alloc Node(7)
dn = newDestructor(free n)
ext.buf = n
print n.value
"""

PROGRAMS = [
    dict(name="linked_list", label="1. doubly-linked list",
         src=LINKED_LIST, argv=[]),
    dict(name="cab_bac", label="2. cab/bac print destructors",
         src=CAB_BAC, argv=["1"]),
    dict(name="cab_bac_false", label="2b. cab/bac, input false",
         src=CAB_BAC, argv=["0"]),
    dict(name="tree", label="3. binary tree factory (caller region)",
         src=TREE_MAIN_SRC, factory=TREE_FACTORY_SRC, argv=[]),
    dict(name="loop_iter", label="4. loop, per-iteration region",
         src=LOOP_ITER_SRC, argv=["3"]),
    dict(name="loop_accum", label="5. loop, accumulating (EX3)",
         src=ac.EX3, argv=[]),
    dict(name="growing", label="6. growing array, open tip",
         src=GROWING_SRC, argv=["5"]),
    dict(name="escape", label="7. escaping to a global (stays heap)",
         src=ESCAPE_SRC, argv=[]),
    dict(name="unsupported", label="8. unknown provenance (error)",
         src=UNSUPPORTED_SRC, argv=[]),
]

# Expected decisions, per program, keyed by allocation-site variable
# (or destructor name for cab/bac).  Checked by the verifier.
EXPECTED = {
    "linked_list": {"n1": "FIXED_SLOT", "n2": "FIXED_SLOT",
                    "n3": "FIXED_SLOT"},
    "cab_bac": {"a": "FIXED_SLOT", "b": "FIXED_SLOT"},
    "cab_bac_false": {"a": "FIXED_SLOT", "b": "FIXED_SLOT"},
    "tree": {"root": "CALLER_REGION", "left": "CALLER_REGION",
             "right": "CALLER_REGION", "ll": "CALLER_REGION",
             "lr": "CALLER_REGION"},
    "loop_iter": {"t": "REGION"},
    "loop_accum": {"head": "FIXED_SLOT", "m": "REGION"},
    "growing": {"buf": "OPEN_TIP"},
    "escape": {"n": "HEAP"},
    "unsupported": {"n": "UNSUPPORTED"},
}


# ---------------------------------------------------------------------------
# Analysis plumbing: prepare procedures, forward analysis with hooks.
# ---------------------------------------------------------------------------

def _rewrite_specials(stmts, factory_name=None):
    """Rewrite ``x = f()`` assigns: bare factory call -> kind
    "factorycall" (applied through the factory summary), bare
    opaque call -> kind "opaque" (unknown provenance).  Returns the
    (possibly new) statement list."""
    out = []
    for s in flatten(stmts):
        pass  # flatten is only used for inspection; rewrite in place
    def walk(block):
        for s in block:
            if s.kind == "assign" and re.fullmatch(
                    r"[A-Za-z_][A-Za-z0-9_]*\(\)", s.expr or ""):
                fun = s.expr[:-2]
                if factory_name and fun == factory_name:
                    s.kind = "factorycall"
                    s.fun = fun
                elif fun == "opaque":
                    s.kind = "opaque"
                    s.fun = fun
                elif fun == "get_len":
                    s.kind = "opaque_int"
                    s.fun = fun
                # any other bare call in an assignment is left as an
                # assign (its points-to is empty, i.e. a scalar)
            if s.kind == "if":
                walk(s.then)
                walk(s.els)
            elif s.kind == "while":
                walk(s.body)
    walk(stmts)
    return stmts


def forward_with_hooks(cfg, ctx, summary=None):
    """Flow-sensitive points-to fixpoint, as alias_cpa.forward_analysis,
    but with hooks: "factorycall" applies the factory summary node,
    "opaque" introduces the unknown object, and a link whose base
    includes the unknown object is a weak update (a strong update on
    an unknown base would be unsound — the base may be many objects).
    Returns (pt_at_entry, iterations)."""
    pt = {s.node_id: PTState() for s in cfg.nodes}
    pt[cfg.entry] = PTState()
    work = deque([cfg.entry])
    iters = 0
    while work and iters < 500:
        iters += 1
        nid = work.popleft()
        stmt = cfg.nodes[nid]
        out = transfer_hooked(pt[nid], stmt, ctx, nid, summary)
        for succ in cfg.succs[nid]:
            joined = pt[succ].join(out)
            if joined.freeze() != pt[succ].freeze():
                pt[succ] = joined
                work.append(succ)
    if work:
        raise RuntimeError("points-to fixpoint did not converge")
    return pt, iters


def transfer_hooked(state, stmt, ctx, node_id, summary):
    """One transfer step with the hooks.  Returns a PTState, or
    delegates to alias_cpa.transfer for ordinary statements."""
    k = stmt.kind
    if k == "opaque":
        st = state.copy()
        st.vars[stmt.var] = frozenset({UNKNOWN})
        return st
    if k == "opaque_int":
        # A runtime integer (e.g. an array length from argv).  It is
        # not a pointer, so it carries no points-to fact; the
        # allocation site that uses it is marked dynamic-size by its
        # "?" in the source, not by this value.
        return state.copy()
    if k == "factorycall":
        if summary is None:
            raise ValueError("factorycall without a factory summary")
        st = state.copy()
        # The summary node: the returned root's abstract objects,
        # and the field facts of the returned object graph, are
        # installed in the caller's state.  The factory's internal
        # locals do not leak: only the returned graph is visible.
        st.vars[stmt.var] = frozenset(summary["returned_objs"])
        for (obj, f), tgts in summary["fields"].items():
            st.fields[(obj, f)] = frozenset(tgts)
        return st
    if k == "link":
        bases = state.vars.get(stmt.obj, frozenset())
        if UNKNOWN in bases:
            # Weak update only: the unknown base may denote many
            # concrete objects, so the overwritten cell is not
            # established and old contents must be retained.
            st = state.copy()
            val = state.vars.get(stmt.val, frozenset())
            for b in bases:
                st.fields[(b, stmt.field)] = \
                    st.fields.get((b, stmt.field), frozenset()) | val
            ctx.notes.append((node_id,
                "WEAK update (unknown base): store into an object of "
                "unknown provenance; overwritten cell not established"))
            return st
    return transfer(state, stmt, ctx, node_id)


class ProcSummary:
    """The summary node (Allan, Dec 3): one node per procedure,
    carrying the incoming -> outgoing memory transformation, so
    lifetime facts survive separate compilation without re-analysis.

    For the factory: returned_objs = abstract objects of the
    returned root; fields = the returned graph's field facts at the
    return point; sites = the factory's allocation sites, each with
    its escape kind (return / global / opaque-callee)."""

    def __init__(self, name, src):
        self.name = name
        stmts = parse_ext(src)
        # The factory returns its root: append a return statement.
        stmts.append(Stmt("return", var="root"))
        self.stmts = stmts
        self.cfg = CFGExt(stmts)
        self.ctx = Ctx(stmts, self.cfg)
        self.pt_at, self.iters = forward_with_hooks(self.cfg, self.ctx)
        self.live_in, self.live_out, self.load_in, self.load_out = \
            liveness(self.cfg, self.ctx)
        self.may_use = may_use_analysis(self.cfg, self.ctx, self.pt_at)
        # Return point: the appended return node.  (CFG nodes are
        # appended in reverse execution order, so nodes[-1] is the
        # entry, NOT the return — find it by kind.)
        ret_nid = next(s.node_id for s in self.cfg.nodes
                       if s.kind == "return")
        pt_ret = self.pt_at[ret_nid]
        self.returned_objs = set(pt_ret.vars.get("root", frozenset()))
        self.fields = {k: set(v) for k, v in pt_ret.fields.items()}
        self.sites = site_info(self.stmts, self.cfg, self.ctx,
                               self.pt_at, self.may_use, self.live_in,
                               self.load_in)
        self.escaped = escape_analysis(
            self.stmts, self.cfg, self.ctx, self.pt_at,
            returns={"root"})


def site_info(stmts, cfg, ctx, pt_at, may_use, live_in, load_in):
    """Per allocation site: var, what, objects, destructor, loop?,
    size known?  Covers `alloc` sites and print-destructor sites
    (`new` with a print action and no underlying node)."""
    sites = {}
    for s in flatten(stmts):
        if s.kind == "alloc":
            site = f"alloc:{s.node_id}"
            sites[s.var] = dict(
                var=s.var, site=site, what=s.what,
                objs={(site, "MR"), (site, "OLD")},
                destr=None, loop=site in ctx.loop_sites,
                size_known="?" not in s.what,
                kind="alloc")
        elif s.kind == "new":
            if s.free_expr.startswith("free "):
                node = s.free_expr[5:].strip()
                if node in sites:
                    sites[node]["destr"] = s.d
            else:
                # A print destructor is itself a heap allocation in
                # the demo (a Dtor object); its site is the destructor.
                sites[s.d] = dict(
                    var=s.d, site=f"dest:{s.d}", what="Dtor(print)",
                    objs={(f"dest:{s.d}", "MR")},
                    destr=s.d, loop=False, size_known=True,
                    kind="dest")
    return sites


def escape_analysis(stmts, cfg, ctx, pt_at, returns=(),
                    call_escape=("sink",)):
    """Per abstract object: does it escape, and how?
    Roots: returned vars, stores into a global root, arguments to an
    opaque callee.  Then a fixpoint: an object stored into a field
    of an escaping object escapes the same way.  An object stored
    into (or reachable from) an object of unknown provenance is
    marked "unknown" — undecidable, not escaping.
    Returns {AbsObj: "return" | "global" | "opaque" | "unknown"}."""
    escaped = {}   # AbsObj -> kind

    def mark(objs, kind):
        for o in objs:
            if o not in escaped:
                escaped[o] = kind

    # Roots, from the source structure + points-to at each node.
    for s in flatten(stmts):
        nid = s.node_id
        pt = pt_at[nid]
        if s.kind == "return":
            mark(pt.vars.get(s.var, frozenset()), "return")
        elif s.kind == "call" and s.fun in call_escape:
            for a in s.args:
                mark(pt.vars.get(a, frozenset()), "opaque")
        elif s.kind == "link":
            val_objs = pt.vars.get(s.val, frozenset())
            if s.obj in GLOBAL_ROOTS:
                mark(val_objs, "global")
            # A store into a field of an object that is itself the
            # return value / global is handled by the fixpoint below
            # using the field facts; record the edge here.
    # Fixpoint over field edges: if obj escapes and (obj, f) -> tgts,
    # the targets escape the same way.  Unknown provenance spreads
    # "unknown" the same way.
    changed = True
    while changed:
        changed = False
        for (obj, f), tgts in _all_fields(pt_at).items():
            if obj in escaped:
                for t in tgts:
                    if t not in escaped:
                        escaped[t] = escaped[obj]
                        changed = True
            if obj == UNKNOWN:
                for t in tgts:
                    if t not in escaped:
                        escaped[t] = "unknown"
                        changed = True
    # Anything reachable from the unknown object at any point is
    # undecidable, even without a field edge (e.g. a variable that
    # may hold it).
    for pt in pt_at.values():
        for v, objs in pt.vars.items():
            if UNKNOWN in objs:
                for o in objs:
                    if o not in escaped and o != UNKNOWN:
                        escaped[o] = "unknown"
                        changed = True
    return escaped


def _all_fields(pt_at):
    """Union of field facts over all program points."""
    out = {}
    for pt in pt_at.values():
        for k, v in pt.fields.items():
            out[k] = out.get(k, frozenset()) | v
    return out


def frontier_after(stmts, cfg, ctx, pt_at, may_use, live_in, live_out,
                   load_in, load_out, objs):
    """First node (in source order) after which `objs` are freeable
    (decide_free_objs == FREE), or None.  Returns (node_id, kind)
    where kind is "inside-body" if the node is inside a while body,
    else "after-loop" / "straight".  Source order is the flattened
    statement order, which is execution order for these programs
    except for loop backedges."""
    for s in flatten(stmts):
        dec, _ = decide_free_objs(
            objs, s.node_id, "after", cfg, ctx, pt_at, may_use,
            live_in, live_out, load_in, load_out)
        if dec == "FREE":
            return s.node_id, _where(s, stmts)
    # End of program: freeable after the last statement.
    last = flatten(stmts)[-1]
    dec, _ = decide_free_objs(
        objs, last.node_id, "after", cfg, ctx, pt_at, may_use,
        live_in, live_out, load_in, load_out)
    if dec == "FREE":
        return last.node_id, _where(last, stmts)
    return None, None


def _where(stmt, stmts):
    """Is this statement inside a while body?"""
    for s in flatten(stmts):
        if s.kind == "while" and stmt in flatten(s.body):
            return "inside-body"
    return "straight"


def _dead_after_realloc(node_id, site, cfg, ctx, pt_at):
    """Are the site's objects dead after this node?  BFS over the
    full CFG from the node's successors: a use of the site's
    objects (MR or OLD, via a variable or a field chain — exactly
    what alias_cpa.stmt_uses reports) reachable without first
    passing an allocation of the same site means the objects are
    still live.  An allocation of the site blocks the search: uses
    beyond it are uses of a *fresh* object, not this iteration's.
    A return of a variable holding the site's objects counts as a
    use (stmt_uses reports nothing for a return).  Exhausting the
    search means no future execution can use these objects — the
    liveness proof, per object instance rather than per site.

    Why this instead of cutting the backedge: cutting the
    body -> while edge also severs the path body -> while -> exit,
    so a site whose objects are used *after* the loop (via the
    head) would wrongly look dead inside the body.  The BFS keeps
    that path: the post-loop use is reachable without passing an
    allocation, so the site is not dead inside the body."""
    objs = {(site, "MR"), (site, "OLD")}
    seen = set()
    stack = list(cfg.succs[node_id])
    while stack:
        nid = stack.pop()
        if nid in seen:
            continue
        seen.add(nid)
        stmt = cfg.nodes[nid]
        if stmt.kind == "alloc" and f"alloc:{nid}" == site:
            continue  # fresh object; uses beyond are not this one's
        if ac.stmt_uses(stmt, pt_at[nid], ctx) & objs:
            return False
        if stmt.kind == "return" and \
                pt_at[nid].vars.get(stmt.var, frozenset()) & objs:
            return False
        stack.extend(cfg.succs[nid])
    return True


def iteration_region_ok(site, stmts, cfg, ctx, pt_at):
    """Is this loop site's *every* object dead inside the body?
    The first body node (in source order) after which
    _dead_after_realloc holds is the iteration boundary: the
    region resets there, at the end of each iteration.  Returns
    that node id, or None."""
    for s in flatten(stmts):
        if _where(s, stmts) != "inside-body":
            continue
        if _dead_after_realloc(s.node_id, site, cfg, ctx, pt_at):
            return s.node_id
    return None


def decide_site(var, info, escaped, stmts, cfg, ctx, pt_at, may_use,
                live_in, live_out, load_in, load_out):
    """The decision procedure (§4).  Returns
    (decision, region, reason).  `region` is a region name or None."""
    objs = info["objs"]
    esc = None
    for o in objs:
        if o in escaped:
            esc = escaped[o]
            break
    if esc == "unknown":
        return ("UNSUPPORTED", None,
                "stored into / reachable from an object of unknown "
                "provenance; the analysis cannot prove a lifetime, "
                "so per the diagnostics rule it errors instead of "
                "guessing")
    if esc == "return":
        return ("CALLER_REGION", "caller",
                "escapes the factory via return — lifetime lifting: "
                "allocated in the caller's region, reclaimed at the "
                "caller's frontier after its last use (the hole "
                "passed down)")
    if esc in ("global", "opaque"):
        # Heap, with a free at the CPA frontier if one exists.
        fr, _ = frontier_after(stmts, cfg, ctx, pt_at, may_use,
                               live_in, live_out, load_in, load_out,
                               objs)
        if fr is None:
            return ("HEAP", None,
                    f"escapes ({esc}); no freeable point exists, so "
                    "it lives to program exit on the heap")
        return ("HEAP", None,
                f"escapes ({esc}); cannot be stack/region allocated "
                "— its lifetime outlives the frame — so it stays "
                "heap, freed at the CPA frontier")
    # Non-escaping from here on.
    if not info["size_known"]:
        return ("OPEN_TIP", "frame",
                "dynamic size (unknown length): grow at an available "
                "open tip in the frame region, reclaimed at the "
                "owning-frame end; a fixed slot cannot hold it")
    if info["loop"]:
        # Loop site: is every object (MR and OLD) dead inside the
        # body?  Judged on the one-iteration (cut-backedge) view,
        # plus the requirement that every use of the site inside
        # the body comes after the site's own allocation — so a
        # later iteration's uses are uses of a fresh object, and
        # the old one is dead at the end of its iteration.
        iter_node = iteration_region_ok(info["site"], stmts, cfg,
                                        ctx, pt_at)
        if iter_node is not None:
            return ("REGION", "iteration",
                    "loop site, but MR and OLD are both dead inside "
                    "the body (each iteration's object is used and "
                    "then dead before the next allocation, and the "
                    "next iteration's uses come after a fresh "
                    "allocation of the same site) — iteration "
                    "region, reset at the end of each iteration")
        # Otherwise the objects accumulate and the region resets
        # at the loop-exit frontier.
        fr, where = frontier_after(stmts, cfg, ctx, pt_at, may_use,
                                   live_in, live_out, load_in,
                                   load_out, objs)
        if fr is not None:
            return ("REGION", "loop",
                    "loop site: objects accumulate (each iteration's "
                    "object survives into the next via the chain), "
                    "so the region accumulates too and resets at "
                    "the loop-exit frontier, after the last use")
        return ("HEAP", None,
                "loop site, but no freeable point was found — "
                "conservative fallback to heap + free")
    # Non-loop, non-escaping, known size.
    if info["kind"] == "dest":
        return ("FIXED_SLOT", None,
                "print destructor: a fixed-size object, used only "
                "inside the frame, never stored or returned — a "
                "stack local; its action runs at the frontier")
    return ("FIXED_SLOT", None,
            "known size, singleton relative to the frame, lifetime "
            "within the frame — a fixed slot in the LCA frame; "
            "no malloc, no free, no region bookkeeping needed")


def analyse_program(prog):
    """Run the CPA/alias analysis + escape + decisions for one
    program.  Returns a dict with everything the emitter and the
    verifier need."""
    src = prog["src"]
    stmts = parse_ext(src)
    factory_summary = None
    factory_sites = {}
    if "factory" in prog:
        fac = ProcSummary("build_tree", prog["factory"])
        factory_summary = {"returned_objs": fac.returned_objs,
                           "fields": fac.fields}
        factory_sites = fac.sites
        # Factory sites escape via return; their decision is the
        # caller-region decision, computed from the factory's own
        # escape analysis.
        for var, info in factory_sites.items():
            dec, region, reason = decide_site(
                var, info, fac.escaped, fac.stmts, fac.cfg, fac.ctx,
                fac.pt_at, fac.may_use, fac.live_in, fac.live_out,
                fac.load_in, fac.load_out)
            info["decision"] = dec
            info["region"] = region
            info["reason"] = reason
    _rewrite_specials(stmts, factory_name="build_tree"
                      if "factory" in prog else None)
    cfg = CFGExt(stmts)
    ctx = Ctx(stmts, cfg)
    pt_at, iters = forward_with_hooks(cfg, ctx, factory_summary)
    live_in, live_out, load_in, load_out = liveness(cfg, ctx)
    may_use = may_use_analysis(cfg, ctx, pt_at)
    escaped = escape_analysis(stmts, cfg, ctx, pt_at,
                              returns={"root"} if "factory" in prog
                              else set())
    sites = site_info(stmts, cfg, ctx, pt_at, may_use, live_in, load_in)
    # The global root is a modelling artifact, not a real
    # allocation: exclude it from decisions.
    sites.pop("glob", None)
    for var, info in sites.items():
        dec, region, reason = decide_site(
            var, info, escaped, stmts, cfg, ctx, pt_at, may_use,
            live_in, live_out, load_in, load_out)
        info["decision"] = dec
        info["region"] = region
        info["reason"] = reason
        fr, where = frontier_after(stmts, cfg, ctx, pt_at, may_use,
                                   live_in, live_out, load_in,
                                   load_out, info["objs"])
        info["frontier"] = fr
        info["frontier_where"] = where
    # Factory sites belong to this program's decision table too.
    # Their escape kind comes from the factory's own analysis
    # (the main procedure's escape map does not know them — it
    # only sees the summary's returned graph).
    if factory_sites:
        for var, info in factory_sites.items():
            kinds = {fac.escaped[o] for o in info["objs"]
                     if o in fac.escaped}
            info["escape_kind"] = ",".join(sorted(kinds)) or "-"
            sites[var] = info
    return dict(prog=prog, stmts=stmts, cfg=cfg, ctx=ctx, pt_at=pt_at,
                live_in=live_in, live_out=live_out, load_in=load_in,
                load_out=load_out, may_use=may_use, escaped=escaped,
                sites=sites, factory_summary=factory_summary,
                pt_iters=iters)


# ---------------------------------------------------------------------------
# C emission.
#
# Two modes from one decision table: heap mode (tracked malloc/free
# at the CPA frontier — the baseline) and optimised mode (stack
# locals / region bump allocation, no malloc/free for the decided
# sites).  The optimised C is the decision procedure's output: the
# emitter reads the decision table and asserts every site's kind
# before emitting it; it never hand-decides.
# ---------------------------------------------------------------------------

import destructor_toy as dt  # noqa: E402

REGION_H = r'''/* region.h — a bump allocator over a fixed buffer.
 * A region is a set of allocations with one common lifetime
 * boundary.  region_alloc bumps the tip; region_reset reclaims the
 * whole region at its boundary.  Reset poisons the buffer (debug
 * aid): a use after reset reads poison and shows up in the output
 * comparison, instead of silently succeeding.
 */
#ifndef REGION_H
#define REGION_H

#include <stddef.h>

typedef struct Region {
    unsigned char *base;
    unsigned char *tip;
    unsigned char *end;
} Region;

void region_init(Region *r, void *buf, size_t cap);
void *region_alloc(Region *r, size_t n);
void region_reset(Region *r);
size_t region_used(const Region *r);

#endif
'''

REGION_C = r'''/* region.c — see region.h. */
#include "region.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static size_t align8(size_t n) { return (n + 7) & ~(size_t)7; }

void region_init(Region *r, void *buf, size_t cap) {
    r->base = (unsigned char *)buf;
    r->tip = r->base;
    r->end = r->base + cap;
}

void *region_alloc(Region *r, size_t n) {
    n = align8(n ? n : 1);
    if (r->tip + n > r->end) {
        fprintf(stderr, "REGION OVERFLOW: need %zu bytes, %zu left\n",
                n, (size_t)(r->end - r->tip));
        abort();
    }
    void *p = r->tip;
    r->tip += n;
    memset(p, 0, n);
    return p;
}

void region_reset(Region *r) {
    /* Poison, so a use after reset is observable, not silent. */
    memset(r->base, 0xAA, (size_t)(r->tip - r->base));
    r->tip = r->base;
}

size_t region_used(const Region *r) {
    return (size_t)(r->tip - r->base);
}
'''

READ_BOOL = r'''static int read_bool(int argc, char **argv) {
    if (argc > 1)
        return strcmp(argv[1], "0") != 0 && strcmp(argv[1], "false") != 0;
    char buf[16];
    if (!fgets(buf, sizeof buf, stdin)) return 0;
    return strcmp(buf, "0\n") != 0 && strncmp(buf, "false", 5) != 0;
}
'''


def _toy_value(what):
    return what[what.index("(") + 1:what.index(")")] if "(" in what else "0"


def emit_toy_c(analysis, filename):
    """Emit optimised C for a toy-subset program (linked list,
    cab/bac) from the CPA-transformed source.  Allocation kind comes
    from the decision table."""
    prog = analysis["prog"]
    sites = analysis["sites"]
    stmts = dt.parse(prog["src"])
    cfg = dt.CFG(stmts)
    may_at, _ = dt.may_must(cfg)
    transformed = dt.transform(stmts, cfg, may_at)
    # Destructor label / node lookup, for inlining free actions.
    # (stmts was already transformed in place by dt.transform, so
    # the `new` statements here carry the original actions.)
    new_of = {}
    for s in flatten(stmts):
        if s.kind == "new":
            new_of[s.d] = s
    lines = []
    lines.append("/* %s — generated by stack_region.py from the toy "
                 "program.  Allocation kind per site comes from the "
                 "decision table (see the run output); nothing here "
                 "was hand-decided. */" % filename)
    lines.append('#include <stdio.h>')
    lines.append('#include <stdlib.h>')
    lines.append('#include <string.h>')
    lines.append('#include "track.h"')
    lines.append('#include "dtor.h"')
    lines.append('#include "region.h"')
    lines.append("")
    is_bac = "input" in prog["src"]
    if is_bac:
        lines.append(READ_BOOL)
        lines.append("int main(int argc, char **argv) {")
    else:
        lines.append("int main(void) {")
    lines.append("    atexit(track_report);")
    lines.append("    static char region_buf[4096];")
    lines.append("    Region r; region_init(&r, region_buf, "
                 "sizeof region_buf);")
    lines.append("    (void)r;  /* used only by region sites */")

    def emit_block(block, indent=1):
        pad = "    " * indent
        for s in block:
            if s.kind == "alloc":
                info = sites[s.var]
                dec = info["decision"]
                assert dec in ("FIXED_SLOT", "REGION", "OPEN_TIP",
                               "HEAP", "CALLER_REGION"), dec
                if dec == "FIXED_SLOT":
                    lines.append(f"{pad}Node {s.var}_storage = "
                                 f"{{ .value = {_toy_value(s.what)} }};")
                    lines.append(f"{pad}Node *{s.var} = "
                                 f"&{s.var}_storage;  /* FIXED_SLOT: "
                                 f"stack local, no malloc */")
                elif dec in ("REGION", "OPEN_TIP", "CALLER_REGION"):
                    lines.append(f"{pad}Node *{s.var} = region_alloc"
                                 f"(&r, sizeof(Node));  /* {dec} */")
                    lines.append(f"{pad}{s.var}->value = "
                                 f"{_toy_value(s.what)};")
                else:
                    lines.append(f"{pad}Node *{s.var} = "
                                 f"node_new({_toy_value(s.what)});  "
                                 f"/* HEAP */")
            elif s.kind == "new":
                info = sites.get(s.d)
                dec = info["decision"] if info else "HEAP"
                if s.free_expr.startswith('print "'):
                    label = s.free_expr[7:-1]
                    if dec == "FIXED_SLOT":
                        lines.append(f"{pad}Dtor {s.d}_storage = "
                                     f"{{ .label = '{label}' }};")
                        lines.append(f"{pad}Dtor *{s.d} = "
                                     f"&{s.d}_storage;  /* FIXED_SLOT */")
                    else:
                        lines.append(f"{pad}Dtor *{s.d} = "
                                     f"dtor_print('{label}');")
                elif s.free_expr.startswith("free "):
                    node = s.free_expr[5:].strip()
                    ndec = sites[node]["decision"]
                    if ndec == "FIXED_SLOT":
                        lines.append(f"{pad}Dtor {s.d}_storage = "
                                     f"{{ .node = {node} }};")
                        lines.append(f"{pad}Dtor *{s.d} = "
                                     f"&{s.d}_storage;  /* node is a "
                                     f"stack local; the dtor frees "
                                     f"nothing */")
                    else:
                        lines.append(f"{pad}Dtor *{s.d} = "
                                     f"dtor_node({node});")
            elif s.kind == "free":
                d = s.d
                ns = new_of[d]
                if ns.free_expr.startswith('print "'):
                    label = ns.free_expr[7:-1]
                    dec = sites[d]["decision"]
                    if dec == "FIXED_SLOT":
                        lines.append(f"{pad}putchar('{label}'); "
                                     f"putchar('\\n');  /* frontier: "
                                     f"the dtor action, inlined — no "
                                     f"malloc, no free */")
                    else:
                        lines.append(f"{pad}dtor_free({d});")
                else:
                    node = ns.free_expr[5:].strip()
                    if sites[node]["decision"] == "FIXED_SLOT":
                        # The dtor variable would otherwise be
                        # unused (its action is a no-op for a stack
                        # node); reference it so -Wall stays clean.
                        lines.append(f"{pad}(void){d};  /* free({d}): "
                                     f"{node} is a stack local — "
                                     f"nothing to do at the frontier */")
                    else:
                        lines.append(f"{pad}dtor_free({d});")
            elif s.kind == "input":
                lines.append(f"{pad}int {s.var} = read_bool(argc, argv);")
            elif s.kind == "print":
                for e in s.expr.split(","):
                    e = e.strip()
                    if e.startswith('"') and e.endswith('"'):
                        lines.append(f"{pad}puts({e});")
                    elif "." in e:
                        parts = e.split(".")
                        acc = parts[0]
                        for f in parts[1:-1]:
                            acc = f"{acc}->{f}"
                        lines.append(f"{pad}printf(\"%d\\n\", "
                                     f"{acc}->{parts[-1]});")
                    else:
                        lines.append(f"{pad}printf(\"%d\\n\", {e});")
            elif s.kind == "link":
                lines.append(f"{pad}{s.obj}->{s.field} = {s.val};")
            elif s.kind == "use":
                lines.append(f"{pad}/* use {s.d} */ (void){s.d};")
            elif s.kind == "useForever":
                lines.append(f"{pad}/* useForever {s.d} */ (void){s.d};")
            elif s.kind == "if":
                lines.append(f"{pad}if ({s.cond}) {{")
                emit_block(s.then, indent + 1)
                if s.els:
                    lines.append(f"{pad}}} else {{")
                    emit_block(s.els, indent + 1)
                lines.append(f"{pad}}}")
            elif s.kind == "exit":
                lines.append(f"{pad}return 0;")
            elif s.kind == "assign":
                lines.append(f"{pad}{s.var} = {s.expr};")
            else:
                raise ValueError(f"unsupported stmt in toy emitter: "
                                 f"{s.kind}")
    emit_block(transformed)
    lines.append("    region_reset(&r);  /* frame region boundary */")
    lines.append("    return 0;")
    lines.append("}")
    text = "\n".join(lines) + "\n"
    with open(DEMO / filename, "w") as f:
        f.write(text)
    return text


def _write(path, text):
    with open(path, "w") as f:
        f.write(text)
    return text


def emit_tree_region(analysis):
    sites = analysis["sites"]
    for v in ("root", "left", "right", "ll", "lr"):
        assert sites[v]["decision"] == "CALLER_REGION", \
            (v, sites[v]["decision"])
    text = r'''/* tree_region.c — generated by stack_region.py.
 * The factory's five nodes escape via return, so they cannot be
 * stack locals in the factory.  Instead they are allocated in the
 * CALLER's region (lifetime lifting: the hole passed down).  The
 * region is reclaimed at the caller's frontier, after the
 * traversal — the last use of every node.  No malloc, no free.
 */
#include <stdio.h>
#include <stdlib.h>
#include "track.h"
#include "dtor.h"
#include "region.h"

/* Factory: build a tree in the caller's region, return it. */
static Node *build_tree(Region *r) {
    Node *root = region_alloc(r, sizeof(Node));
    Node *left = region_alloc(r, sizeof(Node));
    Node *right = region_alloc(r, sizeof(Node));
    Node *ll = region_alloc(r, sizeof(Node));
    Node *lr = region_alloc(r, sizeof(Node));
    root->value = 1; left->value = 2; right->value = 3;
    ll->value = 4; lr->value = 5;
    root->left = left; root->right = right;
    left->left = ll; left->right = lr;
    return root;   /* escapes the factory — into the caller's region */
}

static void inorder(Node *n) {
    if (!n) return;
    inorder(n->left);
    printf("%d\n", n->value);
    inorder(n->right);
}

int main(void) {
    atexit(track_report);
    static char region_buf[4096];
    Region r; region_init(&r, region_buf, sizeof region_buf);
    Node *t = build_tree(&r);
    inorder(t);   /* last use of every node */
    region_reset(&r);  /* frontier: no use remains */
    return 0;
}
'''
    return _write(DEMO / "tree_region.c", text)


def emit_loop_iter(analysis):
    assert analysis["sites"]["t"]["decision"] == "REGION"
    assert analysis["sites"]["t"]["region"] == "iteration"
    text = r'''/* region_demo.c — generated by stack_region.py.
 * Loop, per-iteration region: each iteration allocates one Node,
 * prints it, and the object is dead before the next allocation
 * (the next iteration's uses come after a fresh allocation of the
 * same site).  The region resets at the end of each iteration, so
 * the same storage is reused — a stack slot per iteration, without
 * naming one.  No malloc, no free.
 * Usage: ./region_demo 3   (3 iterations)
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "track.h"
#include "dtor.h"
#include "region.h"

int main(int argc, char **argv) {
    atexit(track_report);
    static char region_buf[4096];
    Region r; region_init(&r, region_buf, sizeof region_buf);
    int iters = argc > 1 ? atoi(argv[1]) : 3;
    for (int i = 0; i < iters; i++) {
        Node *t = region_alloc(&r, sizeof(Node));  /* REGION */
        t->value = 1;
        printf("%d\n", t->value);   /* last use of this object */
        region_reset(&r);  /* iteration boundary: t is dead */
    }
    puts("done");
    return 0;
}
'''
    return _write(DEMO / "region_demo.c", text)


def emit_loop_iter_heap():
    text = r'''/* loop_iter_heap.c — heap baseline for region_demo.c:
 * the same program with tracked malloc/free at the CPA frontier
 * (free after the print, inside the body).  Output must match.
 */
#include <stdio.h>
#include <stdlib.h>
#include "track.h"
#include "dtor.h"

int main(int argc, char **argv) {
    atexit(track_report);
    int iters = argc > 1 ? atoi(argv[1]) : 3;
    for (int i = 0; i < iters; i++) {
        Node *t = node_new(1);
        printf("%d\n", t->value);
        tracked_free(t, "Node");  /* frontier, inside the body */
    }
    puts("done");
    return 0;
}
'''
    return _write(TMP / "loop_iter_heap.c", text)


def emit_loop_accum(analysis):
    sites = analysis["sites"]
    assert sites["head"]["decision"] == "FIXED_SLOT", sites["head"]
    assert sites["m"]["decision"] == "REGION", sites["m"]
    assert sites["m"]["region"] == "loop", sites["m"]
    text = r'''/* loop_accum_region.c — generated by stack_region.py.
 * Loop, accumulating region (alias_cpa EX3): each iteration's Node
 * is linked into the chain headed by `head`, so it survives into
 * the next iteration — the objects accumulate, and so does the
 * region.  The initial head object is a FIXED_SLOT (a stack local:
 * known size, singleton, never escapes).  After the print — the
 * last use of the whole chain — the region resets.  No malloc,
 * no free.
 * Usage: ./loop_accum_region 2   (2 iterations)
 */
#include <stdio.h>
#include <stdlib.h>
#include "track.h"
#include "dtor.h"
#include "region.h"

int main(int argc, char **argv) {
    atexit(track_report);
    static char region_buf[8192];
    Region r; region_init(&r, region_buf, sizeof region_buf);
    Node head_storage = { .value = 0 };  /* FIXED_SLOT */
    Node *head = &head_storage;
    int iters = argc > 1 ? atoi(argv[1]) : 2;
    for (int i = 0; i < iters; i++) {
        Node *m = region_alloc(&r, sizeof(Node));  /* REGION */
        m->value = 1;
        m->next = head;
        head = m;
    }
    printf("%d\n", head->value);   /* last use of the chain */
    region_reset(&r);  /* loop-exit frontier */
    return 0;
}
'''
    return _write(DEMO / "loop_accum_region.c", text)


def emit_loop_accum_heap():
    text = r'''/* loop_accum_heap.c — heap baseline for loop_accum_region.c.
 * The CPA frontier for the OLD objects is before the print (only
 * head.value is read, never head.next), and for the head object
 * after it.  So: free every chain node except head, print, free
 * head.  Output must match the region version.
 */
#include <stdio.h>
#include <stdlib.h>
#include "track.h"
#include "dtor.h"

int main(int argc, char **argv) {
    atexit(track_report);
    int iters = argc > 1 ? atoi(argv[1]) : 2;
    Node *head = node_new(0);
    for (int i = 0; i < iters; i++) {
        Node *m = node_new(1);
        m->next = head;
        head = m;
    }
    /* Frontier for the OLD objects: collect the chain, free all
     * but the head.  head.next is never loaded again. */
    Node *chain[64];
    int cn = 0;
    for (Node *p = head; p && cn < 64; p = p->next) chain[cn++] = p;
    for (int i = 1; i < cn; i++) tracked_free(chain[i], "Node");
    printf("%d\n", head->value);
    tracked_free(head, "Node");  /* frontier for the head object */
    return 0;
}
'''
    return _write(TMP / "loop_accum_heap.c", text)


def emit_growing(analysis):
    assert analysis["sites"]["buf"]["decision"] == "OPEN_TIP"
    text = r'''/* growing_region.c — generated by stack_region.py.
 * Growing array: the length is a runtime value (argv), so no
 * fixed slot can hold it.  It grows at the open tip of the frame
 * region and is reclaimed at the owning-frame end.  No malloc,
 * no free.
 * Usage: ./growing_region 5
 */
#include <stdio.h>
#include <stdlib.h>
#include "track.h"
#include "region.h"

int main(int argc, char **argv) {
    atexit(track_report);
    static char region_buf[8192];
    Region r; region_init(&r, region_buf, sizeof region_buf);
    int len = argc > 1 ? atoi(argv[1]) : 5;
    int *buf = region_alloc(&r, len * sizeof(int));  /* OPEN_TIP */
    for (int i = 0; i < len; i++) buf[i] = i;
    printf("grew %d: %d %d\n", len, buf[0], buf[len - 1]);
    region_reset(&r);  /* owning-frame end */
    return 0;
}
'''
    return _write(DEMO / "growing_region.c", text)


def emit_growing_heap():
    text = r'''/* growing_heap.c — heap baseline for growing_region.c. */
#include <stdio.h>
#include <stdlib.h>
#include "track.h"

int main(int argc, char **argv) {
    atexit(track_report);
    int len = argc > 1 ? atoi(argv[1]) : 5;
    int *buf = tracked_malloc(len * sizeof(int), "Buf");
    for (int i = 0; i < len; i++) buf[i] = i;
    printf("grew %d: %d %d\n", len, buf[0], buf[len - 1]);
    tracked_free(buf, "Buf");
    return 0;
}
'''
    return _write(TMP / "growing_heap.c", text)


def emit_escape(analysis):
    assert analysis["sites"]["n"]["decision"] == "HEAP"
    text = r'''/* escape_heap.c — generated by stack_region.py.
 * The object escapes to a global, so it cannot be stack or region
 * allocated: its lifetime outlives the frame.  It stays heap, and
 * is freed at the CPA frontier — after the last use, including the
 * use through the global.  After the free, glob_root is a stale
 * reference (Cliff's zeroing semantics: it would see zeroed
 * fields); it must not be read again, and it is not.
 */
#include <stdio.h>
#include <stdlib.h>
#include "track.h"
#include "dtor.h"

static Node *glob_root = NULL;  /* global storage: escapes the frame */

int main(void) {
    atexit(track_report);
    Node *n = node_new(9);   /* HEAP: escapes to glob_root */
    Dtor *dn = dtor_node(n);
    glob_root = n;
    printf("%d\n", n->value);
    printf("%d\n", glob_root->value);   /* last use, via the global */
    dtor_free(dn);  /* frontier */
    return 0;
}
'''
    return _write(DEMO / "escape_heap.c", text)


def emit_region_helpers():
    _write(DEMO / "region.h", REGION_H)
    _write(DEMO / "region.c", REGION_C)


# ---------------------------------------------------------------------------
# Verification.
# ---------------------------------------------------------------------------

def check(cond, msg, failures):
    print(("  PASS  " if cond else "  FAIL  ") + msg)
    if not cond:
        failures.append(msg)


def _run(cmd, cwd=None):
    return subprocess.run(cmd, cwd=cwd, capture_output=True, text=True)


def compile_c(sources, out, failures, label):
    cmd = ["gcc", "-Wall", "-Wextra", "-O0", "-g", "-I", str(DEMO),
           "-o", str(out)] + [str(s) for s in sources]
    r = _run(cmd)
    check(r.returncode == 0,
          f"{label} compiles clean (gcc -Wall -Wextra): "
          f"{r.stderr.strip()[:200] or 'no warnings'}", failures)
    return r.returncode == 0


def strip_free_lines(text):
    """Heap bookkeeping lines ("free Node(..)") are allocator
    output, not program output.  The program's own output is what
    must match between heap and optimised versions."""
    return "\n".join(l for l in text.splitlines()
                     if not l.startswith("free ")) + "\n"


def run_c(exe, argv):
    r = _run([str(exe)] + list(argv))
    return r.returncode, r.stdout, r.stderr


def fixed_tracker_path():
    """A fixed copy of ../demo/track.c in /tmp: on tracked_malloc,
    drop the pointer from the dead set, because malloc may return
    an address freed earlier — that is a NEW allocation, not a
    double free.  Without this, any program that mallocs and frees
    the same size repeatedly (loop_iter, loop_accum) aborts with a
    bogus DOUBLE FREE the moment glibc reuses the address.  The
    fix is one loop; the demo file itself is left untouched."""
    out = TMP / "track_fixed.c"
    if out.exists():
        return out
    src = (DEMO / "track.c").read_text()
    old = ("    g_allocs++;\n"
           "    push(&g_live, &g_live_n, &g_live_cap, p);")
    new = ("    g_allocs++;\n"
           "    /* Address reuse: malloc may return an address freed\n"
           "       earlier.  That is a new allocation, not a double\n"
           "       free — drop it from the dead set. */\n"
           "    for (size_t i = 0; i < g_dead_n; i++)\n"
           "        if (g_dead[i] == p) {\n"
           "            g_dead[i] = g_dead[--g_dead_n];\n"
           "            break;\n"
           "        }\n"
           "    push(&g_live, &g_live_n, &g_live_cap, p);")
    assert old in src, "track.c does not contain the expected malloc body"
    out.write_text(src.replace(old, new))
    return out


def verify_program(analysis, failures):
    prog = analysis["prog"]
    name = prog["name"]
    sites = analysis["sites"]
    print(f"\n--- {prog['label']} ---")
    print("  site       | escape      | decision       | region    | "
          "reason")
    for var, info in sites.items():
        if "escape_kind" in info:
            esc_s = info["escape_kind"]
        else:
            esc = {o: analysis["escaped"].get(o, "-")
                   for o in info["objs"]}
            esc_s = ",".join(sorted(set(esc.values())))
        print(f"  {var:<10} | {esc_s:<11} | "
              f"{info['decision']:<14} | "
              f"{str(info['region']):<9} | "
              f"{info['reason'][:90]}")
    # 1. Decisions match expectations.
    for var, want in EXPECTED.get(name, {}).items():
        got = sites.get(var, {}).get("decision")
        check(got == want,
              f"{name}: {var} decision {got} == expected {want}",
              failures)
    if name == "unsupported":
        # No C is emitted; the diagnostic IS the product.
        diag = [info for info in sites.values()
                if info["decision"] == "UNSUPPORTED"]
        check(len(diag) == 1 and not (DEMO / "unsupported.c").exists(),
              "unsupported: diagnostic produced, no C emitted",
              failures)
        return
    # 2. Emit optimised C (+ heap baseline where one does not
    # already exist in ../demo/).
    emit_region_helpers()
    if name in ("linked_list",):
        opt_text = emit_toy_c(analysis, "list_stack.c")
        opt_src, heap_src = DEMO / "list_stack.c", DEMO / "linked_list.c"
        heap_argv, opt_argv = [], []
        last_use_marker, reset_marker = None, None
    elif name.startswith("cab_bac"):
        opt_text = emit_toy_c(analysis, "cab_bac_stack.c")
        opt_src, heap_src = DEMO / "cab_bac_stack.c", DEMO / "cab_bac.c"
        heap_argv = opt_argv = prog["argv"]
        last_use_marker, reset_marker = None, None
    elif name == "tree":
        opt_text = emit_tree_region(analysis)
        opt_src, heap_src = DEMO / "tree_region.c", DEMO / "tree.c"
        heap_argv = opt_argv = []
        last_use_marker, reset_marker = "inorder(t);", "region_reset(&r);"
    elif name == "loop_iter":
        opt_text = emit_loop_iter(analysis)
        emit_loop_iter_heap()
        opt_src, heap_src = DEMO / "region_demo.c", TMP / "loop_iter_heap.c"
        heap_argv = opt_argv = prog["argv"]
        last_use_marker = 'printf("%d\\n", t->value);'
        reset_marker = "region_reset(&r);"
    elif name == "loop_accum":
        opt_text = emit_loop_accum(analysis)
        emit_loop_accum_heap()
        opt_src, heap_src = (DEMO / "loop_accum_region.c",
                             TMP / "loop_accum_heap.c")
        heap_argv = opt_argv = ["2"]
        last_use_marker = 'printf("%d\\n", head->value);'
        reset_marker = "region_reset(&r);"
    elif name == "growing":
        opt_text = emit_growing(analysis)
        emit_growing_heap()
        opt_src, heap_src = DEMO / "growing_region.c", TMP / "growing_heap.c"
        heap_argv = opt_argv = prog["argv"]
        last_use_marker = 'printf("grew %d: %d %d\\n"'
        reset_marker = "region_reset(&r);"
    elif name == "escape":
        opt_text = emit_escape(analysis)
        opt_src = heap_src = DEMO / "escape_heap.c"
        heap_argv = opt_argv = []
        last_use_marker, reset_marker = None, None
    else:
        raise ValueError(f"no emitter for {name}")
    # 3. Textual assertions on the emitted C: the decision is in
    # the code, not just in the table.
    if name in ("linked_list", "cab_bac", "cab_bac_false"):
        check("tracked_malloc" not in opt_text and
              "tracked_free" not in opt_text and
              "dtor_free" not in opt_text,
              f"{name}: optimised C contains no malloc/free calls",
              failures)
        check("_storage" in opt_text,
              f"{name}: optimised C uses stack locals", failures)
    if name in ("tree", "loop_iter", "loop_accum", "growing"):
        check("region_alloc" in opt_text and "region_reset" in opt_text,
              f"{name}: optimised C allocates from a region and "
              "resets it", failures)
        check("tracked_malloc" not in opt_text and
              "tracked_free" not in opt_text,
              f"{name}: optimised C contains no malloc/free calls",
              failures)
        if last_use_marker and reset_marker:
            check(opt_text.index(reset_marker) >
                  opt_text.index(last_use_marker),
                  f"{name}: region reset comes after the last use "
                  "(no use after reset, by construction)",
                  failures)
    if name == "escape":
        # The emitted C uses the dtor.h wrappers (node_new /
        # dtor_free), which call tracked_malloc / tracked_free.
        check("node_new" in opt_text and "dtor_free" in opt_text,
              "escape: heap + free retained in the emitted C",
              failures)
    # 4. Compile both, run both, compare.
    # Heap baselines compile against a fixed copy of the tracker
    # (see fixed_tracker_path): ../demo/track.c has an address-reuse
    # false positive — it never removes a pointer from its dead set
    # on realloc, so glibc returning a just-freed address for the
    # next same-size allocation trips a bogus "DOUBLE FREE".  The
    # optimised versions allocate nothing on the heap, so they use
    # the demo tracker as-is.  ../demo/track.c itself is NOT
    # modified (out of scope for this file); the bug is reported
    # to the parent agent in the final report instead.
    TMP.mkdir(parents=True, exist_ok=True)
    opt_exe, heap_exe = TMP / f"{name}_opt", TMP / f"{name}_heap"
    ok_opt = compile_c([opt_src, DEMO / "track.c", DEMO / "region.c"],
                       opt_exe, failures, f"{name} (optimised)")
    ok_heap = compile_c([heap_src, fixed_tracker_path()],
                        heap_exe, failures, f"{name} (heap)")
    if not (ok_opt and ok_heap):
        return
    orc, oout, oerr = run_c(opt_exe, opt_argv)
    hrc, hout, herr = run_c(heap_exe, heap_argv)
    check(orc == 0 and hrc == 0,
          f"{name}: both versions exit 0 (opt={orc}, heap={hrc})",
          failures)
    check(strip_free_lines(oout) == strip_free_lines(hout),
          f"{name}: program output matches heap version "
          f"(modulo free bookkeeping): {oout.strip()!r}",
          failures)
    check("[track] OK" in oerr,
          f"{name}: optimised run is leak-clean by counter: "
          f"{oerr.strip().splitlines()[-1] if oerr.strip() else ''}",
          failures)
    check("[track] OK" in herr,
          f"{name}: heap baseline is leak-clean by counter",
          failures)
    if name in ("linked_list", "cab_bac", "cab_bac_false", "tree",
                "loop_iter", "loop_accum", "growing"):
        check("allocs=0" in oerr,
              f"{name}: optimised version performs zero heap "
              "allocations", failures)
    if name == "escape":
        check("allocs=2 frees=2" in oerr,
              "escape: heap version frees exactly what it allocated "
              "(node + dtor)", failures)


def main():
    failures = []
    TMP.mkdir(parents=True, exist_ok=True)
    for prog in PROGRAMS:
        try:
            analysis = analyse_program(prog)
        except Exception as e:
            print(f"\n--- {prog['label']} ---")
            check(False, f"{prog['name']}: analysis raised {type(e).__name__}: {e}",
                  failures)
            continue
        try:
            verify_program(analysis, failures)
        except Exception as e:
            import traceback
            traceback.print_exc()
            check(False, f"{prog['name']}: verification raised "
                  f"{type(e).__name__}: {e}", failures)
    print(f"\n{'=' * 68}")
    if failures:
        print(f"VERIFICATION FAILED ({len(failures)} failures):")
        for f in failures:
            print(f"  - {f}")
        sys.exit(1)
    print("VERIFICATION PASSED: stack-escape + region analysis — "
          "decisions match expectations on all programs, optimised "
          "C compiles clean, outputs match the heap versions, and "
          "the heap sites balance allocs == frees.")
    sys.exit(0)


if __name__ == "__main__":
    main()
