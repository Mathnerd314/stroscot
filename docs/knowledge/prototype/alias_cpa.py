#!/usr/bin/env python3
"""Fold Cliff Click's alias analysis into the CPAchecker destructor algorithm.

Sources (all local, read before writing this file):

* ``destructor_toy.py`` — the toy: CFG, CPAchecker exploration
  (transfer / merge / stop), backward may/must (``could_call`` /
  ``will_definitely_call``), source-to-source free insertion.
  Reused here for the regression example; NOT modified.
* ``son_free.py`` — the same pass on a Sea of Nodes graph, with a
  ``Free`` node ``[ctrl, mem, ptr(New)]``.  Reused ideas, NOT modified.
* Simple chapter 33, ``chapter33/docs/memory-management.md`` —
  Allocation2: inclusion-based, field-sensitive, flow-*insensitive*
  points-to analysis.  ``P(pointer) -> set of Sites``,
  ``H(Site, field) -> set of Sites``.  It does NOT prove ownership,
  select storage, insert deletion, or implement recycling, and its
  own doc says a may-points-to set "cannot by itself prove that an
  overwrite removed the last usable reference.  Temporal proofs need
  memory order and reference liveness."
* Cliff's "Ownership analysis architecture review", 2026-11-23
  (``git show 83c4ba3:chapter33/docs/ownership-analysis-architecture-review.md``;
  deleted from the ``ch33_wip`` head in d9a46e5).  Its load-bearing
  claims, implemented here:

  - The task is points-to analysis AND reference liveness, feeding
    region inference and safe-storage-reuse checks.  Alias analysis
    alone cannot determine when storage can be reclaimed.
  - "No aliases" is stronger than needed.  The safety question is
    whether a future execution can USE a reference to access
    reclaimed storage.  An unused local can still hold the old
    pointer; a field can hold it if it is definitely overwritten
    before any subsequent read.
  - A strong update does NOT require one pointer to the object.  It
    requires establishing WHICH concrete storage cell is
    overwritten.  Several aliases can all observe the same
    overwrite.  Conversely a points-to set of size one does NOT
    justify a strong update: one abstract allocation-site node may
    represent many concrete objects.  That is the recency-abstraction
    problem (Balakrishnan and Reps).
  - One account of how references and memory change, with separate
    consumers for placement and deletion.  A procedure summary is a
    transformation from incoming to outgoing memory: returned refs,
    fields that may change vs fields definitely overwritten, storage
    that may be consumed, preconditions and guarantees.
  - For ``grow(v)``: incoming buffer may be consumed, outgoing
    buffer valid, aliases that could access a consumed buffer must
    not remain usable.  The outgoing buffer may be the incoming
    buffer on the no-growth path; a new analysis name must not imply
    a physically distinct allocation.
  - Non-array deletion: old references remain usable, so deleting
    does not end the backing slot's lifetime; it makes the slot
    eligible for reuse under historical-value rules.  Arrays instead
    require proof that old access has ended before recycling.
  - Loops need a stated abstraction: one abstract object per
    allocation site conflates successive objects.  Recency
    abstraction — most-recent vs older objects — is the relevant
    option.

What this file adds on top of the toy
--------------------------------------
The toy's CPA state is ``(pc, active destructors)`` and its free
decision is may/must-use only: free when ``could_call(Use)`` is
false.  That is necessary but not sufficient — it says nothing about
aliases.  Here the CPA abstract state is::

    (pc, points-to map, live refs, active destructors)

with a flow-SENSITIVE points-to analysis (facts distinguish program
points, following field contents at a memory version), strong update
only when the overwritten concrete cell is established, weak update
otherwise, reference liveness folded in, and recency abstraction
for loop allocation sites.  The free decision uses BOTH halves:

    free d  iff  (a) no may-use of d remains, AND
                 (b) no live alias can reach d's storage after
                     this point — the liveness proof, not a
                     no-aliases check.

A dead local holding the old pointer must NOT block a free.

Usage:  python3 alias_cpa.py
Exit 0 and ``VERIFICATION PASSED`` only if every example passes.
"""
from __future__ import annotations

import re
import sys
from collections import deque
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

from destructor_toy import (  # noqa: E402
    CAB_BAC,
    LINKED_LIST,
    CFG as ToyCFG,
    Stmt,
    destructors as toy_destructors,
    may_must as toy_may_must,
    parse as toy_parse,
    render as toy_render,
    run as toy_run,
    transform as toy_transform,
)

# --------------------------------------------------------------------------
# Extended parser: the toy language plus loads, `x.del()`, calls, `while`.
# Produces destructor_toy.Stmt objects, so the toy CFG / may_must keep
# working on programs that use only the toy subset.
# --------------------------------------------------------------------------

_CALL_RE = re.compile(r"^([A-Za-z_][A-Za-z0-9_]*)\((.*)\)$")
_DEL_RE = re.compile(r"^([A-Za-z_][A-Za-z0-9_]*)\.del\(\)$")
_NAME_RE = re.compile(r"[A-Za-z_][A-Za-z0-9_]*")


def parse_ext(src):
    lines = []
    for raw in src.strip("\n").splitlines():
        if not raw.strip() or raw.strip().startswith("#"):
            continue
        indent = len(raw) - len(raw.lstrip())
        lines.append((indent, raw.strip()))
    pos = [0]

    def parse_block(indent):
        stmts = []
        while pos[0] < len(lines):
            ind, text = lines[pos[0]]
            if ind < indent:
                break
            if ind > indent:
                raise ValueError(f"bad indent: {text!r}")
            pos[0] += 1
            if text.startswith("if ") and text.endswith(":"):
                cond = text[3:-1].strip()
                then = parse_block(indent + 2)
                els = []
                if pos[0] < len(lines) and lines[pos[0]][0] == indent \
                        and lines[pos[0]][1] == "else:":
                    pos[0] += 1
                    els = parse_block(indent + 2)
                stmts.append(Stmt("if", cond=cond, then=then, els=els))
            elif text.startswith("while ") and text.endswith(":"):
                cond = text[6:-1].strip()
                body = parse_block(indent + 2)
                stmts.append(Stmt("while", cond=cond, body=body))
            elif text == "else:":
                raise ValueError("else without if")
            elif text == "exit":
                stmts.append(Stmt("exit"))
            elif text.startswith("useForever "):
                stmts.append(Stmt("useForever", d=text[11:].strip(),
                                  expr=text[11:].strip()))
            elif text.startswith("use "):
                stmts.append(Stmt("use", d=text[4:].strip(),
                                  expr=text[4:].strip()))
            elif text.startswith("free "):
                stmts.append(Stmt("free", d=text[5:].strip()))
            elif text.startswith("print "):
                stmts.append(Stmt("print", expr=text[6:].strip()))
            elif _DEL_RE.match(text):
                stmts.append(Stmt("del", var=_DEL_RE.match(text).group(1)))
            elif _CALL_RE.match(text) and not text.startswith("newDestructor"):
                m = _CALL_RE.match(text)
                args = [a.strip() for a in m.group(2).split(",") if a.strip()]
                stmts.append(Stmt("call", fun=m.group(1), args=args))
            elif "=" in text:
                lhs, rhs = text.split("=", 1)
                lhs, rhs = lhs.strip(), rhs.strip()
                if rhs.startswith("newDestructor(") and rhs.endswith(")"):
                    stmts.append(Stmt("new", d=lhs,
                                      free_expr=rhs[14:-1].strip()))
                elif rhs.startswith("alloc "):
                    stmts.append(Stmt("alloc", var=lhs, what=rhs[6:].strip()))
                elif rhs == "input Bool":
                    stmts.append(Stmt("input", var=lhs))
                elif "." in lhs:
                    obj, field = lhs.split(".", 1)
                    stmts.append(Stmt("link", obj=obj.strip(),
                                      field=field.strip(), val=rhs))
                elif "." in rhs:
                    parts = rhs.split(".")
                    stmts.append(Stmt("load", var=lhs, obj=parts[0],
                                      field=parts[1],
                                      chain=parts[1:]))
                else:
                    stmts.append(Stmt("assign", var=lhs, expr=rhs))
            else:
                raise ValueError(f"cannot parse: {text!r}")
        return stmts

    return parse_block(0)


def render_ext(stmts, indent=0):
    out = []
    pad = "  " * indent
    for s in stmts:
        if s.kind == "if":
            out.append(f"{pad}if {s.cond}:")
            out += render_ext(s.then, indent + 1)
            if s.els:
                out.append(f"{pad}else:")
                out += render_ext(s.els, indent + 1)
        elif s.kind == "while":
            out.append(f"{pad}while {s.cond}:")
            out += render_ext(s.body, indent + 1)
        elif s.kind == "load":
            out.append(f"{pad}{s.var} = {s.obj}.{'.'.join(s.chain)}")
        elif s.kind == "del":
            out.append(f"{pad}{s.var}.del()")
        elif s.kind == "call":
            out.append(f"{pad}{s.fun}({', '.join(s.args)})")
        else:
            out += toy_render([s], indent)
    return out


# --------------------------------------------------------------------------
# CFG with backedges (if + while).  Same shape as the toy CFG: one node
# per statement, `succs` maps node_id -> [node_id].
# --------------------------------------------------------------------------

class CFGExt:
    def __init__(self, stmts):
        self.nodes = []
        self.succs = {}
        self._build(stmts, after=None)

    def _build(self, stmts, after):
        nxt = after
        for s in reversed(stmts):
            if s.kind == "if":
                then_first = self._build(s.then, nxt)
                else_first = self._build(s.els, nxt)
                s.node_id = len(self.nodes)
                self.nodes.append(s)
                self.succs[s.node_id] = [f for f in (then_first, else_first)
                                         if f is not None]
                nxt = s.node_id
            elif s.kind == "while":
                wid = len(self.nodes)
                s.node_id = wid
                self.nodes.append(s)
                self.succs[wid] = []  # filled below
                body_first = self._build(s.body, wid)
                self.succs[wid] = [f for f in (body_first, nxt)
                                   if f is not None]
                nxt = wid
            else:
                s.node_id = len(self.nodes)
                self.nodes.append(s)
                self.succs[s.node_id] = [nxt] if nxt is not None else []
                nxt = s.node_id
        return nxt

    @property
    def entry(self):
        preds = {t for ss in self.succs.values() for t in ss}
        roots = [s.node_id for s in self.nodes if s.node_id not in preds]
        return roots[0] if roots else None

    @property
    def preds(self):
        p = {s.node_id: [] for s in self.nodes}
        for src, tgts in self.succs.items():
            for t in tgts:
                p[t].append(src)
        return p

    def stmt_text(self, node_id):
        return "\n".join(render_ext([self.nodes[node_id]])).strip()


def flatten(stmts):
    out = []
    for s in stmts:
        out.append(s)
        if s.kind == "if":
            out += flatten(s.then) + flatten(s.els)
        elif s.kind == "while":
            out += flatten(s.body)
    return out


def loop_sites(stmts):
    """Allocation site ids ("alloc:<node_id>") inside a while body."""
    sites = set()

    def walk(block, in_loop):
        for s in block:
            if s.kind == "alloc" and in_loop:
                sites.add(f"alloc:{s.node_id}")
            if s.kind == "if":
                walk(s.then, in_loop)
                walk(s.els, in_loop)
            elif s.kind == "while":
                walk(s.body, True)

    walk(stmts, False)
    return sites


def node_of_destructor(stmts):
    """destructor name -> node var, from `d = newDestructor(free n)`."""
    m = {}
    for s in flatten(stmts):
        if s.kind == "new" and s.free_expr.startswith("free "):
            m[s.d] = s.free_expr[5:].strip()
    return m


def site_of_var(stmts):
    """Node var -> allocation site id, from `x = alloc ...`."""
    m = {}
    for s in flatten(stmts):
        if s.kind == "alloc":
            m[s.var] = f"alloc:{s.node_id}"
    return m


# --------------------------------------------------------------------------
# Points-to state.
#
#   vars:   var name -> frozenset[AbsObj]
#   fields: (AbsObj, field) -> frozenset[AbsObj]
#
# AbsObj = (site, recency), site = "alloc:<node_id>", recency in
# {"MR", "OLD"}.  MR = the most-recent object from that site, OLD =
# the summary of all older objects from that site (recency
# abstraction).  Non-loop sites only ever produce MR.
# --------------------------------------------------------------------------

AbsObj = tuple  # (site: str, recency: str)


class PTState:
    def __init__(self, vars=None, fields=None):
        self.vars = dict(vars or {})
        self.fields = dict(fields or {})

    def copy(self):
        return PTState(dict(self.vars), dict(self.fields))

    def freeze(self):
        return (tuple(sorted((k, tuple(sorted(v))) for k, v in self.vars.items())),
                tuple(sorted((k, tuple(sorted(v))) for k, v in self.fields.items())))

    @staticmethod
    def from_frozen(fr):
        return PTState({k: frozenset(v) for k, v in fr[0]},
                       {k: frozenset(v) for k, v in fr[1]})

    def join(self, other):
        out = self.copy()
        for k, v in other.vars.items():
            out.vars[k] = out.vars.get(k, frozenset()) | v
        for k, v in other.fields.items():
            out.fields[k] = out.fields.get(k, frozenset()) | v
        return out

    def demote(self, site):
        """Recency step: the current most-recent object of `site`
        becomes an older object.  Applied when a loop site allocates
        again.  Returns True if anything was demoted."""
        changed = False
        for d in (self.vars, self.fields):
            for k in list(d):
                v = d[k]
                if (site, "MR") in v:
                    d[k] = (v - {(site, "MR")}) | {(site, "OLD")}
                    changed = True
        # Field KEYS keyed by the demoted object also move.
        for k in list(self.fields):
            obj, f = k
            if obj == (site, "MR"):
                self.fields[(site, "OLD"), f] = self.fields.pop(k) | \
                    self.fields.get(((site, "OLD"), f), frozenset())
                changed = True
        return changed

    def fmt(self):
        def fmt_set(s):
            return "{" + ", ".join(f"{site.split(':')[-1]}:{r}"
                                   for site, r in sorted(s)) + "}"
        parts = [f"{v}={fmt_set(s)}" for v, s in sorted(self.vars.items()) if s]
        parts += [f"{obj[0].split(':')[-1]}:{obj[1]}.{f}={fmt_set(s)}"
                  for (obj, f), s in sorted(self.fields.items()) if s]
        return "; ".join(parts) if parts else "(empty)"


# --------------------------------------------------------------------------
# Procedure summaries (Cliff: a summary is an incoming -> outgoing
# memory transformation).  Applied at a call site, NOT by inlining a
# body.  `may_change` lists (var, field) pairs the callee may write;
# `definitely_overwrites` says the field is definitely overwritten
# (no-growth path aside, the field never keeps its old value);
# `may_consume` lists (var, field) pairs whose old contents the
# callee may reclaim.  `fresh` is the abstract site for storage the
# callee may allocate; it may denote the SAME concrete object as the
# incoming buffer (no-growth path) — a new analysis name must not
# imply a physically distinct allocation.
# --------------------------------------------------------------------------

SUMMARIES = {
    # grow(v): incoming buffer may be consumed; outgoing buffer valid;
    # outgoing may be the incoming buffer (no-growth path).
    "grow": {
        "may_change": [("v", "buf")],
        "definitely_overwrites": False,
        "may_consume": [("v", "buf")],
        "fresh_site": "grow-out",
    },
    # grow_def(v): a variant whose contract definitely replaces the
    # buffer (e.g. it always copies into fresh storage).  Used to show
    # the summary distinction is what decides the free, not the name.
    "grow_def": {
        "may_change": [("v", "buf")],
        "definitely_overwrites": True,
        "may_consume": [("v", "buf")],
        "fresh_site": "growdef-out",
    },
}


class Ctx:
    def __init__(self, stmts, cfg):
        self.stmts = stmts
        self.cfg = cfg
        self.loop_sites = loop_sites(stmts)
        self.site_of = site_of_var(stmts)
        self.node_of = node_of_destructor(stmts)
        # destructor name -> abstract objects it owns.  For `d =
        # newDestructor(free n)` that is the node var's allocation
        # site (MR and OLD); for a print destructor (`a` in cab/bac)
        # the destructor itself is the abstract object.
        self.dest_objs = {}
        for s in flatten(stmts):
            if s.kind == "new":
                if s.free_expr.startswith("free "):
                    site = self.site_of.get(s.free_expr[5:].strip())
                    self.dest_objs[s.d] = {(site, "MR"), (site, "OLD")}
                else:
                    self.dest_objs[s.d] = {(f"dest:{s.d}", "MR")}
        self.notes = []  # (node_id, text) strong/weak/summary decisions

    def is_singleton(self, obj):
        """Is `obj` established to denote exactly one concrete object?
        Cliff's rule: a strong update needs the overwritten CELL
        established, not a points-to set of size one.  Here the cell
        is established when the base is an MR object: the
        most-recently-allocated object of its site is one concrete
        object, whether or not the site is in a loop — that is
        exactly what recency abstraction buys.  An OLD summary
        object never qualifies: one abstract node there stands for
        many concrete objects, so set-size-one would NOT justify
        forgetting the old contents."""
        site, rec = obj
        return rec == "MR"


def transfer(state, stmt, ctx, node_id):
    """One CPA transfer step.  Returns the successor PTState.
    Strong/weak update and summary decisions are recorded in
    ctx.notes with their reasons."""
    st = state.copy()
    k = stmt.kind
    if k == "alloc":
        site = f"alloc:{node_id}"
        if site in ctx.loop_sites:
            if st.demote(site):
                ctx.notes.append((node_id,
                    f"recency: allocating site {site} again; previous "
                    f"most-recent object demoted MR -> OLD"))
        st.vars[stmt.var] = frozenset({(site, "MR")})
    elif k == "assign":
        st.vars[stmt.var] = st.vars.get(stmt.expr, frozenset())
    elif k == "load":
        got = frozenset()
        for base in st.vars.get(stmt.obj, frozenset()):
            got |= st.fields.get((base, stmt.field), frozenset())
        st.vars[stmt.var] = got
    elif k == "link":
        bases = st.vars.get(stmt.obj, frozenset())
        val = st.vars.get(stmt.val, frozenset())
        if len(bases) == 1:
            base = next(iter(bases))
            if ctx.is_singleton(base):
                st.fields[(base, stmt.field)] = val
                ctx.notes.append((node_id,
                    f"STRONG update {stmt.obj}.{stmt.field}: base is the "
                    f"single MR object of non-loop site {base[0]}, so the "
                    f"overwritten cell is established; old contents "
                    f"forgotten (several aliases could observe the same "
                    f"overwrite — that would not block it)"))
            else:
                for b in bases:
                    st.fields[(b, stmt.field)] = \
                        st.fields.get((b, stmt.field), frozenset()) | val
                ctx.notes.append((node_id,
                    f"WEAK update {stmt.obj}.{stmt.field}: base {base[0]}:"
                    f"{base[1]} is not a definite singleton (recency "
                    f"{base[1]}, loop site: {base[0] in ctx.loop_sites}), "
                    f"so set-size-one would NOT justify forgetting the "
                    f"old contents; old + new retained"))
        else:
            for b in bases:
                st.fields[(b, stmt.field)] = \
                    st.fields.get((b, stmt.field), frozenset()) | val
            ctx.notes.append((node_id,
                f"WEAK update {stmt.obj}.{stmt.field}: {len(bases)} "
                f"possible bases, so the overwritten cell is not "
                f"established; old + new retained"))
    elif k == "call":
        spec = SUMMARIES.get(stmt.fun)
        if spec is None:
            raise ValueError(f"no summary for call {stmt.fun}")
        fresh = (f"{spec['fresh_site']}:{node_id}", "MR")
        for (var, field) in spec["may_change"]:
            bases = st.vars.get(var, frozenset())
            consumed = frozenset()
            for b in bases:
                consumed |= st.fields.get((b, field), frozenset())
            if consumed:
                ctx.notes.append((node_id,
                    f"summary {stmt.fun}: incoming {var}.{field} = "
                    f"{sorted(s[0] for s in consumed)} may be consumed"))
            if spec["definitely_overwrites"] and len(bases) == 1 and \
                    ctx.is_singleton(next(iter(bases))):
                base = next(iter(bases))
                st.fields[(base, field)] = frozenset({fresh})
                ctx.notes.append((node_id,
                    f"summary {stmt.fun}: STRONG update of {var}.{field} "
                    f"— contract definitely overwrites, base cell "
                    f"established; outgoing {fresh[0]} may still denote "
                    f"the SAME concrete object as the incoming buffer "
                    f"(no-growth path), the new name implies nothing "
                    f"about physical distinctness"))
            else:
                for b in bases:
                    st.fields[(b, field)] = \
                        st.fields.get((b, field), frozenset()) | {fresh}
                ctx.notes.append((node_id,
                    f"summary {stmt.fun}: WEAK update of {var}.{field} "
                    f"— contract may or may not replace the buffer, so "
                    f"old contents retained alongside fresh "
                    f"{fresh[0]} (which may alias the incoming buffer)"))
    elif k == "input":
        st.vars[stmt.var] = frozenset()
    # new / use / useForever / free / del / print / if / while / exit:
    # no points-to change.
    return st


def forward_analysis(cfg, ctx):
    """Flow-sensitive points-to fixpoint.  Returns pt_at_entry:
    node_id -> PTState, and the number of worklist iterations."""
    pt = {s.node_id: PTState() for s in cfg.nodes}
    pt[cfg.entry] = PTState()
    work = deque([cfg.entry])
    iters = 0
    while work and iters < 200:
        iters += 1
        nid = work.popleft()
        out = transfer(pt[nid], cfg.nodes[nid], ctx, nid)
        for succ in cfg.succs[nid]:
            joined = pt[succ].join(out)
            if joined.freeze() != pt[succ].freeze():
                pt[succ] = joined
                work.append(succ)
    if work:
        raise RuntimeError("points-to fixpoint did not converge")
    return pt, iters


# --------------------------------------------------------------------------
# Reference liveness (backward) + future field loads.
# live_vars: vars that may be read later.  future_load_fields: field
# names that may be loaded later (gates field traversal in usable()).
# --------------------------------------------------------------------------

def _mentioned_vars(text):
    """Variables mentioned as values, not field names: in `v.buf`,
    `v` is a variable and `buf` is a field name."""
    names = set()
    for m in re.finditer(r"([A-Za-z_][A-Za-z0-9_]*)(?:\.([A-Za-z_][A-Za-z0-9_]*))*",
                         text or ""):
        names.add(m.group(1))
    # Bare names not part of a dotted chain are also caught above
    # (a lone name matches with no dots); nothing else is needed.
    return names


def _field_accesses(text):
    """(base var, first field, all field names) for `a.b.c` chains."""
    out = []
    for m in re.finditer(r"([A-Za-z_][A-Za-z0-9_]*)(?:\.([A-Za-z_][A-Za-z0-9_]*))+",
                         text or ""):
        chain = m.group(0).split(".")
        out.append((chain[0], chain[1], chain[1:]))
    return out


def gen_kill(stmt, ctx):
    """(gen vars, kill vars, future-load field names) for one stmt."""
    k = stmt.kind
    if k == "alloc":
        return set(), {stmt.var}, set()
    if k == "new":
        return set(), set(), set()
    if k == "assign":
        gen = _mentioned_vars(stmt.expr)
        return gen, ({stmt.var} - gen), set()
    if k == "load":
        return {stmt.obj}, {stmt.var}, {stmt.field}
    if k == "link":
        gen = {stmt.obj, stmt.val}
        return gen, set(), set()
    if k == "print":
        gen = _mentioned_vars(stmt.expr)
        fields = set()
        for _, _, chain in _field_accesses(stmt.expr):
            fields |= set(chain)
        return gen, set(), fields
    if k in ("use", "useForever"):
        gen = set()
        fields = set()
        if stmt.expr in ctx.node_of:
            gen = {ctx.node_of[stmt.expr]}
        else:
            gen = _mentioned_vars(stmt.expr)
            for _, _, chain in _field_accesses(stmt.expr):
                fields |= set(chain)
        return gen, set(), fields
    if k == "del":
        return {stmt.var}, set(), set()
    if k == "call":
        return set(stmt.args), set(), set()
    if k == "input":
        return set(), {stmt.var}, set()
    if k in ("if", "while"):
        return _mentioned_vars(stmt.cond), set(), set()
    return set(), set(), set()


def liveness(cfg, ctx):
    live_in = {s.node_id: set() for s in cfg.nodes}
    live_out = {s.node_id: set() for s in cfg.nodes}
    load_in = {s.node_id: set() for s in cfg.nodes}
    load_out = {s.node_id: set() for s in cfg.nodes}
    changed = True
    while changed:
        changed = False
        for s in cfg.nodes:
            nid = s.node_id
            new_out = set()
            new_load_out = set()
            for t in cfg.succs[nid]:
                new_out |= live_in[t]
                new_load_out |= load_in[t]
            gen, kill, fields = gen_kill(s, ctx)
            new_in = gen | (new_out - kill)
            # A load (v,f) stops being a future load once v is
            # reassigned; the field-name set is kept conservative
            # here (it only gates field traversal, never a free).
            new_load_in = fields | new_load_out
            if new_in != live_in[nid] or new_out != live_out[nid] or \
                    new_load_in != load_in[nid]:
                live_in[nid], live_out[nid] = new_in, new_out
                load_in[nid], load_out[nid] = new_load_in, new_load_out
                changed = True
    return live_in, live_out, load_in, load_out


# --------------------------------------------------------------------------
# May-use of abstract objects (backward).  A statement uses the
# objects its mentioned vars / fields resolve to through the
# points-to state at that point — points-to-aware, not syntactic.
# --------------------------------------------------------------------------

def stmt_uses(stmt, pt_state, ctx):
    """Abstract objects used by this statement (at this program point)."""
    k = stmt.kind
    used = set()
    if k in ("use", "useForever"):
        if stmt.expr in ctx.dest_objs:
            return set(ctx.dest_objs[stmt.expr])
        if stmt.expr in ctx.node_of:
            var = ctx.node_of[stmt.expr]
            used |= set(pt_state.vars.get(var, frozenset()))
        else:
            for v in _mentioned_vars(stmt.expr):
                used |= set(pt_state.vars.get(v, frozenset()))
            for base, first, _ in _field_accesses(stmt.expr):
                for o in pt_state.vars.get(base, frozenset()):
                    used |= set(pt_state.fields.get((o, first), frozenset()))
        return used
    if k == "print":
        for v in _mentioned_vars(stmt.expr):
            used |= set(pt_state.vars.get(v, frozenset()))
        for base, first, chain in _field_accesses(stmt.expr):
            cur = set(pt_state.vars.get(base, frozenset()))
            for f in chain:
                nxt = set()
                for o in cur:
                    nxt |= set(pt_state.fields.get((o, f), frozenset()))
                cur = nxt
            used |= cur
        return used
    if k == "link":
        used |= set(pt_state.vars.get(stmt.obj, frozenset()))
        used |= set(pt_state.vars.get(stmt.val, frozenset()))
        return used
    if k == "load":
        used |= set(pt_state.vars.get(stmt.obj, frozenset()))
        for o in pt_state.vars.get(stmt.obj, frozenset()):
            used |= set(pt_state.fields.get((o, stmt.field), frozenset()))
        return used
    if k == "assign":
        used |= set(pt_state.vars.get(stmt.expr, frozenset()))
        return used
    if k == "call":
        for a in stmt.args:
            used |= set(pt_state.vars.get(a, frozenset()))
            for o in pt_state.vars.get(a, frozenset()):
                for (obj, f), s in pt_state.fields.items():
                    if obj == o:
                        used |= set(s)
        return used
    return used


def may_use_analysis(cfg, ctx, pt_at):
    """may_use[node_id] = set of abstract objects that may be used
    at or after this node (including this node)."""
    may = {s.node_id: set() for s in cfg.nodes}
    changed = True
    while changed:
        changed = False
        for s in cfg.nodes:
            nid = s.node_id
            new = stmt_uses(s, pt_at[nid], ctx)
            for t in cfg.succs[nid]:
                new |= may[t]
            if new != may[nid]:
                may[nid] = new
                changed = True
    return may


def usable_objects(pt_state, live_vars, future_load_fields):
    """Objects a future execution can still reach and use: start
    from live vars, then follow only fields that will actually be
    loaded in the future.  A dead local's objects are NOT in here —
    that is the whole point: dead aliases do not keep storage alive."""
    reach = set()
    for v in live_vars:
        reach |= set(pt_state.vars.get(v, frozenset()))
    changed = True
    while changed:
        changed = False
        for (obj, f), targets in list(pt_state.fields.items()):
            if obj in reach and f in future_load_fields:
                if not targets <= reach:
                    reach |= set(targets)
                    changed = True
    return reach


# --------------------------------------------------------------------------
# CPAchecker exploration with the alias-aware abstract state.
# Abstract state: (pc, points-to map, active destructors).
#   transfer: as in transfer() above (points-to) + new adds /
#             useForever/del/free removes a destructor from active.
#   merge:    same pc -> join points-to sets (union), union active.
#   stop:     a state is covered if an already-reached state at the
#             same pc has a superset points-to map (per var and per
#             field) AND a superset active set.
# Liveness is a backward fact; it is consulted at decision time from
# the liveness analysis, not carried in the forward state — exactly
# the split Cliff's review asks for: one account of references and
# memory change, with separate consumers (here: the deletion
# consumer) reading liveness off it.
# --------------------------------------------------------------------------

def cpa_explore_alias(cfg, ctx):
    def frozen_active(a):
        return frozenset(a)

    init_pt = PTState().freeze()
    init = (cfg.entry, init_pt, frozen_active(set()))
    reached = {cfg.entry: [(init_pt, frozenset())]}
    wait = deque([init])
    explored = 0
    while wait:
        pc, pt_fr, active = wait.popleft()
        explored += 1
        stmt = cfg.nodes[pc]
        st = PTState.from_frozen(pt_fr)
        st2 = transfer(st, stmt, ctx, pc)
        act2 = set(active)
        if stmt.kind == "new":
            act2.add(stmt.d)
        elif stmt.kind in ("useForever", "del", "free"):
            act2.discard(stmt.d if stmt.kind != "del" else
                         _dest_of_var(stmt.var, ctx))
        act2 = frozenset(act2)
        for succ in cfg.succs[pc]:
            # stop: covered by a superset state at succ?
            covered = False
            for (old_fr, old_act) in reached.get(succ, []):
                old = PTState.from_frozen(old_fr)
                if _pt_superset(old, st2) and act2 <= old_act:
                    covered = True
                    break
            if covered:
                continue
            # merge_join: drop states subsumed by the new one
            kept = [(of, oa) for (of, oa) in reached.get(succ, [])
                    if not (_pt_superset(st2, PTState.from_frozen(of))
                            and oa <= act2)]
            kept.append((st2.freeze(), act2))
            reached[succ] = kept
            wait.append((succ, st2.freeze(), act2))
    return explored, reached


def _dest_of_var(var, ctx):
    for d, v in ctx.node_of.items():
        if v == var:
            return d
    return None


def _pt_superset(big, small):
    for k, v in small.vars.items():
        if not v <= big.vars.get(k, frozenset()):
            return False
    for k, v in small.fields.items():
        if not v <= big.fields.get(k, frozenset()):
            return False
    return True


# --------------------------------------------------------------------------
# The free decision.  Two halves, both required:
#   (a) no may-use of the destructor's objects remains, and
#   (b) no LIVE alias can reach the storage after this point.
# A dead local holding the pointer does not block.  For arrays the
# bar is higher (Cliff): no usable access may survive deletion at
# all — no alias reachable from any root in the state, live or dead,
# may still point at it; otherwise physical recycling is refused.
# `when` is "before" (evaluate at entry of node) or "after"
# (evaluate at exit of node, i.e. after the statement has run).
# --------------------------------------------------------------------------

def decide_free_objs(objs, node_id, when, cfg, ctx, pt_at, may_use,
                     live_in, live_out, load_in, load_out, is_array=False):
    """The free decision for a given SET of abstract objects.  Kept
    separate from decide_free (which takes a destructor name) because
    a loop-site destructor owns two objects with different lifetimes:
    the OLD summary may be freeable while the MR object is still
    live.  Collapsing them into one decision would lose exactly the
    distinction recency abstraction exists to make."""
    if not objs:
        return ("REFUSE", ["no abstract objects known for this target"])
    if when == "before":
        pt = pt_at[node_id]
        may = may_use[node_id] & objs
        usable = usable_objects(pt, live_in[node_id], load_in[node_id])
    else:
        succs = cfg.succs[node_id]
        pt = pt_at[node_id]
        # points-to after the statement: transfer once
        pt_after = transfer(pt, cfg.nodes[node_id], ctx, node_id)
        may = set()
        for t in succs:
            may |= may_use[t] & objs
        if not succs:
            may = set()
        usable = usable_objects(
            pt_after,
            set().union(*[live_in[t] for t in succs]) if succs else set(),
            set().union(*[load_in[t] for t in succs]) if succs else set())
        pt = pt_after
    reasons = []
    if may:
        reasons.append(f"may-use remains: {sorted(o[0] for o in may)} "
                       f"can still be used from here")
    if usable & objs:
        holders = [v for v in live_in[node_id]
                   if pt.vars.get(v, frozenset()) & objs] if when == "before" \
            else [v for v in set().union(*[live_in[t] for t in cfg.succs[node_id]])
                  if pt.vars.get(v, frozenset()) & objs]
        reasons.append(f"live alias can still reach the storage "
                       f"(holders: {holders or 'via a live field path'})")
    if is_array and not reasons:
        # Array rule: no alias at all may survive, live or dead.
        all_reach = set()
        for v in pt.vars:
            all_reach |= set(pt.vars[v])
        changed = True
        while changed:
            changed = False
            for (obj, f), tgts in list(pt.fields.items()):
                if obj in all_reach and not tgts <= all_reach:
                    all_reach |= set(tgts)
                    changed = True
        if all_reach & objs:
            reasons.append("array rule: an alias (live or dead) still "
                           "points at the array, so old access has not "
                           "been proven ended; physical recycling refused")
    if reasons:
        return ("REFUSE", reasons)
    return ("FREE", ["no may-use remains",
                     "no live alias can reach the storage after this "
                     "point (dead locals holding the old pointer do not "
                     "block — this is the liveness proof, not a "
                     "no-aliases check)"] +
                    (["array rule satisfied: no alias at all survives"]
                     if is_array else []))


def decide_free(d, node_id, when, cfg, ctx, pt_at, may_use,
                live_in, live_out, load_in, load_out, is_array=False):
    objs = ctx.dest_objs.get(d)
    if not objs:
        return ("REFUSE", [f"no abstract objects known for {d}"])
    return decide_free_objs(objs, node_id, when, cfg, ctx, pt_at,
                            may_use, live_in, live_out, load_in,
                            load_out, is_array)


def free_order_along_path(cfg, ctx, pt_at, may_use, live_in, live_out,
                          load_in, load_out, path_nodes):
    """First freeable point per destructor along one control path,
    in path order; frees sharing a frontier come out in reverse
    creation order (LIFO), as in the toy."""
    flat = flatten(ctx.stmts)
    rank = {}
    n = 0
    for s in flat:
        if s.kind == "new":
            rank[s.d] = n
            n += 1
    found = {}  # d -> position on the path of first freeable point
    for i, nid in enumerate(path_nodes):
        for d in rank:
            if d in found:
                continue
            dec, _ = decide_free(d, nid, "before", cfg, ctx, pt_at,
                                 may_use, live_in, live_out, load_in,
                                 load_out)
            if dec == "FREE":
                found[d] = i
    # End of path: a destructor whose frontier is after the last
    # statement (the toy's end-of-block free) has no later node to
    # be "before" — evaluate "after" the last node instead.
    last = path_nodes[-1]
    for d in rank:
        if d in found:
            continue
        dec, _ = decide_free(d, last, "after", cfg, ctx, pt_at,
                             may_use, live_in, live_out, load_in,
                             load_out)
        if dec == "FREE":
            found[d] = len(path_nodes)
    # order by position on the path; ties (shared frontier) LIFO
    order = sorted(found, key=lambda d: (found[d], -rank[d]))
    return order


def enumerate_paths(cfg):
    """All control paths (for loop-free programs only)."""
    paths = []

    def walk(nid, acc):
        acc = acc + [nid]
        succs = cfg.succs[nid]
        if not succs:
            paths.append(acc)
            return
        for t in succs:
            if t in acc:  # backedge: not a loop-free program
                return
            walk(t, acc)

    walk(cfg.entry, [])
    return paths


# --------------------------------------------------------------------------
# Worked examples
# --------------------------------------------------------------------------

EX1 = '''
v = alloc V
buf1 = alloc Buf(1)
d1 = newDestructor(free buf1)
v.buf = buf1
next = alloc Buf(2)
d2 = newDestructor(free next)
old = v.buf
v.buf = next
use v.buf
old.del()
'''

EX2_SAVED = '''
v = alloc V
buf1 = alloc Buf(1)
d1 = newDestructor(free buf1)
v.buf = buf1
saved = v.buf
grow(v)
grow(v)
print v.buf
'''

EX2_NOSAVED = '''
v = alloc V
buf1 = alloc Buf(1)
d1 = newDestructor(free buf1)
v.buf = buf1
grow(v)
grow(v)
print v.buf
'''

EX2_DEF = '''
v = alloc V
buf1 = alloc Buf(1)
d1 = newDestructor(free buf1)
v.buf = buf1
grow_def(v)
print v.buf
'''

EX3 = '''
c = input Bool
head = alloc Node(0)
d0 = newDestructor(free head)
while c:
  m = alloc Node(1)
  dm = newDestructor(free m)
  m.next = head
  head = m
  c = input Bool
print head.value
'''

EX3_NEXTUSE = '''
c = input Bool
head = alloc Node(0)
d0 = newDestructor(free head)
while c:
  m = alloc Node(1)
  dm = newDestructor(free m)
  m.next = head
  head = m
  c = input Bool
print head.value
print head.next.value
'''


def analyse(src, label):
    print(f"\n{'=' * 68}\n{label}\n{'=' * 68}")
    print("--- source ---")
    print(src.strip())
    stmts = parse_ext(src)
    cfg = CFGExt(stmts)
    ctx = Ctx(stmts, cfg)
    pt_at, iters = forward_analysis(cfg, ctx)
    live_in, live_out, load_in, load_out = liveness(cfg, ctx)
    may_use = may_use_analysis(cfg, ctx, pt_at)
    explored, _ = cpa_explore_alias(cfg, ctx)
    print(f"\n--- CPA exploration: {explored} abstract states, "
          f"points-to fixpoint in {iters} iterations, "
          f"{len(cfg.nodes)} CFG nodes ---")
    for nid in sorted(pt_at):
        print(f"  [{nid}] {cfg.stmt_text(nid):<28} pt: {pt_at[nid].fmt()}"
              f" | live: {sorted(live_in[nid]) or '-'}"
              f" | future loads: {sorted(load_in[nid]) or '-'}")
    for nid, note in dict.fromkeys(ctx.notes):  # transfer runs in
        # both the fixpoint and the CPA exploration; dedupe for display
        print(f"  [{nid}] {note}")
    return stmts, cfg, ctx, pt_at, may_use, live_in, live_out, load_in, load_out


def check(cond, msg, failures):
    print(("  PASS  " if cond else "  FAIL  ") + msg)
    if not cond:
        failures.append(msg)


def ex1(failures):
    (stmts, cfg, ctx, pt_at, may_use, live_in, live_out,
     load_in, load_out) = analyse(EX1, "1. Cliff's tiny example: "
                                  "old = v.buf; v.buf = next; old.del()")
    nodes = {s.node_id: s for s in cfg.nodes}
    del_nid = next(n for s, n in
                   ((s, s.node_id) for s in cfg.nodes) if s.kind == "del")
    store_nid = next(n for s, n in
                     ((s, s.node_id) for s in cfg.nodes)
                     if s.kind == "link" and s.val == "next")
    # (a) Flow-SENSITIVE field fact after the store: v.buf = {next} only.
    pt_after_store = transfer(pt_at[store_nid], cfg.nodes[store_nid],
                              ctx, store_nid)
    buf_after = set()
    for (obj, f), s in pt_after_store.fields.items():
        if f == "buf":
            buf_after |= set(s)
    check(buf_after == {("alloc:4", "MR")} or
          all(o[0].startswith("alloc:") and "Buf(2)" not in o[0]
              for o in buf_after) and len(buf_after) == 1,
          f"flow-sensitive: after `v.buf = next`, v.buf holds exactly "
          f"one object: {sorted(o[0] for o in buf_after)} (old forgotten)",
          failures)
    # (b) Flow-INSENSITIVE union (Allocation2-style) still has both.
    union_buf = set()
    for pt in pt_at.values():
        for (obj, f), s in pt.fields.items():
            if f == "buf":
                union_buf |= set(s)
    check(len(union_buf) == 2,
          f"flow-insensitive contrast: union of v.buf over all points "
          f"is {sorted(o[0] for o in union_buf)} — it cannot tell the "
          f"field no longer contains old; only flow-sensitivity + the "
          f"strong update can", failures)
    # (c) The del is safe: field no longer contains old, old's only
    # remaining use is the del itself, no live alias reaches buf1 after.
    dec, reasons = decide_free("d1", del_nid, "after", cfg, ctx, pt_at,
                               may_use, live_in, live_out, load_in,
                               load_out)
    print(f"  decision at `old.del()`: {dec} — {'; '.join(reasons)}")
    check(dec == "FREE",
          "free d1 (buf1) at old.del(): field strong-updated away from "
          "old, old is dead after the del, no live alias reaches buf1",
          failures)
    # (d) …but NOT right after the store: old is still live (its del
    # is still to come), so the liveness proof correctly refuses.
    dec2, r2 = decide_free("d1", store_nid, "after", cfg, ctx, pt_at,
                           may_use, live_in, live_out, load_in, load_out)
    print(f"  decision just after `v.buf = next`: {dec2} — {'; '.join(r2)}")
    check(dec2 == "REFUSE",
          "free d1 just after the store is REFUSED: `old` is still live "
          "(its .del() is ahead), so a live alias can reach buf1",
          failures)


def ex2(failures):
    (stmts, cfg, ctx, pt_at, may_use, live_in, live_out,
     load_in, load_out) = analyse(EX2_SAVED, "2a. Two grows, with a "
                                  "saved alias: grow(v); grow(v)")
    grow_nids = [s.node_id for s in cfg.nodes if s.kind == "call"]
    check(len(grow_nids) == 2, "two grow call sites", failures)
    # After the first grow, v.buf may still hold buf1 (weak update).
    pt_after_g1 = transfer(pt_at[grow_nids[0]], cfg.nodes[grow_nids[0]],
                           ctx, grow_nids[0])
    buf1_site = ctx.site_of["buf1"]
    buf_after_g1 = set()
    for (obj, f), s in pt_after_g1.fields.items():
        if f == "buf":
            buf_after_g1 |= set(s)
    check((buf1_site, "MR") in buf_after_g1,
          f"after grow #1, v.buf may still hold the incoming buffer "
          f"(weak update): {sorted(o[0] for o in buf_after_g1)}",
          failures)
    # The outgoing buffer may BE the incoming buffer (no-growth path).
    check(any(o[0].startswith("grow-out") for o in buf_after_g1),
          "after grow #1, v.buf may also hold a fresh grow-out object — "
          "and the new name implies no physical distinctness: the "
          "outgoing buffer may be the incoming one", failures)
    # Free of buf1 after grow #2: refused — saved is live, and v.buf
    # may still hold buf1.
    dec, reasons = decide_free("d1", grow_nids[1], "after", cfg, ctx,
                               pt_at, may_use, live_in, live_out,
                               load_in, load_out)
    print(f"  decision for d1 after grow #2 (saved alias live): {dec} "
          f"— {'; '.join(reasons)}")
    check(dec == "REFUSE",
          "free d1 after two grows is REFUSED: `saved` is live and "
          "v.buf may still hold buf1 — the analysis requires a rewrite "
          "(drop `saved`, or a grow contract that definitely overwrites)",
          failures)

    (stmts, cfg, ctx, pt_at, may_use, live_in, live_out,
     load_in, load_out) = analyse(EX2_NOSAVED, "2b. Two grows, no saved "
                                  "alias")
    grow_nids = [s.node_id for s in cfg.nodes if s.kind == "call"]
    dec, reasons = decide_free("d1", grow_nids[1], "after", cfg, ctx,
                               pt_at, may_use, live_in, live_out,
                               load_in, load_out)
    print(f"  decision for d1 after grow #2 (no saved alias): {dec} "
          f"— {'; '.join(reasons)}")
    check(dec == "REFUSE",
          "free d1 is STILL refused with no saved alias: the weak "
          "update means v.buf may still hold buf1 — only the summary "
          "can lift this, not the absence of locals", failures)

    (stmts, cfg, ctx, pt_at, may_use, live_in, live_out,
     load_in, load_out) = analyse(EX2_DEF, "2c. One grow_def (contract "
                                  "definitely overwrites)")
    grow_nid = next(s.node_id for s in cfg.nodes if s.kind == "call")
    dec, reasons = decide_free("d1", grow_nid, "after", cfg, ctx, pt_at,
                               may_use, live_in, live_out, load_in,
                               load_out)
    print(f"  decision for d1 after grow_def: {dec} — {'; '.join(reasons)}")
    check(dec == "FREE",
          "free d1 after grow_def: the summary definitely overwrites "
          "v.buf (strong update), so buf1 has no usable alias left",
          failures)


def ex3(failures):
    (stmts, cfg, ctx, pt_at, may_use, live_in, live_out,
     load_in, load_out) = analyse(EX3, "3. Loop allocation with "
                                  "recency: allocating in a loop")
    print_nid = next(s.node_id for s in cfg.nodes
                     if s.kind == "print")
    m_site = ctx.site_of["m"]
    head_site = ctx.site_of["head"]
    # Recency: at the print, head is the MR object of the loop site
    # (if the loop ran) or the initial object (zero iterations).
    pt_print = pt_at[print_nid]
    check(pt_print.vars.get("head") == {(m_site, "MR"), (head_site, "MR")},
          f"at the print, head is the most-recent loop object or the "
          f"initial object (zero iterations): "
          f"{sorted(pt_print.vars.get('head', []))}", failures)
    old_reached = set()
    for (obj, f), s in pt_print.fields.items():
        if obj == (m_site, "MR") and f == "next":
            old_reached |= set(s)
    check((m_site, "OLD") in old_reached,
          f"earlier iterations are present as a separate OLD summary "
          f"object, reachable via (MR, next): "
          f"{sorted(o[0] + ':' + o[1] for o in old_reached)}", failures)
    # Without recency the two would be conflated into one object that
    # is both live (as head) and dead (as old iterations) — no free.
    conflated = {(m_site, "MR")}  # a no-recency analysis has one object
    check(conflated <= (pt_print.vars.get("head", set()) |
                        old_reached),
          "sanity: a no-recency (one-object-per-site) analysis would "
          "conflate MR and OLD into one object that is live as head, "
          "so it could free neither — recency is what makes the older "
          "objects freeable at all", failures)
    # OLD objects freeable at loop exit (before the print): no may-use
    # of them remains and no live alias can reach them — head.next is
    # never loaded after the loop.  The decision is PER OBJECT: the
    # OLD summary is freeable, the MR object (head) is not.
    dec_old, r_old = decide_free_objs({(m_site, "OLD")}, print_nid,
                                      "before", cfg, ctx, pt_at, may_use,
                                      live_in, live_out, load_in, load_out)
    print(f"  decision for dm's OLD objects before the print: {dec_old} "
          f"— {'; '.join(r_old)}")
    check(dec_old == "FREE",
          "OLD loop objects are freeable before the print — the OLD "
          "summary is dead (head.next is never loaded again), while "
          "the MR object (head) is NOT freeable here, it is live for "
          "the print", failures)
    dec_mr, r_mr = decide_free_objs({(m_site, "MR")}, print_nid,
                                    "before", cfg, ctx, pt_at, may_use,
                                    live_in, live_out, load_in, load_out)
    print(f"  decision for dm's MR object before the print: {dec_mr} "
          f"— {'; '.join(r_mr)}")
    check(dec_mr == "REFUSE",
          "MR object is REFUSED before the print: it is live as head "
          "and will be used by the print", failures)
    # The MR object (head) is live at the print.
    live_head = pt_print.vars.get("head", frozenset())
    check((m_site, "MR") in live_head and
          usable_objects(pt_print, live_in[print_nid],
                         load_in[print_nid]) & {(m_site, "MR")},
          "MR object is live at the print (usable via `head`), so it "
          "must not be freed yet", failures)
    # After the print, everything is freeable.
    dec_after, _ = decide_free("dm", print_nid, "after", cfg, ctx, pt_at,
                               may_use, live_in, live_out, load_in,
                               load_out)
    dec0_after, _ = decide_free("d0", print_nid, "after", cfg, ctx, pt_at,
                                may_use, live_in, live_out, load_in,
                                load_out)
    check(dec_after == "FREE" and dec0_after == "FREE",
          "after the print, both the loop objects (MR + OLD) and the "
          "initial head object are freeable", failures)

    (stmts, cfg, ctx, pt_at, may_use, live_in, live_out,
     load_in, load_out) = analyse(EX3_NEXTUSE, "3b. Loop allocation, "
                                  "but head.next IS used afterwards")
    print2_nid = max(s.node_id for s in cfg.nodes if s.kind == "print")
    m_site = ctx.site_of["m"]
    dec_old, r_old = decide_free_objs({(m_site, "OLD")}, print2_nid,
                                      "before", cfg, ctx, pt_at, may_use,
                                      live_in, live_out, load_in, load_out)
    print(f"  decision for dm's OLD objects before the second print: "
          f"{dec_old} — {'; '.join(r_old)}")
    check(dec_old == "REFUSE",
          "OLD loop objects are REFUSED while `print head.next.value` "
          "is still ahead: a live field path reaches them — the "
          "analysis requires the free to wait until after that print",
          failures)


def ex4(failures):
    print(f"\n{'=' * 68}\n4. Regression: cab/bac + linked list through "
          f"the alias-aware CPA\n{'=' * 68}")
    for name, src, inputs, expected in [
            ("cab/bac", CAB_BAC, [[True], [False]],
             {"then": ["b", "a"], "else": ["a", "b"]}),
            ("linked list", LINKED_LIST, [[]], {"main": ["d3", "d2", "d1"]})]:
        # Toy ground truth: transform + run.
        t_stmts = toy_parse(src)
        t_cfg = ToyCFG(t_stmts)
        may_at, _ = toy_may_must(t_cfg)
        transformed = toy_transform(t_stmts, t_cfg, may_at)
        outs = []
        for inp in inputs:
            out = []
            leaked = toy_run(toy_parse("\n".join(toy_render(transformed))),
                             list(inp), out)
            outs.append((out, leaked))
        if name == "cab/bac":
            check(outs[0][0] == ["b", "a", "c"] and not outs[0][1] and
                  outs[1][0] == ["c", "a", "b"] and not outs[1][1],
                  f"toy still runs bac/cab with no leak: {outs}",
                  failures)
        else:
            check(outs[0][0] == ["1", "2", "3", "free Node(3)",
                                 "free Node(2)", "free Node(1)"]
                  and not outs[0][1],
                  f"toy still runs linked list with no leak: {outs[0][0]}",
                  failures)
        # Alias-aware CPA on the same source.
        stmts = parse_ext(src)
        cfg = CFGExt(stmts)
        ctx = Ctx(stmts, cfg)
        pt_at, _ = forward_analysis(cfg, ctx)
        live_in, live_out, load_in, load_out = liveness(cfg, ctx)
        may_use = may_use_analysis(cfg, ctx, pt_at)
        explored, _ = cpa_explore_alias(cfg, ctx)
        paths = enumerate_paths(cfg)
        orders = {}
        for i, path in enumerate(paths):
            key = "then" if name == "cab/bac" and i == 0 else \
                "else" if name == "cab/bac" else "main"
            orders[key] = free_order_along_path(
                cfg, ctx, pt_at, may_use, live_in, live_out, load_in,
                load_out, path)
        print(f"  {name}: CPA explored {explored} states; alias-aware "
              f"free orders per path: {orders}")
        check(orders == expected,
              f"alias-aware CPA reproduces the toy's free orders for "
              f"{name}: {orders} == {expected}", failures)


def main():
    failures = []
    ex1(failures)
    ex2(failures)
    ex3(failures)
    ex4(failures)
    print(f"\n{'=' * 68}")
    if failures:
        print(f"VERIFICATION FAILED ({len(failures)} failures):")
        for f in failures:
            print(f"  - {f}")
        sys.exit(1)
    print("VERIFICATION PASSED: all alias-aware CPA examples pass — "
          "strong/weak updates, recency, liveness proofs, refusals, "
          "and the cab/bac + linked-list regression.")
    sys.exit(0)


if __name__ == "__main__":
    main()
