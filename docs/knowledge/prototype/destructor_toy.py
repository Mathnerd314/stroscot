#!/usr/bin/env python3
"""Toy destructor demo — source-to-source transformation.

Stroscot finalizer, toy scale.  From docs/LanguageSemantics/AdvancedFeatures/
Resource-Management.md:

    transform c =
      if !(could_call (Use f) c || could_call (UseForever f) c)
        reduce (free {continuation = c})
      else if will_definitely_call (UseForever f) c
        reduce c
      else
        ... reduce (c { continuation = transform c' })

`could_call` / `will_definitely_call` are reachability / liveness queries
on the control-flow automaton (CFA).  They are answered here with the
CPAchecker algorithm from docs/Architecture/Verification.md:
a configurable program analysis with a transfer operator, a merge
operator, and a stop (coverage) operator, exploring reachable abstract
states until every new state is covered.

The demo is source-to-source: the input program has no `free` calls at
all.  The output program is the same program with `free` calls inserted
at the live->dead frontier — the first point where it is statically known
that `use` will not be called again.  At a shared frontier, frees run
in reverse creation order (LIFO).

Usage:  python3 destructor_toy.py
"""
from __future__ import annotations

import sys
from collections import deque


# ---------------------------------------------------------------- parsing
# Tiny language, 2-space indent, `if x:` / `else:` only.
#   x = newDestructor(print "a")      |  x = newDestructor(free n1)
#   x = alloc Node(1)                 |  x = input Bool
#   print "b" | print n1.value        |  use d | useForever d
#   n1.next = n2                      |  exit

class Stmt:
    def __init__(self, kind, **kw):
        self.kind = kind
        self.__dict__.update(kw)
        self.node_id = None

    def __repr__(self):
        return f"Stmt({self.kind}, {self.__dict__})"


def parse(src):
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
            elif text == "else:":
                raise ValueError("else without if")
            elif text == "exit":
                stmts.append(Stmt("exit"))
            elif text.startswith("useForever "):
                stmts.append(Stmt("useForever", d=text[11:].strip()))
            elif text.startswith("use "):
                stmts.append(Stmt("use", d=text[4:].strip()))
            elif text.startswith("free "):
                stmts.append(Stmt("free", d=text[5:].strip()))
            elif text.startswith("print "):
                stmts.append(Stmt("print", expr=text[6:].strip()))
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
                else:
                    stmts.append(Stmt("assign", var=lhs, expr=rhs))
            else:
                raise ValueError(f"cannot parse: {text!r}")
        return stmts

    return parse_block(0)


def render(stmts, indent=0):
    out = []
    pad = "  " * indent
    for s in stmts:
        if s.kind == "if":
            out.append(f"{pad}if {s.cond}:")
            out += render(s.then, indent + 1)
            if s.els:
                out.append(f"{pad}else:")
                out += render(s.els, indent + 1)
        elif s.kind == "new":
            out.append(f"{pad}{s.d} = newDestructor({s.free_expr})")
        elif s.kind == "alloc":
            out.append(f"{pad}{s.var} = alloc {s.what}")
        elif s.kind == "input":
            out.append(f"{pad}{s.var} = input Bool")
        elif s.kind == "link":
            out.append(f"{pad}{s.obj}.{s.field} = {s.val}")
        elif s.kind in ("use", "useForever", "free"):
            out.append(f"{pad}{s.kind} {s.d}")
        elif s.kind == "print":
            out.append(f"{pad}print {s.expr}")
        elif s.kind == "exit":
            out.append(f"{pad}exit")
        elif s.kind == "assign":
            out.append(f"{pad}{s.var} = {s.expr}")
    return out


# ---------------------------------------------------------------- CFG
# One node per statement.  An `if` node branches to its first then/else
# statement (or to the statement after the if, if that branch is empty).

class CFG:
    def __init__(self, stmts):
        self.nodes = []          # Stmt, in creation order
        self.succs = {}          # node_id -> [node_id]
        self._build(stmts, after=None)

    def _build(self, stmts, after):
        # returns first node id of this block, or `after` if empty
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
            else:
                s.node_id = len(self.nodes)
                self.nodes.append(s)
                self.succs[s.node_id] = [nxt] if nxt is not None else []
                nxt = s.node_id
        return nxt

    @property
    def entry(self):
        # first node created last = entry; find node with no predecessors
        preds = {s for ss in self.succs.values() for s in ss}
        roots = [s.node_id for s in self.nodes if s.node_id not in preds]
        return roots[0] if roots else None


def destructors(cfg):
    # cfg.nodes are appended in reverse execution order, so reverse
    # to get creation order
    return [s.d for s in reversed(cfg.nodes) if s.kind == "new"]


# ------------------------------------------------- CPAchecker exploration
# Abstract state: (node_id, frozenset(active destructors)).
# transfer: new adds, useForever removes, others keep.
# merge_join: same pc, union active sets.  stop_sep / stop_join: a state is
# covered if an already-reached state at the same pc has a superset of
# its active set.

def cpa_explore(cfg):
    reached = {}   # node_id -> list[frozenset]  (merged)
    wait = deque()
    init = (cfg.entry, frozenset())
    wait.append(init)
    reached.setdefault(cfg.entry, []).append(frozenset())
    explored = 0
    while wait:
        pc, active = wait.popleft()
        explored += 1
        stmt = cfg.nodes[pc]
        active2 = set(active)
        if stmt.kind == "new":
            active2.add(stmt.d)
        elif stmt.kind == "useForever":
            active2.discard(stmt.d)
        active2 = frozenset(active2)
        for succ in cfg.succs[pc]:
            covered = any(active2 <= old for old in reached.get(succ, []))
            if covered:
                continue  # stop operator: covered, do not explore
            # merge_join: merge with existing states at succ
            merged = set(reached.get(succ, []))
            merged = {a for a in merged if not a <= active2}
            merged.add(active2)
            reached[succ] = list(merged)
            wait.append((succ, active2))
    return explored, reached


# ------------------------------------------- may / must use (backward)
def may_must(cfg):
    ds = destructors(cfg)
    # node var -> destructor: `d = newDestructor(free n)` ties d to n, so
    # any operation on n (print n.value, n.next = ..., print n.next.value)
    # counts as a use of d.
    node_of = {}
    for s in cfg.nodes:
        if s.kind == "new" and s.free_expr.startswith("free "):
            node_of[s.free_expr[5:].strip()] = s.d

    def uses(stmt, d):
        if stmt.kind == "use" and stmt.d == d:
            return True
        # any node var mentioned in the statement uses its destructor
        text = ""
        if stmt.kind == "print":
            text = stmt.expr
        elif stmt.kind == "link":
            text = f"{stmt.obj} {stmt.val}"
        import re as _re
        names = _re.findall(r"[A-Za-z_][A-Za-z0-9_]*", text)
        return any(node_of.get(n) == d for n in names)

    may_at = {d: {} for d in ds}   # node_id -> bool: use(d) reachable from here
    must_at = {d: {} for d in ds}
    for d in ds:
        for s in cfg.nodes:
            may_at[d][s.node_id] = uses(s, d)
            must_at[d][s.node_id] = uses(s, d)
    changed = True
    while changed:
        changed = False
        for d in ds:
            for s in cfg.nodes:
                succs = cfg.succs[s.node_id]
                if not succs:
                    continue
                new_may = may_at[d][s.node_id] or any(
                    may_at[d][x] for x in succs)
                new_must = must_at[d][s.node_id] or all(
                    must_at[d][x] for x in succs)
                if new_may != may_at[d][s.node_id] or \
                        new_must != must_at[d][s.node_id]:
                    may_at[d][s.node_id] = new_may
                    must_at[d][s.node_id] = new_must
                    changed = True
    return may_at, must_at


# ------------------------------------------------------- transformation
# Insert `free d` before the first statement where d is dead (may_at is
# False), in reverse creation order at a shared frontier.  A free is
# also inserted after a `use` when nothing after it can use d again —
# that falls out of the same check at the next statement.

def transform(stmts, cfg, may_at):
    order = destructors(cfg)
    rank = {d: i for i, d in enumerate(order)}

    def live_at(stmt):
        return {d for d in order if may_at[d].get(stmt.node_id, False)}

    def xform_block(block, live_after_block, created, freed):
        # created / freed are the sets on entry to this block, shared
        # with the enclosing block for sequential code, but *copied*
        # for each branch of an if: a free in one branch must not
        # suppress the free in the other branch (different paths).
        out = []
        for i, s in enumerate(block):
            # destructors dead at entry to this statement get freed first
            dead = [d for d in created - freed
                    if d not in live_at(s)]
            for d in sorted(dead, key=lambda d: -rank[d]):
                out.append(Stmt("free", d=d))
                freed.add(d)
            if s.kind == "if":
                # live after the if = live at the next statement, or
                # live_after_block if this is the last statement
                after = live_at(block[i + 1]) if i + 1 < len(block) \
                    else set(live_after_block)
                then, tc, tf = xform_block(
                    s.then, after, set(created), set(freed))
                els, ec, ef = xform_block(
                    s.els, after, set(created), set(freed))
                s.then, s.els = then, els
                created |= tc | ec
                # freed on *both* paths stays freed after the merge
                freed |= tf & ef
                out.append(s)
            else:
                out.append(s)
                if s.kind == "new":
                    created.add(s.d)
                if s.kind == "useForever":
                    freed.add(s.d)
        # end of block: anything still created, not freed, and not live
        # after the block is freed here (shared frontier, LIFO)
        dead = [d for d in created - freed if d not in live_after_block]
        for d in sorted(dead, key=lambda d: -rank[d]):
            out.append(Stmt("free", d=d))
            freed.add(d)
        return out, created, freed

    out, _, _ = xform_block(stmts, set(), set(), set())
    return out


# ------------------------------------------------------------- interpreter
def run(stmts, inputs, out):
    class _Exit(Exception):
        pass

    env = {}       # var -> value
    dest = {}      # d -> (free_expr, freed)
    nodes = {}     # var -> dict(value, links)

    def do_free(d):
        expr, freed = dest[d]
        if freed:
            raise RuntimeError(f"double free of {d}")
        dest[d] = (expr, True)
        if expr.startswith('print "') and expr.endswith('"'):
            out.append(expr[7:-1])
        elif expr.startswith("free "):
            v = expr[5:].strip()
            out.append(f"free {nodes[v]['what']}")
        else:
            out.append(expr)

    def exec_block(block):
        for s in block:
            if s.kind == "new":
                dest[s.d] = (s.free_expr, False)
            elif s.kind == "alloc":
                what = s.what  # Node(1)
                val = what[what.index("(") + 1:what.index(")")] \
                    if "(" in what else what
                nodes[s.var] = {"what": what, "value": val}
            elif s.kind == "input":
                env[s.var] = inputs.pop(0)
            elif s.kind == "print":
                for e in s.expr.split(","):
                    e = e.strip()
                    if e.startswith('"') and e.endswith('"'):
                        out.append(e[1:-1])
                    elif "." in e:
                        # chained field access: n1.next.next.value
                        cur, *fields = e.split(".")
                        cur = nodes[cur]
                        for f in fields:
                            cur = cur[f]
                        out.append(str(cur))
                    else:
                        out.append(str(env.get(e, e)))
            elif s.kind == "use":
                pass  # use delays finalization; the free is in the code
            elif s.kind == "useForever":
                dest[s.d] = (dest[s.d][0], True)
            elif s.kind == "free":
                do_free(s.d)
            elif s.kind == "link":
                nodes[s.obj][s.field] = nodes[s.val]
            elif s.kind == "if":
                exec_block(s.then if env[s.cond] else s.els)
            elif s.kind == "exit":
                raise _Exit
            elif s.kind == "assign":
                env[s.var] = s.expr
    try:
        exec_block(stmts)
    except _Exit:
        pass
    # anything never freed is a leak in the demo
    leaked = [d for d, (_, f) in dest.items() if not f]
    return leaked


# ------------------------------------------------------------------- demos
CAB_BAC = '''
a = newDestructor(print "a")
b = newDestructor(print "b")
c = input Bool
if c:
  print "c"
  exit
else:
  print "c"
  use a
  use b
  exit
'''

LINKED_LIST = '''
n1 = alloc Node(1)
d1 = newDestructor(free n1)
n2 = alloc Node(2)
d2 = newDestructor(free n2)
n3 = alloc Node(3)
d3 = newDestructor(free n3)
n1.next = n2
n2.prev = n1
n2.next = n3
n3.prev = n2
print n1.value, n2.value, n3.value
'''


def demo(name, src, inputs_list):
    print(f"\n{'=' * 68}\n{name}\n{'=' * 68}")
    print("--- original source (no free calls) ---")
    print(src.strip())
    stmts = parse(src)
    cfg = CFG(stmts)
    explored, reached = cpa_explore(cfg)
    print(f"\n--- CPAchecker exploration: {explored} abstract states "
          f"explored, {len(cfg.nodes)} CFG nodes ---")
    may_at, must_at = may_must(cfg)
    for d in destructors(cfg):
        print(f"  {d}: could_call(Use) from entry = "
              f"{may_at[d][cfg.entry]}, "
              f"will_definitely_call(Use) from entry = "
              f"{must_at[d][cfg.entry]}")
    transformed = transform(stmts, cfg, may_at)
    print("\n--- transformed source (free calls inserted) ---")
    print("\n".join(render(transformed)))
    for inputs in inputs_list:
        out = []
        leaked = run(parse("\n".join(render(transformed))),
                     list(inputs), out)
        print(f"\n--- run {name} with inputs={inputs}: {out} "
              f"{'(LEAK: ' + ', '.join(leaked) + ')' if leaked else '(no leak)'}")
    return transformed


def main():
    demo("1. cab / bac — the worked example from Resource-Management.md",
         CAB_BAC, [[True], [False]])
    demo("2. doubly-linked list — the one Rust chokes on",
         LINKED_LIST, [[]])
    print("\nRust note: a doubly-linked list needs &mut prev and &mut next "
          "on the same node — two mutable borrows, which the borrow checker "
          "rejects.  The usual Rust escape is Rc<RefCell<Node>> (runtime "
          "borrow checks, reference counting, and cycles that leak unless "
          "Weak is used) or unsafe.  Here there is no borrow checker at "
          "all: nodes are plain values with links both ways, and the "
          "destructor analysis inserts the frees, in reverse creation "
          "order, at the first point where no use can follow.")


if __name__ == "__main__":
    main()
