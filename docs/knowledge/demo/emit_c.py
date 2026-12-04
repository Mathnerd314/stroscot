#!/usr/bin/env python3
"""Emit real C for the demo, from the verified toy transform.

Source-to-source, two stages:

  toy program (no free calls)
    -> destructor_toy.transform()  (CPA live->dead frontier, verified orders)
    -> C with real malloc/free     (this file)

The free orders come from destructor_toy.py / alias_cpa.py, never from
hand-editing.  The tree program is NOT produced by the toy parser (it
has no functions/loops); tree.c is hand-written C shaped by the same CPA
reasoning — last use of every node is the traversal, so the frontier is
immediately after it, and frees run post-order (children before parent).
That is stated honestly in the README and in tree.c itself.

Usage:  python3 emit_c.py   (writes *.c, track.h, dtor.h, *.dot into demo/)
"""
from __future__ import annotations

import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "prototype"))
import destructor_toy as dt

HERE = os.path.dirname(os.path.abspath(__file__))

TRACK_H = r'''/* track.h — malloc/free accounting for the demo.
 * Every allocation goes through tracked_malloc; every free through
 * tracked_free, which aborts on a double free or a free of a pointer
 * that was never allocated.  track_report() runs at exit (atexit) and
 * prints allocs/frees; allocs == frees means no leak, by counter.
 * (No valgrind on this machine, so the counter IS the leak check.)
 */
#ifndef TRACK_H
#define TRACK_H

#include <stddef.h>

extern int g_allocs;
extern int g_frees;

void *tracked_malloc(size_t n, const char *what);
void tracked_free(void *p, const char *what);
void track_report(void);   /* atexit handler: prints counts, asserts equal */

#endif
'''

TRACK_C = r'''/* track.c — see track.h. */
#include "track.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

int g_allocs = 0;
int g_frees = 0;

/* Small sets of allocated / freed pointers (linear search; demo scale). */
static void **g_live = NULL;
static size_t g_live_n = 0, g_live_cap = 0;
static void **g_dead = NULL;
static size_t g_dead_n = 0, g_dead_cap = 0;

static int contains(void **arr, size_t n, void *p) {
    for (size_t i = 0; i < n; i++)
        if (arr[i] == p) return 1;
    return 0;
}

static void push(void ***arr, size_t *n, size_t *cap, void *p) {
    if (*n == *cap) {
        *cap = *cap ? *cap * 2 : 16;
        *arr = realloc(*arr, *cap * sizeof(void *));
        if (!*arr) { perror("realloc"); abort(); }
    }
    (*arr)[(*n)++] = p;
}

void *tracked_malloc(size_t n, const char *what) {
    void *p = malloc(n ? n : 1);
    if (!p) { perror("malloc"); abort(); }
    memset(p, 0, n);
    g_allocs++;
    push(&g_live, &g_live_n, &g_live_cap, p);
    (void)what;
    return p;
}

void tracked_free(void *p, const char *what) {
    if (!p) return;
    if (contains(g_dead, g_dead_n, p)) {
        fprintf(stderr, "DOUBLE FREE: %s (%p)\n", what, p);
        abort();
    }
    if (!contains(g_live, g_live_n, p)) {
        fprintf(stderr, "FREE OF UNTRACKED POINTER: %s (%p)\n", what, p);
        abort();
    }
    /* remove from live, add to dead */
    for (size_t i = 0; i < g_live_n; i++)
        if (g_live[i] == p) { g_live[i] = g_live[--g_live_n]; break; }
    push(&g_dead, &g_dead_n, &g_dead_cap, p);
    g_frees++;
    free(p);
}

void track_report(void) {
    fprintf(stderr, "[track] allocs=%d frees=%d live=%zu\n",
            g_allocs, g_frees, g_live_n);
    if (g_allocs != g_frees || g_live_n != 0) {
        fprintf(stderr, "[track] LEAK: allocs != frees or live pointers remain\n");
        abort();
    }
    fprintf(stderr, "[track] OK: allocs == frees, no double free, no leak\n");
}
'''

DTOR_H = r'''/* dtor.h — the toy language's destructors, in real C.
 * A destructor is a heap object too: `newDestructor(...)` mallocs a
 * Dtor, and `free d` runs its action (print a label, or free its node)
 * and then frees the Dtor itself.  So every destructor is counted in
 * the alloc/free totals, exactly as a Stroscot finalizer would be.
 */
#ifndef DTOR_H
#define DTOR_H

#include "track.h"

typedef struct Node {
    int value;
    struct Node *next, *prev, *left, *right;
} Node;

typedef struct Dtor {
    Node *node;   /* non-NULL: this destructor frees this node */
    char label;   /* non-zero: this destructor prints this char */
} Dtor;

static inline Node *node_new(int v) {
    Node *n = tracked_malloc(sizeof(Node), "Node");
    n->value = v;
    return n;
}

static inline Dtor *dtor_print(char label) {
    Dtor *d = tracked_malloc(sizeof(Dtor), "Dtor(print)");
    d->label = label;
    return d;
}

static inline Dtor *dtor_node(Node *n) {
    Dtor *d = tracked_malloc(sizeof(Dtor), "Dtor(node)");
    d->node = n;
    return d;
}

static inline void dtor_free(Dtor *d) {
    if (d->label) {
        putchar(d->label);
        putchar('\n');
    } else if (d->node) {
        printf("free Node(%d)\n", d->node->value);
        tracked_free(d->node, "Node");
    }
    tracked_free(d, "Dtor");
}

#endif
'''

# ---------------------------------------------------------------- C emitter
# Translates the *transformed* toy AST (which already contains `free`
# statements, inserted by destructor_toy.transform) into C.

def emit_expr_print(expr, indent=1):
    """One toy print expression -> C statements (one output line each)."""
    pad = "    " * indent
    out = []
    for e in expr.split(","):
        e = e.strip()
        if e.startswith('"') and e.endswith('"'):
            out.append(f'{pad}puts({e});')
        elif "." in e:
            # n1.value, or chained field access n.next.value
            parts = e.split(".")
            base = parts[0]
            acc = base
            for f in parts[1:-1]:
                acc = f"{acc}->{f}"
            last = parts[-1]
            if last == "value":
                out.append(f'{pad}printf("%d\\n", {acc}->value);')
            else:
                out.append(f'{pad}printf("%d\\n", {acc}->{last});')
        else:
            out.append(f'{pad}printf("%d\\n", {e});')
    return out


def emit_block(block, indent=1):
    pad = "    " * indent
    lines = []
    for s in block:
        if s.kind == "new":
            if s.free_expr.startswith('print "'):
                label = s.free_expr[7:-1]
                lines.append(f"{pad}Dtor *{s.d} = dtor_print('{label}');")
            elif s.free_expr.startswith("free "):
                node = s.free_expr[5:].strip()
                lines.append(f"{pad}Dtor *{s.d} = dtor_node({node});")
            else:
                raise ValueError(f"unsupported destructor: {s.free_expr}")
        elif s.kind == "alloc":
            what = s.what  # Node(1)
            val = what[what.index("(") + 1:what.index(")")]
            lines.append(f"{pad}Node *{s.var} = node_new({val});")
        elif s.kind == "input":
            lines.append(f"{pad}int {s.var} = read_bool(argc, argv);")
        elif s.kind == "print":
            lines += emit_expr_print(s.expr, indent)
        elif s.kind == "link":
            lines.append(f"{pad}{s.obj}->{s.field} = {s.val};")
        elif s.kind == "use":
            lines.append(f"{pad}/* use {s.d} */ (void){s.d};")
        elif s.kind == "useForever":
            lines.append(f"{pad}/* useForever {s.d} */ (void){s.d};")
        elif s.kind == "free":
            lines.append(f"{pad}dtor_free({s.d});")
        elif s.kind == "if":
            lines.append(f"{pad}if ({s.cond}) {{")
            lines += emit_block(s.then, indent + 1)
            if s.els:
                lines.append(f"{pad}}} else {{")
                lines += emit_block(s.els, indent + 1)
            lines.append(f"{pad}}}")
        elif s.kind == "exit":
            lines.append(f"{pad}return 0;")
        elif s.kind == "assign":
            lines.append(f"{pad}{s.var} = {s.expr};")
        else:
            raise ValueError(f"unsupported stmt: {s.kind}")
    return lines


CAB_BAC_PREAMBLE = r'''/* cab_bac.c — generated by emit_c.py from the toy program:
 *   a = newDestructor(print "a")
 *   b = newDestructor(print "b")
 *   c = input Bool
 *   if c: print "c"; exit
 *   else: print "c"; use a; use b; exit
 * The frees below were inserted by destructor_toy.transform() (CPA
 * live->dead frontier), not written by hand:
 *   then-branch: free b, free a  ->  output bac
 *   else-branch: free a after use a, free b after use b  ->  cab
 * Usage: ./cab_bac 1   (input true)   ./cab_bac 0   (input false)
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "track.h"
#include "dtor.h"

static int read_bool(int argc, char **argv) {
    if (argc > 1)
        return strcmp(argv[1], "0") != 0 && strcmp(argv[1], "false") != 0;
    char buf[16];
    if (!fgets(buf, sizeof buf, stdin)) return 0;
    return strcmp(buf, "0\n") != 0 && strncmp(buf, "false", 5) != 0;
}

int main(int argc, char **argv) {
    atexit(track_report);
'''

LINKED_LIST_PREAMBLE = r'''/* linked_list.c — generated by emit_c.py from the toy program:
 *   n1/n2/n3 = alloc Node(1/2/3), each with a destructor;
 *   links both ways (n1.next=n2, n2.prev=n1, n2.next=n3, n3.prev=n2);
 *   print n1.value, n2.value, n3.value
 * The frees below were inserted by destructor_toy.transform(): after the
 * print, in reverse creation order — free d3, d2, d1.  This is the demo
 * Rust chokes on: a doubly-linked list needs &mut prev and &mut next
 * on the same node, two mutable borrows, which the borrow checker
 * rejects.  Here the nodes are plain values with links both ways, and
 * the analysis inserts the frees.
 */
#include <stdio.h>
#include <stdlib.h>
#include "track.h"
#include "dtor.h"

int main(void) {
    atexit(track_report);
'''

TREE_C = r'''/* tree.c — HAND-WRITTEN C, not produced by the toy parser.
 * The toy parser has no functions and no loops, so it cannot express
 * a factory function.  This program is shaped by the same CPA
 * reasoning the toy transform uses, and is labelled as such:
 *
 *   Cliff's poster-child pattern: call down, build a tree, return it.
 *   build_tree() allocates 5 nodes and returns the root; main() uses
 *   the tree (in-order traversal), and after the traversal no use of
 *   any node remains — so the live->dead frontier for every node is
 *   immediately after the traversal.  free_tree() frees post-order
 *   (children before parent): freeing a parent first would leave its
 *   children reachable only through freed storage.
 *
 *   Order of frees: Node(4), Node(5), Node(2), Node(3), Node(1).
 *   (Creation order was 1, 2, 3, 4, 5; post-order is not the same as
 *   plain reverse creation order — the tree shape, not the clock,
 *   decides it.  The CPA frontier is the same for all five nodes;
 *   the order inside the frontier follows the use-dependency: a node
 *   must outlive everything reached through it.)
 */
#include <stdio.h>
#include <stdlib.h>
#include "track.h"
#include "dtor.h"

/* Factory: build a tree, return it to the caller. */
static Node *build_tree(void) {
    Node *root = node_new(1);
    Node *left = node_new(2);
    Node *right = node_new(3);
    Node *ll = node_new(4);
    Node *lr = node_new(5);
    root->left = left;
    root->right = right;
    left->left = ll;
    left->right = lr;
    return root;   /* the tree escapes the factory: allocated on the heap */
}

static void inorder(Node *n) {
    if (!n) return;
    inorder(n->left);
    printf("%d\n", n->value);
    inorder(n->right);
}

/* Post-order free: children before parent. */
static void free_tree(Node *n) {
    if (!n) return;
    free_tree(n->left);
    free_tree(n->right);
    printf("free Node(%d)\n", n->value);
    tracked_free(n, "Node");
}

int main(void) {
    atexit(track_report);
    Node *t = build_tree();
    inorder(t);
    /* Frontier: after the traversal, no use of any node remains. */
    free_tree(t);
    return 0;
}
'''


def emit_toy_program(name, src, preamble, filename):
    stmts = dt.parse(src)
    cfg = dt.CFG(stmts)
    explored, _ = dt.cpa_explore(cfg)
    may_at, _ = dt.may_must(cfg)
    transformed = dt.transform(stmts, cfg, may_at)
    body = emit_block(transformed)
    c = preamble + "\n".join(body) + "\n}\n"
    with open(os.path.join(HERE, filename), "w") as f:
        f.write(c)
    # free order per path, from the transformed source, for the README
    frees = [s.d for s in dt.parse("\n".join(dt.render(transformed)))
             if s.kind == "free"]
    return explored, frees, c


def cfg_dot(name, src, transformed_render):
    """Simple CFG/free-frontier diagram (DOT) from the transformed source."""
    stmts = dt.parse(transformed_render)
    lines = [f'digraph {name} {{',
             '    rankdir=TB;',
             '    node [shape=box, fontname=Helvetica, fontsize=10];',
             '    edge [fontname=Helvetica, fontsize=9];']
    nid = [0]

    def add(label, color=None):
        nid[0] += 1
        label = label.replace('"', '\\"')
        style = f', style=filled, fillcolor={color}' if color else ''
        lines.append(f'    n{nid[0]} [label="{label}"{style}];')
        return nid[0]

    def walk(block, prev):
        for s in block:
            if s.kind == "if":
                cur = add(f'if {s.cond}?')
                if prev is not None:
                    lines.append(f'    n{prev} -> n{cur};')
                t_end = walk(s.then, cur)
                e_end = walk(s.els, cur)
                # join: next statement follows both ends; model with a
                # merge node only if there is a following statement,
                # otherwise the ends are the exits.
                return (t_end, e_end, cur)
            elif s.kind == "free":
                cur = add(f'free {s.d}', color='"#ffcccc"')
            elif s.kind == "new":
                cur = add(f'{s.d} = newDestructor({s.free_expr})')
            elif s.kind == "alloc":
                cur = add(f'{s.var} = alloc {s.what}')
            elif s.kind == "print":
                cur = add(f'print {s.expr}')
            elif s.kind == "link":
                cur = add(f'{s.obj}.{s.field} = {s.val}')
            elif s.kind == "use":
                cur = add(f'use {s.d}')
            elif s.kind == "input":
                cur = add(f'{s.var} = input Bool')
            elif s.kind == "exit":
                cur = add('exit', color='"#cce5ff"')
            else:
                cur = add(str(s.kind))
            if prev is not None and not isinstance(prev, tuple):
                lines.append(f'    n{prev} -> n{cur};')
            prev = cur
        return prev

    end = walk(stmts, None)
    lines.append('}')
    return "\n".join(lines) + "\n"


def main():
    # shared headers
    with open(os.path.join(HERE, "track.h"), "w") as f:
        f.write(TRACK_H)
    with open(os.path.join(HERE, "track.c"), "w") as f:
        f.write(TRACK_C)
    with open(os.path.join(HERE, "dtor.h"), "w") as f:
        f.write(DTOR_H)

    # 1. doubly-linked list (CPA transform -> C)
    stmts = dt.parse(dt.LINKED_LIST)
    cfg = dt.CFG(stmts)
    explored_ll, _ = dt.cpa_explore(cfg)
    may_at, _ = dt.may_must(cfg)
    transformed_ll = dt.transform(stmts, cfg, may_at)
    ll_render = "\n".join(dt.render(transformed_ll))
    body = emit_block(dt.parse(ll_render))
    with open(os.path.join(HERE, "linked_list.c"), "w") as f:
        f.write(LINKED_LIST_PREAMBLE + "\n".join(body) + "\n}\n")
    with open(os.path.join(HERE, "linked_list_cfg.dot"), "w") as f:
        f.write(cfg_dot("linked_list", dt.LINKED_LIST, ll_render))

    # 2. cab/bac (CPA transform -> C)
    stmts = dt.parse(dt.CAB_BAC)
    cfg = dt.CFG(stmts)
    explored_cb, _ = dt.cpa_explore(cfg)
    may_at, _ = dt.may_must(cfg)
    transformed_cb = dt.transform(stmts, cfg, may_at)
    cb_render = "\n".join(dt.render(transformed_cb))
    body = emit_block(dt.parse(cb_render))
    with open(os.path.join(HERE, "cab_bac.c"), "w") as f:
        f.write(CAB_BAC_PREAMBLE + "\n".join(body) + "\n}\n")
    with open(os.path.join(HERE, "cab_bac_cfg.dot"), "w") as f:
        f.write(cfg_dot("cab_bac", dt.CAB_BAC, cb_render))

    # 3. binary tree factory (hand-written, CPA-shaped; see tree.c header)
    with open(os.path.join(HERE, "tree.c"), "w") as f:
        f.write(TREE_C)
    tree_dot = '''digraph tree {
    rankdir=TB;
    node [shape=box, fontname=Helvetica, fontsize=10];
    edge [fontname=Helvetica, fontsize=9];
    build [label="build_tree()\\nnew Node(1) root\\nnew Node(2) left\\nnew Node(3) right\\nnew Node(4) ll\\nnew Node(5) lr\\nreturn root"];
    use [label="main: inorder(t)\\nprints 4 2 5 1 3\\n(last use of every node)"];
    frontier [label="FRONTIER: no use remains", style=filled, fillcolor="#ffcccc"];
    free [label="free_tree(t) post-order\\nfree Node(4), Node(5), Node(2),\\nNode(3), Node(1)"];
    build -> use;
    use -> frontier;
    frontier -> free;
}
'''
    with open(os.path.join(HERE, "tree_cfg.dot"), "w") as f:
        f.write(tree_dot)

    print(f"linked_list: CPA explored {explored_ll} states")
    print(f"cab_bac: CPA explored {explored_cb} states")
    print("wrote linked_list.c, cab_bac.c, tree.c, track.h, track.c, dtor.h")
    print("wrote linked_list_cfg.dot, cab_bac_cfg.dot, tree_cfg.dot")


if __name__ == "__main__":
    main()
