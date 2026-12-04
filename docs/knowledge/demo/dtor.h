/* dtor.h — the toy language's destructors, in real C.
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
