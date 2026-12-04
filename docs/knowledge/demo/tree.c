/* tree.c — HAND-WRITTEN C, not produced by the toy parser.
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
