/* track.c — see track.h. */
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
    /* glibc may reuse a just-freed address: it is live again, not dead. */
    for (size_t i = 0; i < g_dead_n; i++)
        if (g_dead[i] == p) { g_dead[i] = g_dead[--g_dead_n]; break; }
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
