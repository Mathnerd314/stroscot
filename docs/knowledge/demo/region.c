/* region.c — see region.h. */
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
