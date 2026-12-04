/* region.h — a bump allocator over a fixed buffer.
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
