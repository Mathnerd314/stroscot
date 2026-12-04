/* track.h — malloc/free accounting for the demo.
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
