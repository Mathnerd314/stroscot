#!/bin/sh
# Build all demo programs.  Run from demo/.
set -e
CC=${CC:-gcc}
CFLAGS="-Wall -Wextra -O0 -g"
$CC $CFLAGS -o linked_list linked_list.c track.c
$CC $CFLAGS -o cab_bac cab_bac.c track.c
$CC $CFLAGS -o tree tree.c track.c
echo "built: linked_list cab_bac tree"
