#!/bin/sh
# Rebuild everything and re-run all demo programs, capturing outputs.
# Run from demo/.
set -e
./build.sh
./linked_list > linked_list.out 2> linked_list.track
./cab_bac 1 > cab_bac_true.out 2> cab_bac_true.track
./cab_bac 0 > cab_bac_false.out 2> cab_bac_false.track
./tree > tree.out 2> tree.track
# Re-render all DOT files to SVG.
for f in ../prototype/son_*.dot linked_list_cfg.dot cab_bac_cfg.dot tree_cfg.dot; do
    b=$(basename "$f" .dot)
    dot -Tsvg "$f" -o "$b.svg"
done
python3 gen_page.py
echo "--- linked_list ---"; cat linked_list.out; cat linked_list.track
echo "--- cab_bac 1 ---"; cat cab_bac_true.out; cat cab_bac_true.track
echo "--- cab_bac 0 ---"; cat cab_bac_false.out; cat cab_bac_false.track
echo "--- tree ---"; cat tree.out; cat tree.track
