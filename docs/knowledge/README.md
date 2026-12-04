# Stroscot Knowledge — implementation v0.1

Status: working scaffolding, not adopted as final. Built Dec 3, 2026, from the evening burn thread.

This folder is the knowledge DB for Stroscot, in the repo proper. The SQLite DB itself is **not** committed — it is built locally from the schema + seed files below.

## Files

- `schema-v0.1.sql` — stable kernel. Source, Passage, Claim, ApplicabilityBridge, Decision, SpecClause, Test, Task, Evidence, BudgetRun, Rule.
  - New goals are new records, not new tables. Supersede, don't mutate.
- `seed-finalizer.sql` — finalizer probe, from `architecture/finalizers.md` (local copy in the old `~/workspace/stroscot/` extracts; canonical spec is in this repo under `docs/`).
- `seed-breadth-2026-12-03.sql` — breadth pass: all MD docs under the old extracts + GitHub issues/PRs for Mathnerd314/stroscot.
- `seed-finalizer-quotes-2026-12-03.sql` — exact external quotes for the finalizer precedents (GHC, Tofte–Talpin, Rust, C++, Haskell) + first ApplicabilityBridges.
- `breadth-pass-2026-12-03.md`, `finalizer-quotes-2026-12-03.md` — reports for the two passes above.
- `github-issue-finalizer.md` — GitHub issue template for the first task.
- `priority-queue.md` — how budget is split across PRs.

Build the DB locally with:
```
python3 -c "import sqlite3; c=sqlite3.connect('stroscot-knowledge.db'); c.executescript(open('schema-v0.1.sql').read()); c.executescript(open('seed-finalizer.sql').read()); c.executescript(open('seed-breadth-2026-12-03.sql').read()); c.executescript(open('seed-finalizer-quotes-2026-12-03.sql').read()); c.commit()" plus seed-finalizer-addenda-2026-12-03.sql and seed-cpachecker-2026-12-03.sql
```
Note: the Rust early-drops clarification and the micro-mitten / ASAP-automata critique were added to the working DB after the last seed file — they need a seed file of their own before the next rebuild, or they will be lost on rebuild. See `stroscot-knowledge.db` in the working copy for the current state.

Canonical sources already in this repo — do not duplicate them here:
- `docs/references.bib` — 284 entries, including `proustASAPStaticPossible2017`
- `docs/LanguageSemantics/AdvancedFeatures/Resource-Management.md` — destructor / finalizer formula and `transform` algorithm
- `docs/LanguageSemantics/AdvancedFeatures/Destructors.md`

## Rules that are load-bearing

1. **Schema first.** Get it right or restart late.
2. **Spec first, C working-group model.** Allan is chair, agents discuss as committee members, viewpoints are Claims with dissent preserved. Adoption is Allan's.
3. **Claims build on claims, grounded in exact passages.** No bare opinion as a contribution.
4. **Two test types, always:** conformance (does it do what the spec says?) and algorithmic (does it do it the right way, with the right complexity?).
5. **Humans approve PRs, bots don't commit to master.** Bots open PRs on branches; only Allan merges to trunk. Guard-enforced, not a convention.
6. **Trunk stays green, Carbon style:** small incremental PRs, squash on merge, linear history, revert to green by default. Dependent PRs blocked until dependencies merge.
7. **Budget-boxed iteration:** "implement language" on 10% of budget. Agent stops → PR is a checkpoint. Human analyzes artifacts, says what went wrong → those become tests / rules / guidelines for the next run. Run again on another 10%.

## What is seeded (working DB, Dec 3, 21:41)

- 25 sources, 32 passages, 55 claims, 19 decisions, 11 spec clauses, 6 tests, 43 tasks, 1 evidence, 5 applicability bridges.
- Decisions: "finalizer, not destructor" and "self-still_using is prohibited" (load-bearing).
- Tests: `cab`/`bac` conformance, self-ban rejection, frontier algorithmic (harness TBD), soundness (harness TBD).
- Open gap: cleanup throwing mid-frontier → owned by `exceptions.md`.
- Next task: `task:finalizer-micromitten` — implement a micro-mitten done right prototype, formalized as an automata problem, not Proust's overlap/labeling analyses.

## Next probe

Rewrite the real finalizer GitHub issue in `github-issue-finalizer.md`, or collect the remaining external quotes. Do not build more DB tables until one of those probes kills or validates this schema.
