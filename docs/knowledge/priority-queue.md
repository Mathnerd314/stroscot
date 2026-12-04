# Priority queue — splitting budget across PRs

Budget is split by priority, not first-come-first-served. Each run is a 10% slice.
A PR is a checkpoint when a run stops; human approves or iterates.

## Order

1. **Hard prerequisites first.** A task cannot meaningfully run without its input.
2. **Highest-risk assumption next.** Spiral rule: what assumption, if false, would invalidate the most remaining work?
3. **Highest value / most reusable next.** A pass or contract other work builds on.
4. **Then the rest, in dependency order.**

## Queue (v0.1)

| Priority | Task | SpecClause | Why here | Budget |
|---|---|---|---|---|
| 1 | Implement finalizer liveness-frontier insertion | spec:finalizer-frontier | Spec closed, tests known, cheapest real probe of the whole loop | 10% run 1 |
| 2 | Collect external exact quotes for finalizer precedents | — | Turns unchecked claims into grounded Passages; blocks critical mass | 10% run, or human / research run |
| 3 | Frontier algorithmic test harness | spec:finalizer-frontier | Algorithmic test is prose only — no harness yet | next slice |
| 4 | Logic-programming decision (to be chosen by chair) | TBD | Allan's actual interest; run WG discussion shape there next | after finalizer probe |

## Rules

- No agent starts from an unadopted SpecClause.
- A run that spends its slice without a checkpoint PR has failed the loop, not the task — record what it burned on.
- Lessons from a run go in as tests / rules / guidelines before the next slice is spent.
- Reserve is not a slice: keep a small reserve for chair review / fix-forward, not for implementation runs.
