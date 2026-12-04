# GitHub issue template — Implement finalizer liveness-frontier insertion

**Title:** Implement finalizer liveness-frontier insertion

**SpecClause (adopted wording, link — not a copy):**
- "Insert cleanup at the live→dead frontier: the first program point where `still_using` is *definitely not called*."
- "At a shared frontier, cleanups run in reverse creation order (LIFO)."

**Decision:**
- "finalizer, not destructor" — placement-visibility axis, not timing.
- Self-`still_using` prohibited — load-bearing, use-after-kill. Other finalizers' uses are fine.

**Claims / Passages:** link to knowledge DB — `dec:finalizer-naming`, `dec:finalizer-self-ban`, 11 passages in `stroscot-knowledge.db`.
- Gap, named: external exact quotes not yet collected — GHC `touch#`, Tofte–Talpin, Rust MIR drops, C++ destructor placement, Haskell `finally`/`bracket`.

**Conformance tests:**
- Worked `a`/`b` example: `bool=false → "cab"`, `bool=true → "bac"`.
- Self-`still_using` program must be rejected, not silently miscompiled.

**Algorithmic tests:**
- Liveness/frontier computation on conditional uses, loops, dynamic allocation.
- Soundness: every control transfer must be a CFG edge the pass can see.

**Open gap:** cleanup throwing mid-frontier → owned by `exceptions.md`, needs unwinding policy.

**Non-goals:** no JIT, no change to the oracle, no spec rewrite in the PR.

**Workflow:** trunk-based, small PR, squash on merge, trunk stays green. Humans approve PRs, bots don't commit to master. PR is a checkpoint when the run stops — human approves or iterates. Budget: 10% slice, see `priority-queue.md`.
