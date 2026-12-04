-- Seed: finalizer probe, from architecture/finalizers.md (spec closed)
-- Exact quotes only. External precedents (GHC, Tofte-Talpin, Rust, C++, Haskell)
-- are named here as Claims with status unchecked / passages not yet collected —
-- that gap is recorded, not hidden.

INSERT INTO source (id, kind, title, locator, retrieved_date) VALUES
('src:finalizers-md', 'repo-doc', 'Stroscot architecture/finalizers.md', '~/workspace/stroscot/architecture/finalizers.md', '2026-12-03');

INSERT INTO passage (id, source_id, exact_text, locator) VALUES
('pas:finalizer-frontier', 'src:finalizers-md', 'Compute liveness; insert the cleanup at the live→dead frontier: the first program point where still_using is definitely not called.', 'The pass'),
('pas:finalizer-lifo', 'src:finalizers-md', 'At a shared frontier (several finalizers die at the same point): cleanups run in reverse creation order (LIFO) — the C++ reverse-construction rule.', 'Ordering (DECIDED)'),
('pas:finalizer-destructor', 'src:finalizers-md', 'Destructor = programmer-visible cleanup point (lexical scope; you can point at it).', 'Naming (DECIDED)'),
('pas:finalizer-finalizer', 'src:finalizers-md', 'Finalizer = compiler-determined cleanup point (computed frontier, possibly many points, data-dependent; you can''t point at it).', 'Naming (DECIDED)'),
('pas:finalizer-placement-axis', 'src:finalizers-md', 'The placement-visibility axis (not the timing axis) settles it: "finalizer."', 'Naming (DECIDED)'),
('pas:finalizer-self-prohibition', 'src:finalizers-md', 'Cleanups are arbitrary IO — with one prohibition: a finalizer may not call still_using on itself.', 'Restrictions (DECIDED)'),
('pas:finalizer-load-bearing', 'src:finalizers-md', 'The prohibition is load-bearing, not hygiene: the pass treats each inserted cleanup as a kill (where liveness ends). Self-still_using would be use-after-kill — a fixed-point paradox (cleanup is placed where no use can happen, yet would itself be a use). The restriction is what makes the frontier well-defined.', 'Restrictions (DECIDED)'),
('pas:finalizer-other-ok', 'src:finalizers-md', 'Uses of other finalizers inside a cleanup are fine — ordinary liveness; they extend the other finalizer''s range.', 'Restrictions (DECIDED)'),
('pas:finalizer-early', 'src:finalizers-md', 'Cleanup may run observably early (before code textually following the last pin — the "bac" case). still_using = "don''t clean up yet"; its absence = "you may clean up now." Same as Rust''s early drops; the docs should state it this way.', 'Contract'),
('pas:finalizer-soundness', 'src:finalizers-md', 'Soundness condition: every control transfer must be a CFG edge the pass can see.', 'Orthogonality (DECIDED)'),
('pas:finalizer-open-gap', 'src:finalizers-md', 'Cleanup throwing mid-frontier → owned by exceptions.md (needs the unwinding policy). The double-exception question is well-formed but relocated.', 'OPEN');

INSERT INTO claim (id, statement, kind, checking_status, applicability, safe_conclusion, not_established, author) VALUES
('clm:finalizer-frontier', 'Cleanup is inserted at the live→dead frontier: the first program point where still_using is definitely not called, not "the last use".', 'source-report', 'source-checked', 'applicable-in-scope', 'Frontier may be many points, conditional uses included.', 'Algorithmic complexity / liveness algorithm not yet tested.', 'Allan'),
('clm:finalizer-naming', 'The name should track placement-visibility, not timing: a destructor is lexical and pointable-at, a finalizer is compiler-computed and data-dependent.', 'derivation', 'source-checked', 'applicable-in-scope', 'Name "finalizer" is adopted.', 'Familiarity cost for C++ readers is real and must be paid for in docs.', 'Allan'),
('clm:finalizer-self-ban', 'Self-still_using must be prohibited, otherwise the frontier is not well-defined (use-after-kill fixed-point paradox).', 'derivation', 'source-checked', 'applicable-in-scope', 'Prohibition is load-bearing, not hygiene.', 'Whether a weaker restriction could work has not been tested.', 'Allan'),
('clm:finalizer-ghc-touch', 'GHC touch# / touchForeignPtr has the same pin contract, but placement is manual; Stroscot computes the frontier instead.', 'source-report', 'unchecked', 'conditional', 'Precedent supports pins + computed frontier.', 'Exact GHC quote not yet collected.', 'agent'),
('clm:finalizer-rust-drops', 'Rust MIR drop elaboration (drop flags for conditional drops) and C++ destructor placement are precedents for liveness + drop elaboration.', 'source-report', 'unchecked', 'conditional', 'Precedent supports liveness analysis + drop elaboration.', 'Exact Rust / C++ quotes not yet collected; transfer to imperative CPS CFG not yet written.', 'agent');

INSERT INTO claim_link (claim_id, target_kind, target_id, relation) VALUES
('clm:finalizer-frontier', 'passage', 'pas:finalizer-frontier', 'builds_on'),
('clm:finalizer-naming', 'passage', 'pas:finalizer-destructor', 'builds_on'),
('clm:finalizer-naming', 'passage', 'pas:finalizer-finalizer', 'builds_on'),
('clm:finalizer-naming', 'passage', 'pas:finalizer-placement-axis', 'builds_on'),
('clm:finalizer-self-ban', 'passage', 'pas:finalizer-self-prohibition', 'builds_on'),
('clm:finalizer-self-ban', 'passage', 'pas:finalizer-load-bearing', 'builds_on'),
('clm:finalizer-self-ban', 'passage', 'pas:finalizer-other-ok', 'builds_on');

INSERT INTO decision (id, title, status, context, alternatives, chosen_option, rationale, unresolved_obligations, revisit_triggers, decided_by) VALUES
('dec:finalizer-naming', 'finalizer, not destructor', 'adopted', 'Naming the cleanup pass.', 'destructor', 'finalizer', 'The placement-visibility axis settles it: destructor is lexical/pointable, finalizer is computed/data-dependent. Timing does not distinguish them.', 'Docs must state the distinction; familiarity cost for C++ readers noted as dissent.', 'If the frontier ever becomes lexical/single-point, revisit the name.', 'Allan (chair)'),
('dec:finalizer-self-ban', 'self-still_using is prohibited', 'adopted', 'Restrictions on cleanups (arbitrary IO).', 'allow self-still_using as range extension, like other finalizers', 'prohibit self-still_using', 'Load-bearing: pass treats cleanup as a kill; self-use would be use-after-kill, a fixed-point paradox. Other finalizers'' uses are ordinary liveness.', 'Cleanup-throwing-mid-frontier is owned by exceptions.md, needs unwinding policy.', 'If frontier definition changes, revisit.', 'Allan (chair)');

INSERT INTO decision_claim (decision_id, claim_id, relation) VALUES
('dec:finalizer-naming', 'clm:finalizer-naming', 'informed-by'),
('dec:finalizer-self-ban', 'clm:finalizer-self-ban', 'informed-by'),
('dec:finalizer-self-ban', 'clm:finalizer-frontier', 'informed-by');

INSERT INTO spec_clause (id, text, status, decision_id, source_file) VALUES
('spec:finalizer-frontier', 'Insert cleanup at the live→dead frontier: the first program point where still_using is definitely not called.', 'adopted', 'dec:finalizer-self-ban', 'architecture/finalizers.md'),
('spec:finalizer-lifo', 'At a shared frontier, cleanups run in reverse creation order (LIFO).', 'adopted', 'dec:finalizer-naming', 'architecture/finalizers.md'),
('spec:finalizer-self-ban', 'A finalizer may not call still_using on itself.', 'adopted', 'dec:finalizer-self-ban', 'architecture/finalizers.md');

INSERT INTO test (id, kind, spec_clause_id, claim_id, title, harness, expected, status) VALUES
('test:finalizer-cab-bac', 'conformance', 'spec:finalizer-lifo', 'clm:finalizer-frontier', 'Worked a/b example: bool=false → "cab", bool=true → "bac"', 'run worked example from finalizers.md', 'bool=false → "cab"; bool=true → "bac"', 'draft'),
('test:finalizer-self-ban', 'conformance', 'spec:finalizer-self-ban', 'clm:finalizer-self-ban', 'Self-still_using program must be rejected, not silently miscompiled', 'compile a self-still_using program', 'rejected with a clear error', 'draft'),
('test:finalizer-frontier-algo', 'algorithmic', 'spec:finalizer-frontier', 'clm:finalizer-frontier', 'Liveness/frontier computation on conditional uses, loops, dynamic allocation', 'TBD — prose in finalizers.md only, no harness yet', 'frontier is correct on conditional/loop/dynamic cases; every control transfer is a CFG edge the pass can see', 'draft'),
('test:finalizer-soundness', 'algorithmic', 'spec:finalizer-frontier', 'clm:finalizer-frontier', 'Soundness: every control transfer must be a CFG edge the pass can see', 'TBD', 'no resumable-exception / captured-continuation re-entry into dead regions', 'draft');

INSERT INTO task (id, title, spec_clause_id, status, priority, github_issue) VALUES
('task:finalizer-impl', 'Implement finalizer liveness-frontier insertion', 'spec:finalizer-frontier', 'open', 1, 'GitHub issue — rewrite in template, see github-issue-finalizer.md');

INSERT INTO budget_run (id, task_id, budget_share, prompt, human_verdict, lessons) VALUES
('run:2026-12-03-01', 'task:finalizer-impl', '10%', 'implement language (finalizer slice)', NULL, 'Not run yet — first 10% slice, awaiting chair go-ahead.');
