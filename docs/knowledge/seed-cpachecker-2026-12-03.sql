-- Seed, Dec 3, 2026, 21:49
-- CPAchecker adaptation for the destructor question (Allan).
-- Source is docs/Architecture/Verification.md in this repo.

INSERT OR IGNORE INTO source (id, kind, title, locator, retrieved_date) VALUES
('src:verification-md', 'spec', 'Architecture/Verification.md — Configurable Program Analysis', 'docs/Architecture/Verification.md in Mathnerd314/stroscot', '2026-12-03');

INSERT OR IGNORE INTO passage (id, source_id, exact_text, locator) VALUES
('pas:cpa-termination-free', 'src:verification-md', 'Termination checking verifies properties like "A function call must eventually return" or "A program execution that calls malloc() must eventually call free()". An infinite state transition sequence that doesn''t call free is a counterexample.', 'Termination');

INSERT OR IGNORE INTO claim (id, statement, kind, checking_status, applicability, safe_conclusion, not_established, author) VALUES
('clm:cpachecker-destructor', 'The CPAchecker algorithm can be adapted to solve the destructor question: could_call / will_definitely_call for Use / UseForever are reachability / liveness queries on the control-flow automaton, solved with a CPA transfer / merge / stop operator.', 'hypothesis', 'source-checked', 'applicable-in-scope', 'Destructor placement can be computed by a CPA analysis, not by Proust overlap/labeling.', 'Adaptation not yet written: which abstract domain, which merge/stop, how the automata formalization maps to CPA operators.', 'Allan');

INSERT OR IGNORE INTO claim_link (claim_id, target_kind, target_id, relation) VALUES
('clm:cpachecker-destructor', 'claim', 'clm:asap-automata-critique', 'builds_on'),
('clm:cpachecker-destructor', 'passage', 'pas:cpa-termination-free', 'builds_on');

INSERT OR IGNORE INTO task (id, title, spec_clause_id, status, priority, github_issue) VALUES
('task:cpachecker-destructor', 'Adapt the CPAchecker algorithm to the destructor transform (could_call / will_definitely_call)', 'spec:finalizer-frontier', 'open', 1, 'candidate — not yet a GitHub issue');
