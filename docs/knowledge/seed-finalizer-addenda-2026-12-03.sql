-- Seed addenda, Dec 3, 2026, 21:30-21:42
-- Rust early-drops clarification (Allan), micro-mitten task, ASAP automata critique.
-- These were added to the working DB after seed-finalizer-quotes; this file makes
-- a rebuild from schema + all seeds reproduce the live DB.

INSERT OR IGNORE INTO source (id, kind, title, locator, retrieved_date) VALUES
('src:rust-book-drop', 'book', 'The Rust Programming Language, ch. 15.3 Drop', 'https://doc.rust-lang.org/beta/book/ch15-03-drop.html', '2026-12-03'),
('src:rust-std-mem-drop', 'language-spec', 'std::mem::drop — Rust std docs', 'https://doc.rust-lang.org/1.13.0/std/mem/fn.drop.html', '2026-12-03'),
('src:proust-asap-2017', 'paper', 'ASAP: As Static As Possible Memory Management', 'https://www.cl.cam.ac.uk/techreports/UCAM-CL-TR-908.pdf', '2026-12-03');

INSERT OR IGNORE INTO passage (id, source_id, exact_text, locator) VALUES
('pas:rust-early-drop', 'src:rust-book-drop', 'you have to call the std::mem::drop function provided by the standard library if you want to force a value to be dropped before the end of its scope.', 'Dropping a Value Early with std::mem::drop'),
('pas:rust-mem-drop', 'src:rust-std-mem-drop', 'Disposes of a value.', 'std::mem::drop');

INSERT OR IGNORE INTO claim (id, statement, kind, checking_status, applicability, safe_conclusion, not_established, author) VALUES
('clm:asap-static', 'ASAP is a compile-time automatic memory management system using whole program analysis.', 'source-report', 'source-checked', 'conditional', 'Static memory management is the goal for the finalizer prototype.', 'Micro-mitten implementation was flawed, results negative; ASAP not ready for production, needs more research. Transfer to Stroscot imperative CPS CFG not yet written.', 'Allan'),
('clm:asap-automata-critique', 'Proust formalized ASAP in terms of overlap and labeling analyses, not as an automata problem — and that formalization was wrong / limiting.', 'hypothesis', 'unchecked', 'applicable-in-scope', 'Stroscot finalizer prototype should formalize the frontier problem as an automata problem instead.', 'Allan’s exact comment / source not yet located; what the automata formalization would be, and why overlap/labeling fails, not yet written down.', 'Allan');

INSERT OR IGNORE INTO claim_link (claim_id, target_kind, target_id, relation) VALUES
('clm:finalizer-rust-drops', 'passage', 'pas:rust-early-drop', 'builds_on'),
('clm:asap-automata-critique', 'claim', 'clm:asap-static', 'disputes');

INSERT OR IGNORE INTO decision_claim (decision_id, claim_id, relation) VALUES
('dec:finalizer-self-ban', 'clm:asap-automata-critique', 'informed-by');

INSERT OR IGNORE INTO task (id, title, spec_clause_id, status, priority, github_issue) VALUES
('task:finalizer-micromitten', 'Implement a micro-mitten done right prototype for the finalizer', 'spec:finalizer-frontier', 'open', 2, 'candidate — not yet a GitHub issue');

UPDATE claim SET checking_status='source-checked', not_established='Allan clarified Dec 3: early drops = std::mem::drop, explicitly dropping a value before end of scope. Transfer to Stroscot: Stroscot frontier is compiler-computed, Rust early drop is programmer-called; the observable-early part transfers, the manual-call part does not.' WHERE id='clm:finalizer-rust-drops';
