-- Seed, Dec 3, 2026, 22:03
-- Simple ch33_wip: automatic memory management survey + Allocation2.

INSERT OR IGNORE INTO source (id, kind, title, locator, retrieved_date) VALUES
('src:simple-ch33-wip', 'spec', 'SeaOfNodes/Simple ch33_wip — Chapter 33 Automatic Memory Management', 'https://github.com/SeaOfNodes/Simple/tree/ch33_wip/chapter33', '2026-12-03'),
('src:amm-survey', 'spec', 'Automatic memory management: design survey (SeaOfNodes/Simple docs/)', 'https://github.com/SeaOfNodes/Simple/blob/ch33_wip/docs/automatic-memory-management-survey.md', '2026-12-03');

INSERT OR IGNORE INTO claim (id, statement, kind, checking_status, applicability, safe_conclusion, not_established, author) VALUES
('clm:simple-ch33', 'Simple ch33_wip (head ddab8b8, Dec 3 2026) is the interesting branch: it has a 1249-line automatic-memory-management survey with an agreed base design (2026-11-17, inferred regions, borrowing, allocation-destination inference), and Allocation2, a points-to / escape analysis that does NOT yet prove ownership, choose frame lifetimes, lower a storage policy, or implement recycling.', 'source-report', 'source-checked', 'applicable-in-scope', 'Implementing the destructor / CPA analysis on Cliff''s ch33 branch is an option; the gap it fills is exactly the ownership / lifetime proof Allocation2 does not yet do.', 'Whether implementing on his WIP branch is ideal — branch is moving fast (Allocation2 redo Nov 28-30, restructure Dec 3, earlier planner removed) — not yet decided by Allan.', 'Allan'),
('clm:amm-survey-doubly-linked', 'The Simple automatic-memory-management survey says to compare candidates using deliberately troublesome programs, including ''a returned tree, a doubly linked graph'' — the same doubly-linked demo Allan chose for the destructor toy.', 'source-report', 'source-checked', 'applicable-in-scope', 'The doubly-linked list is the right demo for both Stroscot and Simple ch33.', 'Survey''s other troublesome programs (cache eviction, resizable buffer, native callback) not yet used as demos.', 'Allan');

INSERT OR IGNORE INTO claim_link (claim_id, target_kind, target_id, relation) VALUES
('clm:simple-ch33', 'claim', 'clm:target-simple', 'builds_on'),
('clm:simple-ch33', 'claim', 'clm:cpachecker-destructor', 'builds_on');
