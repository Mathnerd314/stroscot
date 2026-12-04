-- Seed, Dec 3, 2026, 21:58
-- Target language: Cliff Click's Simple (Allan).

INSERT OR IGNORE INTO source (id, kind, title, locator, retrieved_date) VALUES
('src:seaofnodes-simple', 'spec', 'Simple — A Sea-of-Nodes Compiler IR Tutorial (SeaOfNodes/Simple)', 'https://github.com/SeaOfNodes/Simple', '2026-12-03');

INSERT OR IGNORE INTO claim (id, statement, kind, checking_status, applicability, safe_conclusion, not_established, author) VALUES
('clm:target-simple', 'The obvious language to implement the destructor prototype in is Cliff Click''s Simple: an imperative language with control flow, which is the baseline needed, and if Cliff is interested in implementing it he will solve the problems Allan knows are there.', 'decision', 'unchecked', 'applicable-in-scope', 'Port the toy destructor transform to Simple as the next step; use Simple as the demo vehicle at the Friday coffee compiler club.', 'Whether Simple has the heap / struct features a linked-list demo needs, and which chapter is the right base, not yet checked.', 'Allan');

INSERT OR IGNORE INTO claim_link (claim_id, target_kind, target_id, relation) VALUES
('clm:target-simple', 'claim', 'clm:cpachecker-destructor', 'builds_on'),
('clm:target-simple', 'task', 'task:finalizer-micromitten', 'builds_on');

INSERT OR IGNORE INTO task (id, title, spec_clause_id, status, priority, github_issue) VALUES
('task:port-to-simple', 'Port the destructor toy transform to Cliff Click''s Simple language', 'spec:finalizer-frontier', 'open', 1, 'candidate — not yet a GitHub issue');
