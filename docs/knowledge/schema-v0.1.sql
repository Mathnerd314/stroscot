-- Stroscot Knowledge Schema v0.1
-- Status: draft, not adopted. Built Dec 3, 2026 from the evening conversation.
-- Principles: schema first; stable kernel, new goals are new records not new tables;
-- claims build on claims, grounded in exact passages; spec first, C working-group model;
-- Allan is chair, agents discuss as committee members; humans approve PRs, bots don't merge to trunk;
-- budget-boxed iteration: 10% runs, PR is a checkpoint, failures become tests/rules for the next run.
-- Supersede, don't mutate.

PRAGMA foreign_keys = ON;

CREATE TABLE IF NOT EXISTS source (
  id TEXT PRIMARY KEY,               -- e.g. src:finalizers-md, src:ghc-touch
  kind TEXT NOT NULL,                -- paper | language-spec | proposal | email | repo-doc | benchmark | book
  title TEXT NOT NULL,
  locator TEXT NOT NULL,             -- URL or file path + revision
  retrieved_date TEXT
);

CREATE TABLE IF NOT EXISTS passage (
  id TEXT PRIMARY KEY,               -- e.g. pas:finalizer-naming-1
  source_id TEXT NOT NULL REFERENCES source(id),
  exact_text TEXT NOT NULL,          -- exact quote, not a summary
  prefix TEXT,
  suffix TEXT,
  locator TEXT                       -- section / page / line
);

CREATE TABLE IF NOT EXISTS claim (
  id TEXT PRIMARY KEY,               -- e.g. clm:finalizer-placement
  statement TEXT NOT NULL,
  kind TEXT NOT NULL,                -- source-report | observation | derivation | assumption | hypothesis
  checking_status TEXT NOT NULL DEFAULT 'unchecked',  -- unchecked | source-checked | reproduced | independently-validated | formally-checked
  applicability TEXT NOT NULL DEFAULT 'not-assessed', -- not-assessed | conditional | applicable-in-scope | mismatch-found | inapplicable
  safe_conclusion TEXT,
  not_established TEXT,
  author TEXT,                       -- human | agent name
  created TEXT
);

CREATE TABLE IF NOT EXISTS claim_link (
  claim_id TEXT NOT NULL REFERENCES claim(id),
  target_kind TEXT NOT NULL,         -- claim | passage
  target_id TEXT NOT NULL,
  relation TEXT NOT NULL,            -- builds_on | supports | disputes
  PRIMARY KEY (claim_id, target_kind, target_id, relation)
);

CREATE TABLE IF NOT EXISTS applicability_bridge (
  id TEXT PRIMARY KEY,
  claim_id TEXT NOT NULL REFERENCES claim(id),
  target_contract TEXT NOT NULL,     -- what in Stroscot this applies to
  term_mapping TEXT,                 -- source formalism -> Stroscot representation
  satisfied_assumptions TEXT,
  uncovered_mismatches TEXT,
  required_adaptation TEXT,
  status TEXT NOT NULL DEFAULT 'not-assessed'
);

CREATE TABLE IF NOT EXISTS decision (
  id TEXT PRIMARY KEY,               -- e.g. dec:finalizer-naming
  title TEXT NOT NULL,
  status TEXT NOT NULL,              -- adopted | rejected | deferred | superseded
  context TEXT,
  alternatives TEXT,                 -- JSON list, or newline list
  chosen_option TEXT NOT NULL,
  rationale TEXT,
  unresolved_obligations TEXT,
  revisit_triggers TEXT,
  supersedes TEXT REFERENCES decision(id),
  decided_by TEXT DEFAULT 'Allan (chair)',
  decided_date TEXT
);

CREATE TABLE IF NOT EXISTS decision_claim (
  decision_id TEXT NOT NULL REFERENCES decision(id),
  claim_id TEXT NOT NULL REFERENCES claim(id),
  relation TEXT NOT NULL,            -- informed-by | supports | disputes
  PRIMARY KEY (decision_id, claim_id, relation)
);

CREATE TABLE IF NOT EXISTS spec_clause (
  id TEXT PRIMARY KEY,               -- e.g. spec:finalizer-frontier
  text TEXT NOT NULL,                -- adopted wording
  status TEXT NOT NULL DEFAULT 'draft', -- draft | adopted | superseded
  decision_id TEXT REFERENCES decision(id),
  source_file TEXT
);

CREATE TABLE IF NOT EXISTS test (
  id TEXT PRIMARY KEY,               -- e.g. test:finalizer-cab-bac
  kind TEXT NOT NULL,                -- conformance | algorithmic
  spec_clause_id TEXT REFERENCES spec_clause(id),
  claim_id TEXT REFERENCES claim(id),
  title TEXT NOT NULL,
  harness TEXT,                      -- how it is run
  expected TEXT,
  status TEXT NOT NULL DEFAULT 'draft' -- draft | failing | passing | blocked
);

CREATE TABLE IF NOT EXISTS task (
  id TEXT PRIMARY KEY,               -- GitHub issue number, e.g. gh:42, or local id
  title TEXT NOT NULL,
  spec_clause_id TEXT REFERENCES spec_clause(id),
  status TEXT NOT NULL DEFAULT 'open', -- open | in-progress | in-review | closed | discarded
  assignee TEXT,                     -- human | agent name
  branch TEXT,
  pr TEXT,                           -- PR number / URL
  priority INTEGER,
  github_issue TEXT
);

CREATE TABLE IF NOT EXISTS evidence (
  id TEXT PRIMARY KEY,
  test_id TEXT REFERENCES test(id),
  task_id TEXT REFERENCES task(id),
  commit_sha TEXT,
  contract_revision TEXT,
  commands TEXT,
  outcome TEXT NOT NULL,             -- pass | fail | blocked
  environment TEXT,
  run_date TEXT
);

-- Budget-boxed iteration: a run is a bounded slice of budget.
-- A PR is a checkpoint when a run stops; human approves or iterates.
CREATE TABLE IF NOT EXISTS budget_run (
  id TEXT PRIMARY KEY,               -- e.g. run:2026-12-03-01
  task_id TEXT REFERENCES task(id),
  budget_share TEXT,                 -- e.g. 10%
  prompt TEXT,                       -- e.g. "implement language"
  started TEXT,
  stopped TEXT,
  pr TEXT,
  human_verdict TEXT,                -- approved | iterate | discard
  lessons TEXT                       -- what went wrong -> tests/rules/guidelines for next run
);

CREATE TABLE IF NOT EXISTS rule (
  id TEXT PRIMARY KEY,               -- a lesson from a run, promoted to a guideline
  text TEXT NOT NULL,
  source_run TEXT REFERENCES budget_run(id),
  kind TEXT                           -- test | rule | guideline
);
