-- Seed: finalizer external quotes + first ApplicabilityBridges — 2026-12-03
-- Deep probe approved by Allan. All passages below were read on the primary
-- source page (browser.open, 2026-12-04 UTC) and are exact quotes, not paraphrase.
-- Backticks in Haddock docs are code formatting, removed in plain-text storage.
-- GAPPED, deliberately not grounded: Rust "early drops" — no primary quote found
-- (searched Rust Reference / rustc-dev-guide / forums); finalizers.md assertion
-- "Same as Rust's early drops" remains an Allan assertion, not a sourced claim.
-- No schema change. Appends only; earlier seeds untouched.

-- ---------- Sources ----------
INSERT INTO source (id, kind, title, locator, retrieved_date) VALUES
('src:ghc-foreignptr', 'language-spec', 'GHC.ForeignPtr — GHC base library documentation (base-4.14.1.0)', 'https://downloads.haskell.org/~ghc/8.10.2/docs/html/libraries/base-4.14.1.0/GHC-ForeignPtr.html', '2026-12-03'),
('src:tofte-talpin-93-15', 'paper', 'A Theory of Stack Allocation in Polymorphically Typed Languages — Tofte & Talpin, Technical Report 93/15, Copenhagen, 1993-07-09', 'http://elsman.com/mlkit/pdf/93.15.pdf', '2026-12-03'),
('src:rust-drop-elaboration', 'language-spec', 'Drop elaboration — Rust Compiler Development Guide', 'https://rustc-dev-guide.rust-lang.org/mir/drop-elaboration.html', '2026-12-03'),
('src:cpp-destructor', 'language-spec', 'Destructors — cppreference.com', 'https://en.cppreference.com/mwiki/index.php?title=cpp/language/destructor&oldid=172275', '2026-12-03'),
('src:cpp-static-destruction-oracle', 'language-spec', 'Order of the Destruction of Static Objects — Oracle C++ Compiler documentation, §3.14', 'https://docs.oracle.com/cd/E19957-01/816-2459/Ch3.Std.html', '2026-12-03'),
('src:haskell-control-exception-base', 'language-spec', 'Control.Exception.Base — GHC base library source (base-4.13.0.0)', 'https://downloads.haskell.org/ghc/8.8.1/docs/html/libraries/base-4.13.0.0/src/Control-Exception-Base.html', '2026-12-03');

-- ---------- Passages (exact quotes) ----------
INSERT INTO passage (id, source_id, exact_text, locator) VALUES
('pas:ghc-touch-alive', 'src:ghc-foreignptr', 'This function ensures that the foreign object in question is alive at the given place in the sequence of IO actions. In particular withForeignPtr does a touchForeignPtr after it executes the user action.', 'touchForeignPtr'),
('pas:ghc-touch-must', 'src:ghc-foreignptr', 'Hence, touchForeignPtr must be used wherever it has to be guaranteed that the pointer lives on - i.e., has another usage occurrence.', 'unsafeForeignPtrToPtr'),
('pas:tofte-talpin-stack', 'src:tofte-talpin-93-15', 'We present a stack-allocation scheme for the call-by-value lambda calculus typed according to Milner’s polymorphic type discipline. All the values a program produces, including function closures, are put into regions at runtime. Regions are allocated and deallocated in a stack-like manner. Region inference and effect inference is used to infer where regions can be allocated and deallocated.', 'Abstract'),
('pas:tofte-talpin-safe', 'src:tofte-talpin-93-15', 'The main result of this report is that region inference is safe, a result which entails that regions really can be deallocated, when region inference says they can.', 'Abstract'),
('pas:rust-drop-flag', 'src:rust-drop-elaboration', 'One valid model for these rules is to keep a boolean flag (a “drop flag”) for every structural path that is used at any point in the function. This flag is set when its path is initialized and is cleared when the path is moved from. When a Drop occurs, we check the flags for every obligation associated with the target of the Drop and call the associated Drop impl for those that are still applicable. This process—transforming the newly built MIR with its imprecise Drop and DropAndReplace terminators into one with drop flags—is known as drop elaboration.', 'Drop elaboration'),
('pas:rust-drop-obligation', 'src:rust-drop-elaboration', 'When a local variable goes out of scope (Drop), or when a structural path is overwritten via assignment (DropAndReplace), we check for any drop obligations for that variable or path. Unless that obligation has been released by this point, its associated Drop implementation will be called.', 'Drop elaboration'),
('pas:cpp-destruction-seq', 'src:cpp-destructor', 'For both user-defined or implicitly-defined destructors, after executing the body of the destructor and destroying any automatic objects allocated within the body, the compiler calls the destructors for all non-static non-variant data members of the class, in reverse order of declaration, then it calls the destructors of all direct non-virtual base classes in reverse order of construction (which in turn call the destructors of their members and their base classes, etc), and then, if this object is of most-derived class, it calls the destructors of all virtual bases.', 'Destruction sequence'),
('pas:cpp-static-reverse', 'src:cpp-static-destruction-oracle', 'The C++ standard requires that static objects be destroyed in the reverse order of their construction.', '§3.14 Order of the Destruction of Static Objects'),
('pas:haskell-bracket', 'src:haskell-control-exception-base', 'When you want to acquire a resource, do some work with it, and then release the resource, it is a good idea to use ''bracket'', because ''bracket'' will install the necessary exception handler to release the resource in the event that an exception is raised during the computation. If an exception is raised, then ''bracket'' will re-raise the exception (after performing the release).', 'bracket'),
('pas:haskell-bracket-mask', 'src:haskell-control-exception-base', 'bracket before after thing =
  mask $ \restore -> do
    a <- before
    r <- restore (thing a) `onException` after a
    _ <- after a
    return r', 'bracket (implementation)');

-- ---------- Claims: update the two unchecked finalizer claims ----------
UPDATE claim SET checking_status = 'source-checked',
  safe_conclusion = 'Pin contract verified: touchForeignPtr guarantees the object is alive at that point in the IO sequence; Stroscot still_using is the same contract with the frontier computed by the compiler.',
  not_established = 'Ordering: GHC gives NO ordering guarantee between finalizers on separate objects and warns against using touch to express finalizer dependencies; GHC finalizers may run late / never promptly, in a separate thread. Stroscot LIFO at a shared frontier is stronger than GHC.'
WHERE id = 'clm:finalizer-ghc-touch';

UPDATE claim SET checking_status = 'source-checked',
  safe_conclusion = 'Conditional drops need dynamic drop flags where initializedness is not known statically — the same shape as Stroscot conditional uses; drop obligations are released on move.',
  not_established = 'Rust early drops: NO primary quote found in this probe (searched Rust Reference / rustc-dev-guide / forums); finalizers.md assertion "Same as Rust''s early drops" remains an Allan assertion, not a sourced claim. Transfer to imperative CPS CFG / arbitrary-IO cleanups not yet written beyond the drop-flag mechanism.'
WHERE id = 'clm:finalizer-rust-drops';

-- ---------- Claims: three new grounded claims ----------
INSERT INTO claim (id, statement, kind, checking_status, applicability, safe_conclusion, not_established, author, created) VALUES
('clm:finalizer-tofte-talpin', 'Region inference infers, statically, where regions can be allocated and deallocated in the call-by-value lambda calculus, and the inference is safe: regions really can be deallocated when region inference says they can.', 'source-report', 'source-checked', 'conditional', 'Liveness-based deallocation can be inferred statically and proved safe, for a call-by-value language.', 'Stroscot has no regions, no region polymorphism, and cleanups are arbitrary IO, not just freeing a region; transfer to imperative CPS CFG / Sea-of-Nodes is unproven. Dynamic allocation in loops and control flow depending on memory are outside the 1993 scheme.', 'agent', '2026-12-03'),
('clm:finalizer-cpp-lifo', 'C++ destructors run in reverse order of construction: members in reverse order of declaration, direct non-virtual bases in reverse order of construction, and static objects destroyed in reverse order of their construction.', 'source-report', 'source-checked', 'conditional', 'Reverse order is the established rule for dependent cleanups: later-created may depend on earlier-created, so later-created is torn down first.', 'C++ order is lexical / scope-based and per-object; Stroscot frontier is computed, data-dependent, possibly many points, and a shared frontier is not a scope exit. C++ destructors must not throw during unwinding; Stroscot cleanup-throwing policy is still open (exceptions.md).', 'agent', '2026-12-03'),
('clm:finalizer-haskell-masking', 'Haskell bracket installs an exception handler that releases the resource if an exception is raised during the computation, then re-raises the exception after performing the release; its implementation runs under mask, restoring the masking state only for the in-between computation.', 'source-report', 'source-checked', 'conditional', 'Cleanup must run even when the body raises, and must not itself be interrupted by an async strike mid-cleanup (double-exception problem).', 'Haskell bracket/finally are IO-monad combinators with a runtime masking state; Stroscot cleanups run on the imperative CPS CFG with a dynamic finalizer stack and unwinder. What happens when a cleanup itself throws is explicitly OPEN in finalizers.md and owned by exceptions.md.', 'agent', '2026-12-03');

-- ---------- Claim links ----------
INSERT INTO claim_link (claim_id, target_kind, target_id, relation) VALUES
('clm:finalizer-ghc-touch', 'passage', 'pas:ghc-touch-alive', 'builds_on'),
('clm:finalizer-ghc-touch', 'passage', 'pas:ghc-touch-must', 'builds_on'),
('clm:finalizer-rust-drops', 'passage', 'pas:rust-drop-flag', 'builds_on'),
('clm:finalizer-rust-drops', 'passage', 'pas:rust-drop-obligation', 'builds_on'),
('clm:finalizer-tofte-talpin', 'passage', 'pas:tofte-talpin-stack', 'builds_on'),
('clm:finalizer-tofte-talpin', 'passage', 'pas:tofte-talpin-safe', 'builds_on'),
('clm:finalizer-cpp-lifo', 'passage', 'pas:cpp-destruction-seq', 'builds_on'),
('clm:finalizer-cpp-lifo', 'passage', 'pas:cpp-static-reverse', 'builds_on'),
('clm:finalizer-haskell-masking', 'passage', 'pas:haskell-bracket', 'builds_on'),
('clm:finalizer-haskell-masking', 'passage', 'pas:haskell-bracket-mask', 'builds_on');

-- ---------- Decision links ----------
INSERT INTO decision_claim (decision_id, claim_id, relation) VALUES
('dec:finalizer-naming', 'clm:finalizer-cpp-lifo', 'informed-by'),
('dec:finalizer-self-ban', 'clm:finalizer-tofte-talpin', 'informed-by'),
('dec:finalizer-self-ban', 'clm:finalizer-rust-drops', 'informed-by'),
('dec:finalizer-self-ban', 'clm:finalizer-haskell-masking', 'informed-by');

-- ---------- ApplicabilityBridges: the first five in the DB ----------
INSERT INTO applicability_bridge (id, claim_id, target_contract, term_mapping, satisfied_assumptions, uncovered_mismatches, required_adaptation, status) VALUES
('brg:finalizer-ghc-pin', 'clm:finalizer-ghc-touch', 'spec:finalizer-frontier', 'touchForeignPtr pin -> still_using(f) pin; ForeignPtr finalizer -> Stroscot finalizer cleanup; GHC "alive at this point in the IO sequence" -> Stroscot "live until frontier".', 'Pin expresses a temporal liveness constraint; cleanup may run only after the last pin.', 'GHC gives NO ordering guarantee between finalizers on separate objects and warns against using touch to express finalizer dependencies; GHC finalizers may run late / never promptly, in a separate thread. Stroscot requires a definite frontier and LIFO at a shared frontier — stronger than GHC. GHC permits touch inside a finalizer (only the never-started-before guarantee); Stroscot prohibits self-still_using outright.', 'Compiler computes the frontier from liveness instead of the programmer placing touches; self-touch prohibition has no GHC analogue.', 'conditional'),
('brg:finalizer-tofte-talpin', 'clm:finalizer-tofte-talpin', 'spec:finalizer-frontier', 'Region -> finalizer lifetime range; letregion allocation/deallocation -> frontier insertion; region inference (type + effect) -> liveness analysis on imperative CPS CFG.', 'Deallocation point can be inferred statically; safety proof pattern (deallocate only when inference says so) applies.', 'Tofte-Talpin is for the typed call-by-value lambda calculus with region-annotated programs; Stroscot has no regions, no region polymorphism, and cleanups are arbitrary IO, not just freeing a region. Dynamic allocation in loops and control flow depending on memory are outside the 1993 scheme.', 'Replace region inference with liveness analysis over the Sea-of-Nodes CFG; frontier is a set of program points, not a letregion scope.', 'conditional'),
('brg:finalizer-rust-drops', 'clm:finalizer-rust-drops', 'spec:finalizer-frontier', 'Drop obligation -> finalizer liveness obligation; drop flag (boolean per structural path) -> liveness/frontier condition; Drop/DropAndReplace terminators -> frontier insertion points; Static/Dead/Conditional/Open drop styles -> statically-known / conditional frontier cases.', 'Conditional drops need dynamic flags where initializedness is not known statically — same shape as Stroscot conditional uses; drop glue recursion matches cleanup composition.', 'Rust drops are for values with Drop impls in a lexical scope / MIR CFG with ownership; Stroscot cleanups are arbitrary IO, not tied to a value''s ownership, and the resource is a pure value with an imperative shadow — no ownership to track. Rust early-drops quote NOT found in this probe.', 'Use the drop-flag idea as the mechanism for conditional frontiers; do not import Rust ownership / borrow checking.', 'conditional'),
('brg:finalizer-cpp-lifo', 'clm:finalizer-cpp-lifo', 'spec:finalizer-lifo', 'C++ destructor order (reverse construction) -> Stroscot cleanup order at shared frontier (LIFO); construction order -> finalizer creation order; scope exit -> frontier point.', 'Reverse order is the established rule for dependent cleanups: later-created may depend on earlier-created, so later-created is torn down first.', 'C++ order is lexical / scope-based and per-object; Stroscot frontier is computed, data-dependent, possibly many points, and a shared frontier is not a scope exit. C++ destructors must not throw during unwinding (std::terminate); Stroscot cleanup-throwing policy is still open (exceptions.md).', 'Adopt LIFO as the ordering rule only; placement comes from liveness/frontier analysis, not from lexical scope.', 'conditional'),
('brg:finalizer-haskell-masking', 'clm:finalizer-haskell-masking', 'spec:finalizer-frontier', 'bracket acquire/release/use -> allocate_finalizer / still_using / cleanup; mask -> async-exception masking during cleanup; finally -> cleanup runs even if the body raises.', 'Cleanup must run even when the body raises, and must not itself be interrupted by an async strike mid-cleanup (double-exception problem).', 'Haskell bracket/finally are IO-monad combinators with a runtime masking state; Stroscot cleanups run on the imperative CPS CFG with a dynamic finalizer stack and unwinder — masking is a runtime property, not a source combinator. What happens when a cleanup itself throws is explicitly OPEN in finalizers.md and owned by exceptions.md.', 'Implement masking in the runtime/unwinder (dynamic finalizer stack pops LIFO under mask), not as a source-level bracket; do not import Haskell''s IO masking state machine.', 'conditional');
