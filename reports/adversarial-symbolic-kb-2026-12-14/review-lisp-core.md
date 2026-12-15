# Adversarial Security & Correctness Review — KB Lisp Core

- **Date:** 2026-12-14
- **Target:** `/var/home/a/code/symbolic_ai_elisp_knowledge_base` (Emacs Lisp KB core)
- **Method:** Static, read-only review. No repo code was executed, built, or loaded. Cross-module references were verified by reading/grepping `kb-validation.el`, `kb-cache.el`, and `kb-persistence.el` (context only; not full reviews). Paren-balance of `kb-system.el` was checked with an external string/comment-aware scanner, not by loading the file.

## Severity Tally

| Severity | Count |
|----------|-------|
| HIGH     | 5     |
| MEDIUM   | 5     |
| LOW      | 1     |
| NOTE     | 1     |
| **Total**| **12**|

**Verdict up front:** No RCE or secret-exposure path found (pure in-process data structures; no eval of stored data, no network/file sink beyond the persistence/RDF APIs, which were out of scope). The serious issues are **state-corruption and availability bugs reachable through the public API**: a TMS retraction loop that exhausts the stack on self-justified facts, a validation layer that is a silent no-op at every public call site, retraction that silently never retracts, and three interactive save commands that recurse into themselves. Several "isolation" guarantees (microtheories, cache, kb-clear) leak or fail open.

**Files reviewed in full:** `lisp/kb-advanced-system.el`, `lisp/kb-microtheories.el`, `lisp/kb-tms.el`, `lisp/kb-nonmonotonic.el`, `lisp/kb-inference-engine.el`, `lisp/kb-query-engine.el`, `lisp/kb-events.el`, `lisp/kb-structs.el`, `lisp/kb-system.el`.

---

## HIGH

### HIGH-1 — TMS retraction recurses unboundedly on cyclic or self-justifying facts (stack exhaustion)

- **Location:** `lisp/kb-tms.el:86-113` (propagation loop), `lisp/kb-tms.el:57-84` (self-dependency construction, esp. 75-79); entry points `kb-tms-retract-fact` `lisp/kb-tms.el:115-124`; reachable from public `kb-add-fact-with-justification` `lisp/kb-microtheories.el:255-274` and `kb-tms-assert-fact` `lisp/kb-tms.el:126-134`.
- **Issue:** `kb-tms-update-belief-status` propagates to dependents on *every* call where status is `'out` (line 96), and `kb-tms-check-dependent-justifications` unconditionally calls `kb-tms-update-belief-status` on the dependent (line 113). There is no visited set. With a dependency cycle (or a fact that justifies itself), withdrawal ping-pongs `update-belief-status → check-dependent-justifications → update-belief-status → …` forever. A self-dependency is trivially constructible: premises are user-supplied and each premise resolves to a record via `kb-tms-get-fact-record` (get-or-create), pushing the record into its own `dependents`.
- **Impact:** Crafted facts → `Lisp nesting exceeds max-lisp-eval-depth` or a genuine C-stack overflow crash. DoS of the whole Emacs session; also corrupts any in-flight transaction (no unwind safety on the KB state).
- **Evidence:**
  ```elisp
  ;; kb-tms.el:96-98
  (when (eq (kb-fact-record-belief-status fact-record) 'out)
    (dolist (dependent (kb-fact-record-dependents fact-record))
      (kb-tms-check-dependent-justifications dependent fact-record)))
  ;; kb-tms.el:112-113
  ;; Update belief status after checking justifications
  (kb-tms-update-belief-status dependent))
  ;; kb-tms.el:75-79 — self-dependency: premise (A p A) resolves to the same record
  (dolist (premise premises)
    (when premise
      (let ((premise-record (kb-tms-get-fact-record
                            (nth 0 premise) (nth 1 premise) (nth 2 premise))))
        (push fact-record (kb-fact-record-dependents premise-record)))))
  ```
- **Remediation:** Thread a `visited` set (or in-progress flag) through `kb-tms-update-belief-status`/`kb-tms-check-dependent-justifications`; skip propagation to records already being processed. Additionally reject self-referential premises in `kb-tms-add-justification` (premise key == fact key → signal error), and guard `(nth 0 premise)` with a `consp` check so malformed premises fail loudly instead of erroring mid-mutation.
- **Test idea:** `(kb-tms-assert-fact 'A 'p 'A nil '((A p A)) nil 'direct)` then `(kb-tms-retract-fact 'A 'p 'A)` — expect a clean return (status `'out`), not a depth/stack error. Also a 2-cycle: A justifies B, B justifies A, retract either.

---

### HIGH-2 — Validation layer is a silent no-op at every public call site (fail-open), compounded by blanket error swallowing

- **Location:** `lisp/kb-validation.el:350-364` (`kb-with-validation`), `lisp/kb-validation.el:392-399` (`kb-with-error-recovery`); call sites `lisp/kb-advanced-system.el:110` (`kb-assert`), `:126` (`kb-assert-temporal`), `:135` (`kb-retract`), `:149` (`kb-query`), `:190` (`kb-add-rule`); `lisp/kb-events.el:71` (`kb-create-event`), `:181` (`kb-add-event-relation`).
- **Issue:** The macro builds the validator name as `(intern-soft (format "kb-validate-%s-params" ',function-name))` where `function-name` is the *full* symbol, e.g. `kb-assert` → looks up `kb-validate-kb-assert-params` (double `kb-`). The actually defined validators are `kb-validate-assert-params` (kb-validation.el:319), `kb-validate-query-params` (:329), `kb-validate-retract-params` (:338), `kb-validate-rule-params` (:252), `kb-validate-create-microtheory-params` (:264), `kb-validate-event-params` (:298). Every lookup misses, and the `when validator-fn` guard skips validation silently. Separately, `kb-with-error-recovery` catches *all* errors and returns `nil`, so any failure inside the "validated" body degrades to a silent `nil` that callers cannot distinguish from a legitimate empty result.
- **Impact:** The entire public API (`kb-assert`, `kb-retract`, `kb-query`, `kb-add-rule`, `kb-create-event`, …) accepts malformed input unvalidated: non-symbol subjects, nil predicates, certainty out of range, nonexistent microtheories all get stored and later blow up (or silently mis-answer) deep in inference. This is the fail-open enabler behind several other findings (e.g. HIGH-4, MEDIUM-9).
- **Evidence:**
  ```elisp
  ;; kb-validation.el:360-364
  (when kb-validation-enabled
    (let ((validator-fn (intern-soft (format "kb-validate-%s-params" ',function-name))))
      (when validator-fn
        (apply validator-fn ,params))))
  ;; kb-advanced-system.el:110 — looks for kb-validate-KB-assert-params, which does not exist
  (kb-with-validation kb-assert (list subject predicate object certainty temporal-info mt)
  ;; defined instead: (defun kb-validate-assert-params ...)  ; kb-validation.el:319
  ```
- **Remediation:** Make the lookup exact: either pass short names at call sites (`(kb-with-validation assert ...)`) or strip a leading `kb-` in the macro; better, call the validator function symbols directly (no `intern-soft`) so a typo is a load-time/byte-compile error rather than a silent skip. Add a byte-compile or startup check that every `kb-with-validation` call site resolves to a defined validator. Narrow `kb-with-error-recovery` to specific condition types and make it signal (or return an explicit error sentinel) instead of bare `nil`.
- **Test idea:** `(kb-assert nil nil nil)` currently returns/behaves as if accepted; after fix it must signal `kb-validation-error`. Grep-level test: for each `kb-with-validation` name, `(fboundp (intern (format "kb-validate-%s-params" name)))` must be non-nil.

---

### HIGH-3 — `kb-incremental-save`, `kb-auto-save-enable`, `kb-auto-save-disable` are self-recursive wrappers → infinite recursion

- **Location:** `lisp/kb-advanced-system.el:521-537`; shadowed originals `lisp/kb-persistence.el:622-625`, `:744-752`, `:755-760` (kb-persistence is required at `lisp/kb-advanced-system.el:29`, so the later definitions in kb-advanced-system win).
- **Issue:** Each wrapper's body calls *itself* instead of the persistence implementation (`kb-persist-save` / timer scheduling). The intended delegation exists in kb-persistence (`(kb-persist-save filename t)`), but the redefinitions in the main API file clobber it.
- **Impact:** `M-x kb-incremental-save` / `kb-auto-save-enable` / `kb-auto-save-disable` → infinite recursion → `Lisp nesting exceeds max-lisp-eval-depth` or stack-overflow crash of the session. Trivially triggered by any user of the documented interactive commands; auto-save can never actually be enabled or disabled.
- **Evidence:**
  ```elisp
  ;; kb-advanced-system.el:522-525
  (defun kb-incremental-save (filename)
    "Save only changed data since last full save."
    (interactive "FSave incremental KB to: ")
    (kb-incremental-save filename))          ;; calls itself
  ;; kb-persistence.el:622-625 (shadowed, correct version)
  (defun kb-incremental-save (filename)
    ...
    (kb-persist-save filename t))
  ```
  Same pattern at `:528-531` (`kb-auto-save-enable` → `(kb-auto-save-enable interval filename)`) and `:534-537` (`kb-auto-save-disable`).
- **Remediation:** Delete the three duplicate definitions from kb-advanced-system.el (kb-persistence already provides them), or delegate explicitly to `kb-persist-save`/timer logic. Add a smoke test invoking each with a temp filename.
- **Test idea:** `(kb-incremental-save "/tmp/x.el")` must complete and write a file; `(kb-auto-save-enable 60 "/tmp/x.el")` must schedule and `(kb-auto-save-disable)` must cancel, without depth errors.

---

### HIGH-4 — `kb-retract` calls an undefined function and silently retracts nothing

- **Location:** `lisp/kb-advanced-system.el:131-141` (call to `kb-remove-fact` at :141). `kb-remove-fact` is defined nowhere in the repo (verified by grep across `lisp/` and `test/`). The error is swallowed by `kb-with-error-recovery` (`lisp/kb-validation.el:392-399`).
- **Issue:** The public retraction API queries facts with inheritance, then tries to remove each via a nonexistent `kb-remove-fact`. Every retraction raises `void-function`, which the recovery macro converts to `nil`.
- **Impact:** Belief revision is silently broken: facts are never removed, callers get `nil` and cannot tell "retracted" from "not found" from "crashed". Downstream TMS/default reasoning then keeps operating on facts the user believes were withdrawn — a correctness and trust-boundary failure in the KB's core promise (reliable belief revision, per kb-tms.el commentary).
- **Evidence:**
  ```elisp
  ;; kb-advanced-system.el:139-141
  (dolist (fact facts)
    (when (equal (kb-fact-object fact) object)
      (kb-remove-fact fact)))))))   ;; kb-remove-fact: void-function, caught -> nil
  ```
- **Remediation:** Implement `kb-remove-fact` (dispatch on the fact's owning microtheory: remove from `kb-microtheory-facts`, update `local-facts`, call `kb-retract-fact`/`kb-tms-retract-fact` — the pieces already exist in kb-microtheories.el:276-293), or make `kb-retract` call `kb-retract-fact` directly. Make failures signal rather than returning bare `nil` (see HIGH-2).
- **Test idea:** assert `(kb-assert 'a 'p 'b)`, `(kb-retract 'a 'p 'b)`, then `(kb-query 'a 'p)` must return `nil` and `kb-tms-is-believed` must be nil.

---

### HIGH-5 — String microtheory names defeat all `memq`-based cycle detection → unbounded recursion in inheritance-chain computation

- **Location:** `lisp/kb-microtheories.el:127-136` (`kb-has-inheritance-cycle-p`, `memq`), `:149-165` (`kb-compute-inheritance-chain`, `memq`/`visited`), `:46-92` (`kb-create-microtheory` — no name/parent validation), `:94-107` (`kb-create-temp-microtheory` — skips cycle check, validation, and priority entirely). Intended guards that are never wired: `kb-validate-microtheory-name` (`lisp/kb-validation.el:91-109`, symbol-only contract) and `kb-validate-microtheory-parents` (`:124-131`, parent-exists check).
- **Issue:** Cycle detection compares names with `memq` (pointer equality), which only works for interned symbols. `kb-create-microtheory` accepts arbitrary names — including strings — because its validation is the no-op wrapper (HIGH-2) and the dedicated validators are never called. Two creations with string names (`"CycA"` parent `"CycB"`, then `"CycB"` parent `"CycA"`) slip past `kb-has-inheritance-cycle-p` (distinct string objects are never `eq`), producing a live cycle. `kb-compute-inheritance-chain`'s `visited` check fails the same way, so the recursion never terminates. The failed chain is never cached, so every subsequent query re-enters the deep recursion. Dangling parents are also accepted (silent truncation of the walk), so the "no cycles" guarantee holds only for well-formed symbol names.
- **Impact:** Crafted input → stack exhaustion on any query inside the poisoned microtheories, repeatedly; microtheory isolation/ancestry queries (`kb-get-ancestors`, `kb-get-descendants`, `kb-is-ancestor-p`) crash or silently misbehave. There is no API to delete a microtheory, so the poisoned state is permanent for the session.
- **Evidence:**
  ```elisp
  ;; kb-microtheories.el:129 — symbol-only safety assumption
  (if (memq mt-name visited) t ...)
  ;; kb-microtheories.el:151-152
  (when (memq mt-name visited)
    (error "Inheritance cycle detected involving %s" mt-name))
  ;; kb-validation.el:96-97 — intended contract, never invoked from kb-create-microtheory
  (unless (symbolp name)
    (signal 'kb-microtheory-error (list "Microtheory name must be a symbol" name)))
  ```
- **Remediation:** In `kb-create-microtheory`/`kb-create-temp-microtheory`, enforce `kb-validate-microtheory-name` (symbol, charset, length) and `kb-validate-microtheory-parents` (existence) directly, not via the broken `kb-with-validation`. Replace `memq` with `equal`-based membership (or intern names defensively) in both cycle-check and chain-computation. Reject dangling parents at creation.
- **Test idea:** `(kb-create-microtheory "CycA" '("CycB"))`, `(kb-create-microtheory "CycB" '("CycA"))`, then `(kb-get-inheritance-chain "CycA")` must signal a cycle error instead of recursing until depth exhaustion; string names must be rejected at creation.

---

## MEDIUM

### MEDIUM-6 — Rule matching is unsound: same variable rebinds across premises without consistency check; variable branch ignores inheritance

- **Location:** `lisp/kb-microtheories.el:430-462` (`kb-match-premises`; unconditional cons at :451), `:483-488` (`kb-substitute-var`, first-match-wins).
- **Issue:** (a) When a variable appears in multiple premises, each match appends a fresh `(var . value)` association without checking it against an existing binding for the same variable; `kb-substitute-var` then substitutes the first occurrence it finds, so a conclusion can be instantiated with values from different, inconsistent bindings — rules "fire" that should not match at all. (b) The variable-subject branch scans only the local mt's fact hash (`:442-453`), while the concrete-subject branch uses `kb-query-with-inheritance` (`:455`) — so rules see inherited facts for ground terms but not for variables, an inconsistency that silently changes results depending on rule shape.
- **Impact:** Unsound inference: derived facts asserted into the KB (and into TMS) that have no valid grounding; results depend on which variables a rule happens to use.
- **Evidence:**
  ```elisp
  ;; kb-microtheories.el:450-452 — no check that SUBJECT var already bound differently
  (dolist (binding bindings)
    (let ((new-binding (cons (cons subject subj) binding)))
      (push new-binding new-bindings)))
  ```
- **Remediation:** Before extending a binding, look up the variable in existing bindings (`assq`) and require `equal` agreement (fail the branch otherwise). Route the variable branch through the same inheritance-aware lookup as the concrete branch (iterate the inheritance chain, dedupe by subject).
- **Test idea:** facts `(Tweety is-a bird)`, `(Fido is-a pet)`; rule with premises `((?x is-a bird) (?x is-a pet))` must produce **no** bindings; currently it produces an inconsistent binding and derives a conclusion.

---

### MEDIUM-7 — Unification conflates "unbound" with "bound to nil"; nil is a first-class fact object in this KB

- **Location:** `lisp/kb-inference-engine.el:361-375` (`kb-unify-terms`, `cdr (assoc ...)` at :366, :371).
- **Issue:** `(cdr (assoc term binding))` returns `nil` both when the variable is unbound and when it is bound to `nil`, so the code treats a nil binding as "fresh variable" and silently rebinds. This KB deliberately stores `nil` as an object value (the penguin exception concludes `( ?x can-fly nil)`, `lisp/kb-nonmonotonic.el:243-247`; the demo asserts `(kb-assert 'Pingu 'can-fly nil)`, `lisp/kb-advanced-system.el:627`), so the confused case is reachable, not hypothetical.
- **Impact:** Unification succeeds where it should fail (e.g. `?x` bound to `nil` then unified with `b`), producing wrong derived facts; conversely legitimate nil bindings can be overwritten.
- **Evidence:**
  ```elisp
  ;; kb-inference-engine.el:365-369
  ((kb-variable-p term1)
   (let ((val (cdr (assoc term1 binding))))
     (if val
         (if (equal val term2) binding nil)
       (cons (cons term1 term2) binding))))   ;; val nil == "unbound", even if bound to nil
  ```
- **Remediation:** Use an explicit association test: `(let ((cell (assq term1 binding))) (if cell (if (equal (cdr cell) term2) binding nil) (cons ...)))`.
- **Test idea:** `(kb-unify '(?x ?x) '(nil b))` must return `nil` (x cannot be both nil and b); currently returns a (wrong) successful binding.

---

### MEDIUM-8 — Events module: duplicate conflicting `kb-create-event` definitions, string/symbol key mixing, inverted and argument-ignoring predicates

- **Location:** `lisp/advanced-system.el:212-242` vs `lisp/kb-events.el:65-119` (two `kb-create-event`; advanced wins because it is defined after the `require` at `:23`); `kb-events.el:109` (string key) vs `kb-advanced-system.el:218,233` (interned symbol key); `kb-events.el:122-126` (`kb-get-event`), `:174-211` (`kb-add-event-relation`, existence check `:184-187`), `:214-223` (`kb-get-event-relations`, `eq` on ids), `:257-274` (`kb-event-before-p`/`kb-event-after-p`), `:277-284` (`kb-events-overlap-p`), `:307-316` (`kb-event-status-text`).
- **Issue:** (a) The shadowing version stores events under `intern`ed symbol keys while the original stores under string keys and interns only for facts; `kb-get-event`/`kb-add-event-relation` hash with whatever the caller passes, so string-id lookups miss symbol-keyed stores (and vice versa) → "Both events must exist" → swallowed by `kb-with-error-recovery` → relations silently never created. (b) `kb-events-overlap-p` returns the *disjointness* condition as overlap — the logic is inverted — and signals wrong-type on missing ids (struct accessors on `nil`). (c) `kb-event-before-p`/`kb-event-after-p` ignore their second argument entirely: true if *any* relation of that type leaves event 1. (d) `kb-get-event-relations` compares event ids with `eq`, which fails for equal-but-distinct strings. (e) `kb-event-status-text` passes an event struct to `kb-get-event`.
- **Impact:** Event reasoning returns confidently wrong answers (disjoint events "overlap"; "A before B" true because A is before anything) and event relations silently vanish — corrupted temporal reasoning fed back into the KB.
- **Evidence:**
  ```elisp
  ;; kb-events.el:283-284 — disjointness reported as overlap
  (or (time-less-p (kb-event-end-time event-1) (kb-event-start-time event-2))
      (or ... (time-less-p (kb-event-end-time event-2) (kb-event-start-time event-1))))
  ;; kb-events.el:261-263 — event-id-2 never consulted
  (dolist (relation relations)
    (when (eq (kb-event-relation-relation-type relation) :event-before)
      (setq before-p t)))
  ```
- **Remediation:** Keep one `kb-create-event` (delete the duplicate) and fix the id type to strings end-to-end (or intern consistently everywhere, including `kb-get-event` callers). Overlap = `(and (not (time-less-p end1 start2)) (not (time-less-p end2 start1)))` with nil-guards returning nil for missing events. Make before/after check the *to-event* field against the queried id. Use `equal` for id comparisons.
- **Test idea:** two events with disjoint intervals → `kb-events-overlap-p` must be nil (currently t); `(kb-event-before-p e1 e2)` where e1 is before e3 (not e2) must be nil; create event, relate by returned id, `kb-get-event-relations` must find it.

---

### MEDIUM-9 — Inference/default reasoning adds facts with no contradiction or duplicate guard; rule defeat is permanent and global

- **Location:** `lisp/kb-microtheories.el:490-493` (`kb-validate-new-fact` always returns `t`), `:408-428` (`kb-infer-in-mt` adds at certainty 1.0, :428); `lisp/kb-nonmonotonic.el:115-159` (`kb-reason-with-defaults`, adds at 0.9, :156), `:182-189` (`kb-defeat-rule` — one-way), `:126-127` (per-mt matching) vs `:184` (global name lookup).
- **Issue:** `kb-validate-new-fact` is a stub returning `t` ("can be enhanced"), so neither inference worker nor default reasoning checks whether the KB already holds a contradictory fact or an identical duplicate. Every `kb-reason`/`kb-infer` call re-adds conclusions, so repeated reasoning grows the fact store unboundedly and accumulates both `(X can-fly t)` and `(X can-fly nil)`. Separately, once any exception instance fires, `kb-defeat-rule` marks the whole default rule `defeated-p` forever — nothing ever un-defeats it (only `kb-clear-defaults` wipes everything) — so the default stays dead even after the exception no longer applies, and because lookup is by name across all microtheories, one mt's exception kills the rule in every mt.
- **Impact:** Silent wrong answers (queries return contradictory objects), unbounded memory growth on repeated reasoning, and nonmonotonicity that is *less* monotonic-forgiving than intended (irreversible defeat) — the core default-logic semantics are broken.
- **Evidence:**
  ```elisp
  ;; kb-microtheories.el:490-493
  (defun kb-validate-new-fact (fact mt-name)
    "Validate that a new fact doesn't contradict existing knowledge."
    ;; Simple validation - can be enhanced with more sophisticated logic
    t)
  ;; kb-nonmonotonic.el:186 — never reset anywhere in the repo
  (setf (kb-default-rule-defeated-p rule) t)
  ```
- **Remediation:** Implement `kb-validate-new-fact` to reject exact duplicates and (for non-default predicates) contradictions; dedupe in `kb-add-fact`. Re-evaluate defeat per reasoning pass (compute `defeated-p` from currently-matching exceptions instead of latching), and scope defeat per microtheory.
- **Test idea:** assert `(Pingu is-a penguin)` + birds-fly default + penguin exception; run `kb-reason` twice; assert no duplicate facts and that retracting the penguin fact restores `can-fly` on the next pass.

---

### MEDIUM-10 — Query cache is never invalidated: stale results after assert/retract/kb-clear

- **Location:** `lisp/kb-cache.el:370` (hooks `kb-cache-invalidate-microtheory` onto `kb-microtheory-changed-hook`), `lisp/kb-cache.el:202-241` (invalidate functions — no callers); **no `run-hook` call site exists anywhere in the repo** (verified by grep across `lisp/` and `test/`); `lisp/kb-advanced-system.el:36-52` (`kb-clear` does not clear the cache table); `lisp/kb-advanced-system.el:321-338` (`kb-cached-query`).
- **Issue:** Invalidation is wired exclusively through a hook that nothing ever runs; fact add/retract never call the invalidate helpers; `kb-clear`/`kb-init` leave the cache populated.
- **Impact:** With caching enabled, queries return pre-assertion/pre-retraction results indefinitely — after `kb-clear` even across "fresh starts". Silently wrong query answers, the classic fail-open cache failure.
- **Evidence:**
  ```elisp
  ;; kb-cache.el:370 — the only invalidation wiring; no run-hook anywhere
  (add-hook 'kb-microtheory-changed-hook #'kb-cache-invalidate-microtheory))
  ```
- **Remediation:** Either call `kb-cache-invalidate-subject`/`-microtheory` from `kb-add-fact`/`kb-retract-fact` (or run the hook there), or drop the hook indirection. Clear/invalidate the cache table in `kb-clear`.
- **Test idea:** `kb-cache-on`; query subject; assert new fact for same subject/predicate; re-query — the new fact must appear (currently stale until cache is manually cleared).

---

## LOW

### LOW-11 — Broken wiring: `kb-explain`/`kb-format-explanation`/`kb-trace-query` reference nonexistent symbols; legacy `kb-system.el` is unloadable and type-mismatched

- **Location:** `lisp/kb-advanced-system.el:399-412` (`kb-explain` reads `kb-justifications`, :409), `:414-423` (`kb-format-explanation` calls `kb-justification-type`/`kb-justification-source` — no such accessors exist; the `kb-justification` struct at `lisp/kb-structs.el:104-107` has `fact/premises/rule/support-type/timestamp/active-p`), `:287-295` (`kb-trace-query` calls `kb-debug-query` — defined nowhere); `lisp/kb-system.el:90-140` (unbalanced parens: two extra `)` at :139-140, confirmed by string/comment-aware scan going negative — the file cannot be loaded at all), `:58-61` vs `:116-121` (assert stores raw objects in the hash; `kb-system-match-premises` calls struct accessors `kb-system-fact-subject` etc. on them → wrong-type error; and the `when`/`or` nesting at :116-121 misparses so only the *subject* is ever checked — predicate/object comparisons are dead body forms).
- **Issue/Impact:** `kb-explain` raises `void-variable` (`kb-justifications` has no `defvar`; it is only `setq` inside kb-persistence load paths at `:428,477`, so a fresh session has no binding) or, post-load, reads a parallel justification store unrelated to TMS; `kb-trace-query` always errors; `kb-system.el` is dead weight that would fail at `(require 'kb-system)` — currently orphaned (nothing requires it), so latent rather than active.
- **Evidence:**
  ```elisp
  ;; kb-advanced-system.el:408-409
  (let ((justification (gethash (kb-fact-signature target-fact)
                               kb-justifications)))   ;; no defvar anywhere; void-variable fresh
  ;; grep "defun kb-debug-query" -> no match; only call site kb-advanced-system.el:294
  ```
- **Remediation:** Point `kb-explain` at the TMS (`kb-tms-explain`, which exists and works), delete `kb-format-explanation`'s phantom accessors or map them to `kb-justification-support-type`/`-rule`; implement or remove `kb-trace-query`; fix `kb-system.el` parens and the raw-object/struct mismatch or delete the orphaned legacy file (preferred — AGENTS.md lists it as legacy compatibility with no consumers).
- **Test idea:** `(kb-explain 'Socrates 'is-a 'human)` after `kb-init` must return an explanation, not signal; byte-compiling the lisp/ tree must warn on the free variables.

---

## NOTE

### NOTE-12 — `kb-clear`/`kb-init` leak cross-session state: TMS, event relations, processes, counters, cache

- **Location:** `lisp/kb-advanced-system.el:36-52` (`kb-clear`), called by `kb-init` `:55-85`.
- **Issue:** `kb-clear` clears microtheory facts, local-facts, defaults/exceptions, `kb-events`, and the inheritance cache — but leaves `kb-tms-facts`/`kb-tms-justifications` (belief records from the prior session survive), `kb-event-relations`, `kb-processes`, `kb-event-counters`, and the query cache (see MEDIUM-10). `kb-init` advertises "clean initialization".
- **Impact:** `kb-query-with-tms-check` can report facts "believed" that exist in no microtheory after a re-init; event IDs continue from stale counters; relations reference events that no longer exist. Isolation leak between logical sessions.
- **Remediation:** Call `kb-tms-init` and clear `kb-event-relations`/`kb-processes`/`kb-event-counters`/cache in `kb-clear` (or document precisely what survives and why).
- **Test idea:** assert facts + TMS justification, `kb-init`, then `(kb-query-with-tms-check ...)` for the old fact must be nil.

---

## Scope notes / not reviewed

- `kb-validation.el`, `kb-cache.el`, `kb-persistence.el` were read only where needed to confirm cross-module claims (not full reviews).
- `kb-rdf.el`, `kb-debugger.el`, `kb-testing.el`, `kb-persistence.el` file I/O paths (untrusted-file import at `kb-import-rdf`), and the `mcp/` and `scripts/` directories were out of scope for this pass; `kb-import-rdf` is a promising next target for untrusted-input review.
- No finding involves executing stored data (no `eval`/`read` of KB content), so no code-injection path was observed in the reviewed files.