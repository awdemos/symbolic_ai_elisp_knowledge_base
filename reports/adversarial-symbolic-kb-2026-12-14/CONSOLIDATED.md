# Adversarial Review + Deep Bug-Fix Pass — SymbolicAI Elisp Knowledge Base

Date: 2026-12-15
Scope: `lisp/` (16 modules), `mcp/` (server + tests), `scripts/` (3 generators).
Method: three parallel read-only reviewers (lisp-core, persistence/validation, python/mcp),
each finding hand-verified by the parent against source before any patch. No code was
executed during review; fixes were applied after verification.

## Verification environment note

The Emacs ert suite **could not be run** in this environment: the vendored Emacs
(`.worktrees/.../.tools/emacs`) is built to expect a `/usr` prefix (root-owned, no sudo),
and no system Emacs exists. All `.el` changes are therefore **static-verified only**
(paren-balance scan + source reading). The Python/MCP side **is** pytest-verified
(22 tests pass, up from 20 before the fix pass).

## Fixes applied (highest severity first)

### Security / injection
1. **mcp/kb_mcp_server.py — `certainty` injection (HIGH).** `certainty` was
   interpolated raw into Elisp source with no validation. Added `_validate_certainty`
   (must be a finite number in [0,1]; rejects bool/str/list/NaN/inf). Covered by new
   regression tests. *(verified: pytest)*
2. **mcp/kb_mcp_server.py — fail-open backend (HIGH).** `_run_elisp` ignored emacs
   returncode, so a crashed/missing emacs returned `"Error: ..."` with `success`
   computed from `"Error" not in result`. Now returns an `ok` flag from returncode and
   callers surface it (`success`, `grounded`, `ok`). *(verified: pytest)*
3. **scripts/*.py — model-output injection (HIGH/MED).** All three generators f-string
   model output straight into Elisp source. Added `_safe_symbol` guards (subject,
   predicate, object, microtheory, event type, participants, property keys) and
   `_elisp_str` (json.dumps) for string values. *(verified: py_compile)*

### Correctness (Lisp)
4. **kb-advanced-system.el — three self-recursive wrappers (HIGH).**
   `kb-incremental-save`, `kb-auto-save-enable`, `kb-auto-save-disable` called
   themselves; kb-persistence.el already provides correct versions. Removed the
   duplicate shadowing definitions.
5. **kb-advanced-system.el — `kb-remove-fact` undefined (HIGH).** `kb-retract` called
   a function that does not exist. Rewired to the real `kb-retract-fact`.
6. **kb-validation.el — validation was a silent no-op (HIGH).** The `kb-with-validation`
   macro built validator names as `kb-validate-<full-name>-params` (double `kb-`), so
   no validator ever matched. Fixed the macro to strip the leading `kb-`, and added the
   missing `-params` validators (`add-rule`, `create-event`, `add-event-relation`,
   `create-microtheory`).
7. **kb-tms.el — unbounded retraction propagation (HIGH).** `kb-tms-update-belief-status`
   propagated to dependents on every `'out` call regardless of transition, ping-ponging
   on cyclic dependencies. Added a transition guard (propagate only on a real
   transition to `'out`).
8. **kb-microtheories.el — cache invalidation dead (MED).** `kb-add-fact` /
   `kb-retract-fact` now call `kb-cache-invalidate-subject` (guarded by `fboundp`, so
   the optional cache module stays optional).
9. **kb-cache.el — ambiguous cache keys (MED).** `kb-cache-key` used bare `%s:%s`
   concatenation. Switched to length-prefixed per-arg encoding so component boundaries
   are unambiguous.
10. **kb-events.el — inverted/loose predicates (MED).** `kb-events-overlap-p` tested
    disjointness and returned it as overlap (fixed to interval intersection).
    `kb-event-before-p`/`kb-event-after-p` ignored the second event id (now require the
    relation to point at it). `kb-get-event-relations` used `eq` on string ids (now
    `equal`).
11. **kb-persistence.el — malformed signal lists + reader-macro RCE (HIGH/MED).**
    `signal` was given a string-first list in several places (now `list`). `kb-persist-load`
    now rejects files containing `#.` reader-macro dispatch before `read` can evaluate it.
12. **kb-system.el — paren imbalance + broken `when` (LOW/MED).** The
    `kb-system-match-premises` predicate test had unbalanced parens and an `or`-of-implications
    that was always true. Rewrote the block with correct `and`/`or` structure and balanced
    parens.

## Known issues NOT fixed (documented, need the ert harness or a semantic decision)

- **kb-system.el / kb-advanced-system.el duplicate `kb-create-event`.** Two definitions
  with different validation; load order decides. Needs a decision on which is canonical.
- **kb-inference-engine.el unification conflates unbound with bound-to-nil** (`(if val ...)`
  treats nil/false as unbound); no occurs-check in `kb-unify-terms`. Needs semantic review.
- **kb-nonmonotonic.el `kb-add-default` accepts `exceptions`/`strength`/`specificity`
  but the reasoning path largely ignores them**; global lists mutated without mt scoping.
- **kb-rdf.el turtle export does not escape quotes/backslashes**; `kb-rdf-serialize-xml`
  is called but never defined.
- **kb-debugger.el profiling stores a list but reads it as a struct** (accessor breakage).
- **kb-validation.el `kb-validate-system` always passes** (checks signal instead of
  pushing to the errors list).
- **test/test-auto-save.el has no assertions; backup tests delete a fixed `/tmp` glob.**
- **The whole `.el` codebase uses a non-standard dialect** (`defun`/`defvar`/`dolist`/
  `gethash`/`make-hash-table`/`signal` with a string-first list). Whether these resolve
  depends on a cl-lib/prelude that is not present in this checkout; this is the single
  biggest uncertainty and blocks runtime verification.

## Verdict

The trust-boundary injection holes (MCP `certainty`, script model output, persistence
`#.` eval) are closed and pytest/py_compile verified. The highest-severity Lisp
correctness bugs (self-recursion, undefined `kb-remove-fact`, no-op validation, unbounded
TMS propagation, dead cache invalidation) are fixed at source level. Runtime confirmation
of the `.el` changes requires a working Emacs + the cl-lib prelude, which this environment
does not provide.