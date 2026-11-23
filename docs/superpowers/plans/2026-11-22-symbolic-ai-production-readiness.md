# Symbolic AI Production Readiness Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Repair persistence, enable all current tests, and make build and usage documentation match the implemented knowledge-base system.

**Architecture:** Keep the existing microtheory/query model. Fix persistence and test API contracts in place, then repair container and documentation paths.

**Tech Stack:** Emacs Lisp, ERT, GNU Make, Dockerfile, Python MCP files outside scope.

---

### Task 1: Enable and Correct the ERT Suite

**Files:** `test/run-tests.el`, `test/test-fixed-components.el`, `test/test-kb-persistence.el`, `test/test-microtheories.el`

- [ ] **Step 1: Prove the excluded file and failing API cases**

Load `test/test-microtheories.el` independently and record results. Run `test-kb-query-with-inheritance-exists` and persistence tests to reproduce failures. Confirm the query test passes `CommonSenseMt` as certainty rather than MT and persistence tests expect structures from `kb-query`, which returns objects.

- [ ] **Step 2: Correct only invalid test API usage**

Use `1.0 'CommonSenseMt` for certainty and MT in the query test. Use `kb-query-with-inheritance` where tests call `mapcar #'kb-fact-object`, or assert objects directly when using `kb-query`. Preserve every behavioral assertion.

- [ ] **Step 3: Enable all microtheory tests**

Uncomment `test-microtheories.el` in `test/run-tests.el`. Do not skip failing tests. Fix unbalanced forms in that file only if the parser reports them; valid behavioral failures go to the owning implementation.

- [ ] **Step 4: Run and commit**

Run the complete ERT suite, then commit `test: enable and correct knowledge base tests`.

### Task 2: Repair Persistence and Auto-Save

**Files:** `lisp/kb-advanced-system.el`, `lisp/kb-persistence.el`, `test/test-kb-persistence.el`

- [ ] **Step 1: Add failing persistence regressions**

Cover direct incremental save, auto-save completion and cancellation, backup creation, undefined optional state, restored direct queries, local-fact tables, and atomic preservation of a previous file on serialization failure.

- [ ] **Step 2: Fix recursion and optional state**

Change advanced `kb-incremental-save` to `(kb-persist-save filename t)`. Guard optional justification/TMS variables with `boundp` and initialize only structures required by the current model. Preserve compatibility with available optional modules.

- [ ] **Step 3: Make save and restore correct**

Restore microtheory facts under the subject keys used by `kb-query-in-mt`, with real local-fact hash tables and persisted priority/inheritance metadata. Use unique sibling temporary files and `rename-file` for saves, cleaning temporary files on failure. Keep validation and error reporting explicit.

- [ ] **Step 4: Run focused and complete suites**

All previous persistence failures and new regressions must pass, including auto-save without excessive nesting. Commit `fix: repair knowledge base persistence`.

### Task 3: Repair Container and Documentation

**Files:** `Dockerfile`, `README.md`, `AGENTS.md`

- [ ] **Step 1: Make the container build use real paths**

Copy `lisp/`, `test/`, `Makefile`, and required docs. Run `make test` in the build stage. Copy the actual Lisp tree to production and remove references to nonexistent root-level `kb-database.el` or `kb-db-connect`. Initialize only implemented APIs.

- [ ] **Step 2: Reconcile documentation**

Remove all merge-conflict markers and duplicated stale sections. Document initialization, persistence, test commands, known limitations, and optional local Emacs setup without saying failures are expected. Update AGENTS known issues to current status.

- [ ] **Step 3: Validate and commit**

Check for conflict markers and nonexistent paths. Run the container build only if a runtime exists; otherwise record the exact infrastructure blocker. Commit `build: align container and documentation with implementation`.

### Task 4: Final Verification and Integration

**Files:** all changed files and `STATUS.md`

- [ ] **Step 1: Run every ERT test and byte compilation**

Require zero failures across all enabled tests. Byte-compile every `lisp/*.el`, inspect warnings, and fix new warnings introduced by this work.

- [ ] **Step 2: Exercise real behavior**

Initialize, assert/query, create child microtheories, save/load, and auto-save through real batch entry points. Check generated artifacts are cleaned.

- [ ] **Step 3: Record evidence and integrate**

Create STATUS.md with commands, counts, environment details, and any container/MCP limitations. Run final independent review before merging. Do not claim uncommitted MCP work or container deployment is certified.
