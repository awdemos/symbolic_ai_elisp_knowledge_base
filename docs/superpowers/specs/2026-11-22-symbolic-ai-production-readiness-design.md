# Symbolic AI Production Readiness Design

## Baseline

A locally unpacked Emacs 30.2 runtime runs 39 ERT tests: 31 pass and 8 fail. Four additional microtheory tests are excluded by a stale corruption comment even though their file is valid ASCII. Existing MCP modifications in the main checkout are excluded from this branch and remain untouched.

Confirmed issues:

- `kb-incremental-save` recursively calls itself, causing excessive nesting during auto-save.
- Persistence reads undefined justification state and cannot complete basic saves or backups.
- Some tests pass a microtheory as a certainty argument or expect fact structures from an API that returns objects.
- The test runner excludes valid microtheory tests.
- The Dockerfile copies files from obsolete paths and references a nonexistent database module.
- README contains unresolved merge-conflict markers and stale failure guidance.

## Design

Repair the existing modules rather than replacing the knowledge-base architecture. Preserve public APIs except where a current function is demonstrably recursive or internally inconsistent.

Make incremental save delegate to `kb-persist-save`. Guard optional persisted state, serialize and restore the actual fact indexes and microtheory metadata used by query code, and use unique temporary files with atomic replacement for saves. Timers must be cancelable and must not recursively schedule themselves. Restore must return queryable data with correct local-fact tables.

Correct tests that misuse certainty or object-returning APIs, enable all four microtheory tests, and add regressions for recursion, save/load, backup, auto-save, and restored queries. Do not delete difficult tests to obtain a green suite.

Update the Dockerfile to copy `lisp/`, `test/`, and the Makefile, run the real test suite during build, and start only implemented APIs. Remove conflict markers and reconcile README and AGENTS guidance with current results.

## Verification

Run all ERT tests with the local Emacs runtime, including the previously excluded tests. Byte-compile every Lisp file with warnings treated as release findings, check documentation for conflict markers, and validate the Dockerfile where a runtime is available. The final gate requires zero test failures and no unsupported production claims. Host container and MCP work outside this branch remain explicitly out of scope.
