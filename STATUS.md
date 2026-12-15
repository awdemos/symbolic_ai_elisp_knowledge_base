# Symbolic AI Source Certification

Certification date: 2026-11-23

Scope: the `symbolic-ai-production-readiness` worktree and its Emacs Lisp source, tests, standard Make path, and Dockerfile. This certification includes the final correctness-gap fixes for persistence validation, cache/settings, TMS dependencies, the legacy matcher, and post-commit sync failure reporting.

## Standard build and ERT result

- Before the repair, unfiltered `make test` stopped while byte-compiling legacy `lisp/kb-system.el` with `Invalid read syntax: ")", 140, 13`.
- The legacy form boundaries and lexical-binding header were repaired. No module or test was removed, skipped, or weakened.
- With `EMACS` set to the bundled `.tools/emacs/usr/bin/emacs-nox`, the standard unfiltered command `make clean && make test` exited with status 0.
- Exact ERT result after the final correctness fixes: `Ran 71 tests, 71 results as expected, 0 unexpected` (2026-11-23, 1.38 s).
- The suite now includes the new `test/test-kb-system.el` legacy matcher suite plus header-only, cache/settings, and TMS regression tests in `test/test-kb-persistence.el`.
- The Dockerfile builder now uses the same unfiltered `RUN make test` path.

## Real batch behavior

A fresh GNU Emacs batch process loaded `kb-advanced-system` and exercised the public APIs with assertions after each operation:

- `kb-init` and reinitialization.
- Direct assertion and query.
- Parent and child microtheory creation, including an inherited query through the child.
- `kb-save`, `kb-load`, restored child-microtheory metadata, and restored direct and inherited queries.
- Timed `kb-auto-save-enable`, observed file creation, `kb-auto-save-disable`, and an auto-save/load query round trip.

Final marker: `BATCH_SMOKE_OK init assert query child-microtheory save load auto-save`.

The temporary batch harness, logs, snapshot, auto-save file, backups, and temporary data directory were removed after verification.

## Compiler and runtime warnings

The clean standard build log after the final correctness fixes contained 93 lines matching `Warning:`:

- 77 source byte-compiler warning lines in pre-existing modules other than `kb-system.el` (largest contributors: `kb-persistence.el` 31, `kb-testing.el` 9, `kb-advanced-system.el` 7).
- 0 byte-compiler warnings in repaired `lisp/kb-system.el`.
- 16 instances of the bundled runtime warning about the absent arch-dependent data directory `/usr/libexec/emacs/30.2/x86_64-redhat-linux-gnu/` (one per byte-compiled module, not a source warning).

The legacy warnings exposed by this repair were fixed directly: the `key` binding scope, unused hash-key argument, unknown `every` function, malformed forms, and lexical-binding header. The remaining source warnings were not introduced by this work; the count decreased from 79 to 77. They remain visible in the standard build output and are not suppressed or hidden.

The expected negative-path persistence tests also print KB error messages while their 71-test suite passes.

## Runtime versions

- GNU Emacs 30.2, bundled `emacs-nox` executable.
- GNU Make 4.4.1.
- Python 3.15.2, used for log inspection and Dockerfile static assertions.
- Linux x86_64.
- Docker client 29.10.0 with Buildx 0.39.1.
- Podman 5.8.9.

## Final correctness fixes and remaining limits

The final independent review findings were fixed and verified with TDD regressions:

1. **Header-only snapshots rejected.** `kb-validate-persistence-data` now requires the version, timestamp, microtheories, current microtheory, events, processes, event relations, event counters, default rules, and exceptions with their expected types, and checks that `:current-mt` names a serialized microtheory. Header-only files are rejected before any live state changes.
2. **Cache and settings restored explicitly.** Cache/debug values (including nil) and cache configuration are serialized and restored, cache contents are cleared, and cache state is included in load rollback snapshots.
3. **TMS dependencies rebuilt.** After all records load, justification back-references and premise-to-dependent links are reconstructed so retraction and belief revision propagate across a save/load cycle.
4. **Legacy matcher repaired.** `kb-system` stores `kb-system-fact` structs internally while the public query API still returns raw objects. Matching now unifies every component against bindings with consistent field-by-field logic, supporting bindings, mixed constants/variables, joins, and no-match.
5. **Directory sync failure semantics made explicit.** A post-rename sync failure returns nil with a "replacement succeeded but directory sync failed" message; the target holds the committed snapshot and the full-save timestamp advances. No rollback is claimed.
6. **Documentation reconciled.** `docs/PERSISTENCE.md` now states the actual full-snapshot incremental-save, replace-only merge, in-memory (non-streaming) I/O, absent compression, rebuilt TMS links, cache invalidation, and two-phase failure semantics.

Remaining limits (unchanged or explicitly documented): no separate merge implementation, no delta-only incremental snapshots, no streaming I/O, no compression, no crash-durability guarantee when `sync` is unavailable, and container image build/runtime remains uncertified (see below).

## Container checks and blockers

Completed static checks:

- Parsed the Dockerfile instructions and continuations.
- Confirmed two build stages.
- Confirmed unfiltered `RUN make test` and no `LISP_FILES` or `kb-system.el` exclusion.
- Parsed the JSON `CMD` and confirmed its batch Emacs invocation.
- Confirmed the referenced `lisp/`, `test/`, `docs/`, `Makefile`, `README.md`, and `LICENSE` paths exist.

Blockers:

- `docker info` and `docker build --check .` failed because `/var/run/docker.sock` does not exist and the Docker daemon could not be reached.
- `podman info` exited 125 because it could not create a pause process or re-exec into the existing user namespace. It suggested `podman system migrate` or a reboot; neither was performed.
- `hadolint` and `buildah` executables were not available.

No image was built, pulled, or run. Alpine 3.23 and the container runtime behavior remain uncertified.

## Out-of-scope MCP files

Uncommitted MCP files outside this worktree were not inspected, tested, or certified by this source certification.
