# Symbolic AI Source Certification

Certification date: 2026-11-23

Scope: the `symbolic-ai-production-readiness` worktree and its Emacs Lisp source, tests, standard Make path, and Dockerfile.

## Standard build and ERT result

- Before the repair, unfiltered `make test` stopped while byte-compiling legacy `lisp/kb-system.el` with `Invalid read syntax: ")", 140, 13`.
- The legacy form boundaries and lexical-binding header were repaired. No module or test was removed, skipped, or weakened.
- With `EMACS` set to the bundled `.tools/emacs/usr/bin/emacs-nox`, the standard unfiltered command `make clean && make test` exited with status 0.
- Exact ERT result: `Ran 59 tests, 59 results as expected, 0 unexpected`.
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

The clean standard build log contained 96 lines matching `Warning:`:

- 79 source byte-compiler warning lines in pre-existing modules other than `kb-system.el`.
- 0 byte-compiler warnings in repaired `lisp/kb-system.el`.
- 17 instances of the bundled runtime warning about the absent arch-dependent data directory `/usr/libexec/emacs/30.2/x86_64-redhat-linux-gnu/`.

The legacy warnings exposed by this repair were fixed directly: the `key` binding scope, unused hash-key argument, unknown `every` function, malformed forms, and lexical-binding header. The remaining source warnings were not introduced by this work. They remain visible in the standard build output and are not suppressed or hidden.

The expected negative-path persistence tests also print KB error messages while their 59-test suite passes.

## Runtime versions

- GNU Emacs 30.2, bundled `emacs-nox` executable.
- GNU Make 4.4.1.
- Python 3.15.2, used for log inspection and Dockerfile static assertions.
- Linux x86_64.
- Docker client 29.10.0 with Buildx 0.39.1.
- Podman 5.8.9.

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
