# AGENTS.md: Coding Guidelines

This file provides repository-specific guidance for agents working on the Symbolic AI Knowledge Base.

## Current Status

- The main API is `lisp/kb-advanced-system.el`.
- The complete runner loads 59 ERT tests. GNU Emacs 30.2 reports 59 results as expected and 0 unexpected.
- All microtheory tests are enabled and included in the 59-test result.
- Persistence tests are enabled, including save/load, restore rollback, backups, incremental saves, auto-save, and directory sync behavior.
- `kb-init` can be called repeatedly. It clears facts and transient state and ensures the standard microtheories exist.
- Legacy `lisp/kb-system.el` has an unmatched parenthesis at line 140. The main API does not load this file. It currently prevents unfiltered `make compile` and `make test` from completing their byte-compilation phase.

## Running Tests

Run all 59 ERT tests from the repository root:

```bash
emacs -Q -batch -L lisp -l test/run-tests.el -f ert-run-tests-batch-and-exit
```

Run one named test after loading the complete runner:

```bash
emacs -Q -batch -L lisp -l test/run-tests.el \
  --eval "(ert-run-tests-batch-and-exit 'test-basic-assert-query)"
```

Run one ERT test file directly:

```bash
emacs -Q -batch -L lisp -l test/test-core.el -f ert-run-tests-batch-and-exit
```

The standard Make target is:

```bash
make test
```

Because `make test` depends on byte-compiling every `lisp/*.el`, it currently stops at the legacy `kb-system.el` parse error. Compile the active modules and run the complete ERT suite with the same command used by the Docker builder:

```bash
make test LISP_FILES="$(find lisp -maxdepth 1 -type f -name '*.el' ! -name 'kb-system.el' -print)"
```

Do not skip failing ERT tests or describe test failures as the normal suite result.

### Runner Coverage

`test/run-tests.el` loads all nine test files:

| File | ERT tests | Coverage |
| --- | ---: | --- |
| `test-core.el` | 5 | Initialization, assertion, objects returned by queries, status |
| `test-microtheories.el` | 4 | Creation, inheritance, multiple parents, isolation |
| `test-kb-persistence.el` | 21 | Round trips, rollback, backups, auto-save, atomic save, sync |
| `test-simple-persistence.el` | 3 | Basic persistence operations and status |
| `test-nonmonotonic.el` | 4 | Defaults, exceptions, conflicts |
| `test-temporal.el` | 4 | Temporal facts and bounds |
| `test-fixed-components.el` | 10 | Query contracts, event IDs, validation, reasoning |
| `test-hallucination.el` | 8 | Grounding, abstention, certainty, conflict handling |
| `test-inheritance.el` | 0 | Load-time inheritance demonstration |

`test-inheritance.el` executes a demonstration when loaded but does not define ERT tests.

## API Contracts

### Initialization and Facts

```elisp
(require 'kb-advanced-system)
(kb-init)
(kb-assert 'Socrates 'is-a 'human)
(kb-query 'Socrates 'is-a)  ; => (human)
```

`kb-query` returns a list of objects. `kb-query-with-inheritance` returns a list of `kb-fact` structs:

```elisp
(let ((facts (kb-query-with-inheritance 'Socrates 'is-a 'CommonSenseMt)))
  (mapcar #'kb-fact-object facts))  ; => (human)
```

Do not treat objects returned by `kb-query` as fact structs. When passing all optional arguments to `kb-assert`, use certainty, temporal information, and microtheory in that order:

```elisp
(kb-assert 'Socrates 'profession 'philosopher 1.0 nil 'PhilosophyMt)
```

Create microtheories with a list of parents:

```elisp
(kb-create-microtheory 'PhilosophyMt '(CommonSenseMt))
```

### Persistence

Persistence uses versioned s-expression files, not SQLite.

- `kb-save` delegates to `kb-persist-save` and writes a complete state snapshot.
- `kb-load` replaces current state and validates consistency. A failed load restores the prior live state.
- Saves use a sibling temporary file, atomic rename, and parent-directory sync when a compatible `sync` executable is available.
- Existing targets receive unique timestamped backups. Five backups are retained by default.
- `kb-auto-save-enable` schedules cancelable periodic saves. `kb-auto-save-disable` cancels the timer.
- `kb-incremental-save` delegates to `kb-persist-save` with the incremental flag. The serializer currently writes a full snapshot marked incremental, not a changed-items-only delta.
- `(kb-load filename t)` currently replaces state rather than performing a separate merge.
- Save directories must already exist and be writable.

## Repository Layout

```text
lisp/
  kb-advanced-system.el  Main public API
  kb-structs.el         Shared structure definitions
  kb-microtheories.el   Contexts, facts, and hierarchy management
  kb-query-engine.el    Direct and inherited queries
  kb-persistence.el     Serialization, restore, backups, and auto-save
  kb-validation.el      Validation and error handling
  kb-tms.el             Truth maintenance
  kb-nonmonotonic.el    Default reasoning
  kb-events.el          Events and temporal support
  kb-inference-engine.el
  kb-rdf.el
  kb-cache.el
  kb-debugger.el
  kb-testing.el
  kb-system.el          Legacy module with a known parse error
test/
  run-tests.el          Complete test loader
  test-*.el             ERT suites and inheritance demonstration
docs/                   Persistence, validation, and background documentation
Dockerfile              Multi-stage build and non-root runtime image
Makefile                Compilation, test, lint, and cleanup targets
```

## Emacs Lisp Style

- Start files with a title line followed by `;; -*- lexical-binding: t; -*-`.
- Use two-space indentation and standard Emacs Lisp formatting.
- Use kebab-case names. Exported functions use names such as `kb-assert`; internal functions use `kb--` prefixes.
- Require dependencies explicitly and avoid duplicate requires.
- Define shared structures in `kb-structs.el` and use their generated accessors.
- Document public functions with docstrings.
- Use `kb-with-validation`, `kb-with-error-recovery`, and `condition-case` according to the surrounding module's existing patterns.
- Add ERT regression coverage for behavior changes. Run the complete suite before committing.

Example test structure:

```elisp
(ert-deftest test-basic-assert-query ()
  "Test basic assertion and querying."
  (kb-init)
  (kb-assert 'Socrates 'is-a 'human)
  (should (member 'human (kb-query 'Socrates 'is-a))))
```

## Build Commands

```bash
make compile
make test
make lint
make clean
docker build -t symbolic-kb .
docker run --rm symbolic-kb
```

The Dockerfile uses Alpine 3.23 and copies the actual `lisp/`, `test/`, `Makefile`, `README.md`, `LICENSE`, and `docs/` paths. The build context excludes bytecode, local runtimes, and generated caches. Its builder deletes any copied `.elc` files, uses the filtered `LISP_FILES` command above, and runs all ERT tests. The production stage retains the full Lisp source tree and Emacs runtime without Make, initializes only implemented APIs, and runs as `kbuser`. The short-lived batch image has no Docker healthcheck. Alpine 3.23 was not pulled because Docker and Podman were unavailable, so the actual image build still requires runtime verification.

## Known Limitations

1. Legacy `kb-system.el` has the parse error described above. Do not hide this by claiming the unfiltered byte-compilation target succeeds.
2. Incremental persistence writes full snapshots, and merge-load currently replaces state.
3. Advanced inference workers, RDF import/export, caching, and legacy compatibility lack comprehensive end-to-end test coverage.
4. The default container command is a batch initialization and query smoke check, not a long-running service.

## Pre-Commit Checklist

- Keep changes within the requested scope.
- Reconcile docstrings and documentation with current behavior.
- Run all 59 ERT tests with zero unexpected results.
- Run byte compilation where applicable and report existing legacy failures accurately.
- Check `git diff --check` and review generated `.elc` files before staging.
- Do not claim a Docker build passed unless a working runtime completed it.

Last updated: 2026-11-23
