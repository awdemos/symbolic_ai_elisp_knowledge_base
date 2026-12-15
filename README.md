# Symbolic AI Knowledge Base

An Emacs Lisp knowledge base with fact assertion and querying, microtheory inheritance, default reasoning, temporal facts, truth maintenance, and file-based persistence.

> **Disclaimer**: Cyc is intellectual property of Cycorp, Inc. This project is completely unrelated to Cycorp, Inc. and its Cyc products, and is not affiliated with, endorsed by, or connected to Cycorp, Inc. in any way.

## Requirements

- GNU Emacs with ERT and `cl-lib`
- GNU Make for the Makefile targets
- No third-party Emacs Lisp packages are required

The main entry point is `lisp/kb-advanced-system.el`. The current ERT suite contains 71 tests and passes with GNU Emacs 30.2.

## Initialization

Load the `lisp/` directory and initialize the main API:

```elisp
(add-to-list 'load-path "/path/to/symbolic_ai_elisp_knowledge_base/lisp")
(require 'kb-advanced-system)
(kb-init)
```

`kb-init` is safe to call again. It clears facts and transient state, ensures the standard microtheories exist, initializes inference support, and selects `CommonSenseMt` by default. An optional symbol selects another current microtheory:

```elisp
(kb-init 'BaseMt)
```

The standard contexts are `BaseMt`, `CommonSenseMt`, `TemporalMt`, and `EventMt`.

## Facts and queries

Assert a subject, predicate, and object, then query their objects:

```elisp
(kb-init)
(kb-assert 'Socrates 'is-a 'human)
(kb-assert 'Socrates 'nationality 'Greek 0.9)

(kb-query 'Socrates 'is-a)
;; => (human)

(kb-query 'Socrates 'nationality)
;; => (Greek)
```

`kb-query` returns a list of objects. Use `kb-query-with-inheritance` when fact metadata is needed. It returns a list of `kb-fact` structs:

```elisp
(let ((facts (kb-query-with-inheritance 'Socrates 'is-a 'CommonSenseMt)))
  (mapcar (lambda (fact)
            (list (kb-fact-object fact)
                  (kb-fact-certainty fact)
                  (kb-fact-microtheory fact)))
          facts))
;; => ((human 1.0 CommonSenseMt))
```

Do not apply `kb-fact-object` to values returned by `kb-query`; those values are already objects.

## Microtheories

A microtheory can inherit from one or more parents. Pass parents as a list, and pass an explicit microtheory as the sixth argument to `kb-assert`:

```elisp
(kb-init)
(kb-assert 'Socrates 'is-a 'human)
(kb-create-microtheory 'PhilosophyMt '(CommonSenseMt))

;; Inherited from CommonSenseMt.
(kb-query 'Socrates 'is-a 'PhilosophyMt)
;; => (human)

;; Certainty is 1.0, temporal-info is nil, and the MT is PhilosophyMt.
(kb-assert 'Socrates 'profession 'philosopher 1.0 nil 'PhilosophyMt)
(kb-query 'Socrates 'profession 'PhilosophyMt)
;; => (philosopher)

;; The local assertion is not added to CommonSenseMt.
(kb-query 'Socrates 'profession 'CommonSenseMt)
;; => nil
```

For a dynamically scoped context, use `in-microtheory`:

```elisp
(in-microtheory PhilosophyMt
  (kb-query 'Socrates 'profession))
;; => (philosopher)
```

The implementation supports multiple inheritance, local facts, cycle checks, and `strict`, `override`, and `merge` inheritance modes.

## Persistence

Persistence uses versioned Emacs Lisp s-expression files. It does not use SQLite or a database server.

```elisp
;; The parent directory must already exist and be writable.
(kb-save "/path/to/data/knowledge.el")

;; Replace the current state with the saved state.
(kb-load "/path/to/data/knowledge.el")

;; Save through the incremental API.
(kb-incremental-save "/path/to/data/knowledge-incremental.el")

;; Create a timestamped save in the current directory.
(kb-backup)
```

Full saves serialize microtheories and their facts, rules, events, default rules, available TMS state, and supported system settings. Saving uses a sibling temporary file and atomic rename. When an older target exists, automatic backups retain up to five previous versions by default. Loading validates consistency and restores the prior live state if loading fails.

Automatic periodic saves are available in a running Emacs process:

```elisp
(kb-auto-save-enable 30 "/path/to/data/auto-save.el")
(kb-auto-save-disable)
```

Current persistence limits:

- `kb-incremental-save` writes a complete state snapshot marked as incremental. It does not yet write a changed-items-only delta.
- `(kb-load filename t)` currently replaces state rather than performing a distinct merge.
- A parent-directory sync is attempted when a compatible `sync` executable is available. Without it, atomic replacement still works, but crash durability of the rename is not guaranteed.

## Optional local Emacs setup

On Debian or Ubuntu:

```bash
sudo apt-get install emacs-nox make
```

On Fedora:

```bash
sudo dnf install emacs-nox make
```

Confirm the tools and run the suite from the repository root:

```bash
emacs --version
make --version
emacs -Q -batch -L lisp -l test/run-tests.el -f ert-run-tests-batch-and-exit
```

## Testing

Run all 71 ERT tests directly:

```bash
emacs -Q -batch -L lisp -l test/run-tests.el -f ert-run-tests-batch-and-exit
```

The runner loads all ten files in `test/`, including `test-microtheories.el` and the full persistence suite. Nine files define the 71 ERT tests; `test-inheritance.el` also runs its inheritance demonstration when loaded.

Run one named test after loading the complete runner:

```bash
emacs -Q -batch -L lisp -l test/run-tests.el \
  --eval "(ert-run-tests-batch-and-exit 'test-basic-assert-query)"
```

Run only the tests defined in `test-core.el`:

```bash
emacs -Q -batch -L lisp -l test/test-core.el -f ert-run-tests-batch-and-exit
```

The standard Make target is:

```bash
make test
```

`make test` byte-compiles every `lisp/*.el`, including the legacy `lisp/kb-system.el`, and runs the complete ERT suite. Use `make clean && make test` for a clean build. The legacy module compiles without byte-compiler warnings; existing warnings in other modules are documented in `STATUS.md`.

Other development targets:

```bash
make compile  # Byte-compile all Lisp files, including the legacy file
make lint     # Run checkdoc on kb-advanced-system.el
make clean    # Remove generated .elc files
```

## Container

Build and run the image from the repository root:

```bash
docker build -t symbolic-kb .
docker run --rm symbolic-kb
```

Both stages use Alpine 3.23. The builder copies `lisp/`, `test/`, `Makefile`, `README.md`, `LICENSE`, and `docs/`, removes any bytecode from the build context, compiles every module with the unfiltered `make test` target, and runs the complete ERT suite. The production image retains the source, tests, and documentation and runs as the non-root `kbuser` account. Make is installed only in the builder; production retains the Emacs runtime.

The default command initializes the knowledge base, performs an assertion and query, prints the query result and system status, and exits. The short-lived batch image intentionally has no Docker healthcheck. The actual image build still requires verification with a working container runtime. Current Docker and Podman blockers and the completed static checks are documented in `STATUS.md`; no image build is claimed.

## Python tooling

Optional, and independent of the Emacs side:

- `scripts/` — LLM-powered fact-extraction data generators. Install their dependencies with `pip install -r scripts/requirements.txt`.
- `mcp/` — a Model Context Protocol server exposing the knowledge base to MCP clients, with its own pytest suite:

```bash
python3 -m pytest mcp/ -q
```

See `mcp/README.md` for server setup.

## Current limitations

- Byte compilation still reports existing warnings in modules other than the repaired legacy module. These warnings are not suppressed; see `STATUS.md`.
- Incremental persistence writes full snapshots, and merge-load currently replaces state, as described above.
- The suite exercises core queries, microtheories, default reasoning, temporal behavior, validation, and persistence. Advanced inference workers, RDF import/export, caching, and legacy compatibility do not have comprehensive end-to-end coverage.
- The container default is a batch smoke command, not a network service or long-running database daemon.

See `docs/PERSISTENCE.md`, `docs/VALIDATION.md`, and `docs/how_to_microtheories.md` for additional background. This README describes the current API contracts where older material differs.
