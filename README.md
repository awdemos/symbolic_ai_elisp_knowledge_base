# Symbolic AI Knowledge Base

<!-- product-intro-video -->
<a href="https://github.com/awdemos/symbolic_ai_elisp_knowledge_base/releases/download/intro-video/awdemos-symbolic_ai_elisp_knowledge_base-intro.mp4?v=3"><img src="https://github.com/awdemos/symbolic_ai_elisp_knowledge_base/releases/download/intro-video/awdemos-symbolic_ai_elisp_knowledge_base-preview.gif?v=3" alt="Symbolic AI KB intro video preview (click for full video with sound)" width="100%"></a>

<p align="center"><a href="https://github.com/awdemos/symbolic_ai_elisp_knowledge_base/releases/download/intro-video/awdemos-symbolic_ai_elisp_knowledge_base-intro.mp4?v=3">Watch or download the intro video with sound (MP4)</a> | <a href="https://github.com/awdemos/symbolic_ai_elisp_knowledge_base/releases/download/intro-video/awdemos-symbolic_ai_elisp_knowledge_base-poster.jpg?v=3">Poster image</a></p>
<!-- /product-intro-video -->


An Emacs Lisp knowledge base for asserting facts and querying them, with microtheory inheritance, default reasoning, temporal facts, truth maintenance, and file-based persistence. It is a small, open source re-imagining of what a Cyc-style knowledge base could look like.

> **Disclaimer**: Cyc is intellectual property of Cycorp, Inc. This project is completely unrelated to Cycorp, Inc. and its Cyc products, and is not affiliated with, endorsed by, or connected to Cycorp, Inc. in any way.

## Contents

- [Requirements](#requirements)
- [Quickstart](#quickstart)
- [Facts and queries](#facts-and-queries)
- [Microtheories](#microtheories)
- [Persistence](#persistence)
- [Examples](#examples)
- [Testing](#testing)
- [Container](#container)
- [Python tooling](#python-tooling)
- [Current limitations](#current-limitations)
- [Further reading](#further-reading)

## Requirements

- GNU Emacs, with ERT (Emacs Regression Testing, the built-in test framework) and `cl-lib`
- GNU Make, for the Makefile targets
- No third-party Emacs Lisp packages

The install steps below cover Debian/Ubuntu and Fedora. On macOS and Windows, install Emacs and Make with whatever package manager you normally use; nothing else in this repository is platform specific.

Debian or Ubuntu:

```bash
sudo apt-get install emacs-nox make
```

Fedora:

```bash
sudo dnf install emacs-nox make
```

Check the tools:

```bash
emacs --version
make --version
```

## Quickstart

The main entry point is `lisp/kb-advanced-system.el`. Add the `lisp/` directory to your load path and initialize:

```elisp
(add-to-list 'load-path "/path/to/symbolic_ai_elisp_knowledge_base/lisp")
(require 'kb-advanced-system)
(kb-init)
```

`kb-init` is safe to call again. It clears facts and transient state, makes sure the standard microtheories exist, initializes inference support, and selects `CommonSenseMt` as the current microtheory. Pass a symbol to select a different one:

```elisp
(kb-init 'BaseMt)
```

The standard contexts are `BaseMt`, `CommonSenseMt`, `TemporalMt`, and `EventMt`.

## Facts and queries

A fact is a subject, a predicate, and an object, with an optional certainty. Query by subject and predicate to get the objects:

```elisp
(kb-init)
(kb-assert 'Socrates 'is-a 'human)
(kb-assert 'Socrates 'nationality 'Greek 0.9)

(kb-query 'Socrates 'is-a)
;; => (human)

(kb-query 'Socrates 'nationality)
;; => (Greek)
```

`kb-query` returns a list of objects. Use `kb-query-with-inheritance` when you also need the fact metadata; it returns a list of `kb-fact` structs, which you read with accessors such as `kb-fact-object`, `kb-fact-certainty`, and `kb-fact-microtheory`:

```elisp
(let ((facts (kb-query-with-inheritance 'Socrates 'is-a 'CommonSenseMt)))
  (mapcar (lambda (fact)
            (list (kb-fact-object fact)
                  (kb-fact-certainty fact)
                  (kb-fact-microtheory fact)))
          facts))
```

Do not apply `kb-fact-object` to values returned by `kb-query`; those values are already objects.

## Microtheories

A microtheory is a named context that scopes a set of facts and can inherit facts from parent contexts. Create one with a list of parents, and pass an explicit microtheory as the sixth argument to `kb-assert`:

```elisp
(kb-init)
(kb-assert 'Socrates 'is-a 'human)
(kb-create-microtheory 'PhilosophyMt '(CommonSenseMt))

;; Inherited from CommonSenseMt.
(kb-query 'Socrates 'is-a 'PhilosophyMt)
;; => (human)

;; Asserted directly in PhilosophyMt.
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

The implementation supports multiple inheritance, local facts, cycle checks, and `strict`, `override`, and `merge` inheritance modes. See [docs/how_to_microtheories.md](docs/how_to_microtheories.md) for background.

## Persistence

Persistence uses versioned Emacs Lisp s-expression files. There is no SQLite database and no server process.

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

Saves write microtheories and their facts, rules, events, default rules, truth maintenance state, and supported system settings. Writes go through a temporary file next to the target and are then renamed into place, and previous versions of a target are kept as backups. Loading checks consistency and restores the previous live state if it fails. The exact retention counts and settings live in `lisp/kb-persistence.el` and are described in [docs/PERSISTENCE.md](docs/PERSISTENCE.md).

Automatic periodic saves are available in a running Emacs process:

```elisp
(kb-auto-save-enable 30 "/path/to/data/auto-save.el")
(kb-auto-save-disable)
```

Current persistence limits:

- `kb-incremental-save` writes a complete state snapshot marked as incremental. It does not yet write a changed-items-only delta.
- `(kb-load filename t)` currently replaces state rather than performing a distinct merge.
- A parent-directory sync is attempted when a compatible `sync` executable is available. Without it, atomic replacement still works, but crash durability of the rename is not guaranteed.

## Examples

Runnable examples live in `examples/`:

- `examples/basic-usage.el`, which `make example-basic` runs
- `examples/programming-languages-kb.el`
- `examples/validation-demo.el`
- `examples/llm-generation.el`

```bash
make example-basic
```

## Testing

Run the ERT suite from the repository root:

```bash
emacs -Q -batch -L lisp -l test/run-tests.el -f ert-run-tests-batch-and-exit
```

The runner loads the files in `test/`, which cover core queries, microtheories, default reasoning, temporal facts, validation, and persistence.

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

`make test` byte-compiles every `lisp/*.el` and then runs the full suite. Use `make clean && make test` for a clean build. Byte-compilation currently reports warnings in some modules; they are not suppressed and are tracked in [STATUS.md](STATUS.md).

Other development targets:

```bash
make compile        # Byte-compile all Lisp files
make lint           # Run checkdoc (Emacs' built-in docstring linter) on kb-advanced-system.el
make docs           # Write generated API notes to docs/api.txt
make package        # Create a tarball of lisp/, docs/, examples/, and README.md
make clean          # Remove generated .elc files
make help           # List the available targets
```

## Container

The `Dockerfile` builds an Emacs image and runs a batch smoke test: it initializes the knowledge base, asserts and queries a fact, prints the result and system status, and exits. It is not a network service or a long-running daemon, and it has no Docker healthcheck.

```bash
docker build -t symbolic-kb .
docker run --rm symbolic-kb
```

The image has not been built as part of writing this README. Current container and Podman blockers, along with the static checks that have been done, are recorded in [STATUS.md](STATUS.md).

## Python tooling

This part is optional and independent of the Emacs side.

- `scripts/` holds data generators that use a large language model (LLM) to extract facts. Install their dependencies with `pip install -r scripts/requirements.txt`.
- `mcp/` holds a Model Context Protocol (MCP) server that exposes the knowledge base to MCP clients, with its own pytest suite. Install pytest, then run:

```bash
python3 -m pytest mcp/ -q
```

See [mcp/README.md](mcp/README.md) for server setup and for how the server reaches the knowledge base.

## Current limitations

- Byte compilation reports warnings in some modules. See [STATUS.md](STATUS.md).
- Incremental persistence writes full snapshots, and merge-load currently replaces state, as described above.
- The suite covers core queries, microtheories, default reasoning, temporal behavior, validation, and persistence. Advanced inference workers, RDF (Resource Description Framework) import/export, caching, and legacy compatibility do not have comprehensive end-to-end coverage.
- The container default is a batch smoke command, not a service.

## Further reading

- [docs/PERSISTENCE.md](docs/PERSISTENCE.md)
- [docs/VALIDATION.md](docs/VALIDATION.md) and [VALIDATION_SUMMARY.md](VALIDATION_SUMMARY.md)
- [docs/how_to_microtheories.md](docs/how_to_microtheories.md)
- [docs/SymbolicAI_Cyc.md](docs/SymbolicAI_Cyc.md)
- [STATUS.md](STATUS.md)

Where older material in the repository differs, this README describes the current API contracts.
