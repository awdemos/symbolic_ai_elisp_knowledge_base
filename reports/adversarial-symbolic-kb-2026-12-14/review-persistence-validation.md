# Adversarial Review — Persistence, Validation, Cache, RDF, Debug, Testing Layers

Repo: `/var/home/a/code/symbolic_ai_elisp_knowledge_base`
Date: 2026-12-14
Method: read-only static review (no repo code executed). Files reviewed in full:
`lisp/kb-persistence.el`, `lisp/kb-validation.el`, `lisp/kb-cache.el`, `lisp/kb-rdf.el`,
`lisp/kb-debugger.el`, `lisp/kb-testing.el`, plus cross-checks against `lisp/kb-structs.el`,
`lisp/kb-advanced-system.el`, `lisp/kb-microtheories.el`; test files
`test/test-kb-persistence.el`, `test/test-simple-persistence.el`, `test/run-tests.el`.

## Severity Tally

| Severity | Count |
|----------|-------|
| HIGH     | 3     |
| MEDIUM   | 7     |
| LOW      | 2     |
| **Total**| **12**|

---

## Finding 1 — HIGH: Arbitrary code execution when loading untrusted KB files (`read` evaluates `#.`)

- **Location**: `lisp/kb-persistence.el:129-149` (esp. line 134); entry points `kb-persist-load` (101), `kb-load-from-file` (729), `kb-load` (kb-advanced-system.el:505)
- **Issue**: `kb-persist-load` slurps the file and calls `read` on the raw contents. In Emacs Lisp, `read` honors the `#.` read-eval dispatch: `#.(expression)` is *evaluated during reading*. A crafted "KB file" therefore executes arbitrary code at load time, before any of the format validation (`kb-validate-persistence-data`, lines 152-156) ever runs. The only pre-read guards are existence/readability and a 50 MB soft prompt (lines 114-123) — the prompt is also interactive-only (`y-or-n-p`), so batch/CI loads skip the size gate entirely.
- **Impact**: Any workflow that loads a KB file from an untrusted source (shared repos, downloads, CI artifacts, another user's backup) is full RCE in the Emacs process — with the user's file, network, and credential access. `prin1` never emits `#.` on the save side, so malicious files are indistinguishable from genuine ones by content inspection alone.
- **Evidence**:
  ```elisp
  (setq data
        (with-temp-buffer
          (insert-file-contents filename)
          (condition-case parse-err
              (read (current-buffer))   ;; line 134: evaluates #.(...) during read
  ```
- **Remediation**: Bind `read-quoted-character`/use a restricted reader, or pre-scan the buffer and reject any `#.` dispatch (and ideally `#s(` of unexpected types) before `read`. Better: adopt a non-evaluable serialization (explicit tagged plist only, validated shape) and reject files containing reader macros. Never `load`/`eval` persisted data; keep `read` but gate it behind a structural whitelist.
- **Test idea**: Write a file containing `(:version "1.0" :timestamp (current-time) :payload #.(+ 1 2))` plus a marker side effect (e.g. `#.(setq kb-load-rce-probe t)`); assert loading signals `kb-validation-error` and the probe is never bound.

## Finding 2 — HIGH: Cache is never invalidated — stale answers served as fresh

- **Location**: `lisp/kb-cache.el:366-375` (hooks), `lisp/kb-cache.el:202-255` (invalidators); `lisp/kb-persistence.el:389-468` (`kb-restore-all-data`)
- **Issue**: Three independent breaks conspire so nothing ever invalidates the cache:
  1. `kb-cache-setup-hooks` registers on `kb-fact-added-hook` / `kb-microtheory-changed-hook`, but **neither hook variable is defined anywhere in `lisp/` and `run-hook`/`run-hook*` appears zero times in the codebase** (verified by grep). The hooks are dead wiring; `kb-cache-setup-hooks` itself is never called from any module.
  2. Nothing in the assert/retract/restore paths calls `kb-cache-invalidate-*` or `kb-cache-clear` (grep: no callers outside `kb-cache.el`).
  3. `kb-restore-all-data` replaces every KB structure on load but never touches `kb-cache-table` (grep: `kb-cache-table`/`clrhash` absent from `kb-persistence.el`), so entries cached against the *previous* KB survive into the new one.
- **Impact**: With caching on, `kb-cached-query`/`kb-cached-inference` (kb-cache.el:165-198) return pre-mutation results for the full TTL — 300 s default, **600 s for inference** (line 195) — and after a KB load, indefinitely for entries whose TTL hasn't elapsed. In a reasoning system this is silent wrong answers presented as fresh, the exact "stale as fresh" failure mode; inference results are the most damaging because they encode derived conclusions.
- **Evidence**:
  ```elisp
  (defun kb-cache-setup-hooks ()
    "Set up automatic cache invalidation hooks."
    (add-hook 'kb-fact-added-hook #'kb-cache-auto-invalidate-on-add)
    (add-hook 'kb-microtheory-changed-hook #'kb-cache-invalidate-microtheory))
  ;; grep 'run-hook' lisp/*.el  ->  0 matches;  kb-fact-added-hook never defvar'd
  ```
- **Remediation**: Define the hook variables (`defvar`), actually `run-hook-with-args` them in `kb-add-fact`/`kb-retract`/rule-add paths, call `kb-cache-setup-hooks` from `kb-init`, and add `(clrhash kb-cache-table)` + stats reset at the top of `kb-restore-all-data`. Alternatively drop the hook indirection and invalidate directly in the mutators.
- **Test idea**: Enable cache, query subject → cached; assert a contradicting fact; re-query → must reflect the new fact (currently returns stale for TTL). Second test: query, `kb-load` a different KB file, query same subject → must not return the old KB's answer.

## Finding 3 — HIGH: `kb-incremental-save` is infinite self-recursion; "incremental" saves are fake

- **Location**: `lisp/kb-advanced-system.el:522-525`; shadowed correct version at `lisp/kb-persistence.el:622-625`
- **Issue**: `kb-advanced-system.el` (which `require`s `kb-persistence` at line 29, so it loads *after* and overrides it) defines:
  ```elisp
  (defun kb-incremental-save (filename)
    (interactive "FSave incremental KB to: ")
    (kb-incremental-save filename))   ;; calls ITSELF -> stack overflow
  ```
  The real implementation in `kb-persistence.el` (`(kb-persist-save filename t)`) is shadowed. Additionally, even the real path is not incremental: `kb-serialize-all-data` (kb-persistence.el:196-249) passes `incremental-p` down but every sub-serializer ignores it (e.g. `kb-serialize-microtheories` 251-257, `kb-serialize-events` 297-299 serialize everything), and the change-tracking store `kb-persistence-changed-items` (615-620) is only written by `kb-mark-changed`, whose callers (`kb-persistence-fact-added-hook` et al., 764-774) are themselves never registered/run (no `run-hook` anywhere).
- **Impact**: Every incremental save (and the auto-save timer, which calls `(kb-persist-save filename t)` every interval, line 752) either overflows the stack or silently does a full serialization while the change-tracking machinery rots. `test-incremental-save` (test-kb-persistence.el:104-114) exercises the recursive definition.
- **Evidence**:
  ```elisp
  (defun kb-incremental-save (filename)
    "Save only changed data since last full save."
    (interactive "FSave incremental KB to: ")
    (kb-incremental-save filename))     ;; kb-advanced-system.el:525
  ```
- **Remediation**: Delete the duplicate in `kb-advanced-system.el` (or make it delegate to `kb-persist-save`), then either implement true incremental serialization against `kb-persistence-changed-items` or remove the incremental feature and its tests until it exists. Register the persistence hooks if change tracking is meant to be live.
- **Test idea**: `(should (fboundp ...))`-style contract test that `kb-incremental-save` signals nothing and produces a file strictly smaller than / different from a full save after one fact added; at minimum a regression test calling it once (currently crashes).

## Finding 4 — MEDIUM: Backup-recovery path can never find a backup; load is non-transactional

- **Location**: `lisp/kb-persistence.el:158-172` ("Load data with rollback capability"), `185-192` (`kb-recovery-restore-backup`), `690-697` (`kb-create-backup`)
- **Issue**: Backups are created as `<file>.backup.<epoch-seconds>` (line 693-695), but recovery looks for the literal `<file>.backup` (line 187: `(concat filename ".backup")`). The recovery branch is dead code — after a failed restore it always signals "No backup file available". Worse, there is no rollback: `kb-restore-all-data` mutates global structures incrementally (lines 389-468), so a failure mid-restore (e.g. a malformed fact at item 500 of 1000) leaves a half-restored, half-old KB with no way back — despite the comment claiming rollback.
- **Impact**: Data-loss scenario: user loads a corrupt file after a good save; the system silently discards live state, fails partway, and cannot recover to the on-disk backup it actually keeps.
- **Evidence**:
  ```elisp
  (let ((backup-file (concat filename ".backup")))     ;; recovery: 187
  ...
  (let ((backup-name (format "%s.backup.%d"            ;; creation: 693
                             filename
                             (floor (float-time (current-time))))))
  ```
- **Remediation**: Make recovery glob `<file>.backup.*` and pick the newest (reuse `kb-cleanup-old-backups` sorting). Serialize-then-apply: fully deserialize into local structures first, validate, then swap into globals atomically (or snapshot globals before restore and rebind on failure).
- **Test idea**: Save good file, corrupt a mid-list fact in a copy, load → assert pre-load state intact (or recovery succeeds from the newest `.backup.*`).

## Finding 5 — MEDIUM: `kb-load` with `MERGE-P` silently replaces (data loss via false contract)

- **Location**: `lisp/kb-persistence.el:604-608`; exposed via `kb-persist-load` (101-104) and `kb-load` (kb-advanced-system.el:505)
- **Issue**: `kb-merge-data` is documented and called as a merge but is implemented as replace:
  ```elisp
  (defun kb-merge-data (data)
    "Merge loaded data with existing KB state."
    ;; For now, implement as replace - can be enhanced later
    (kb-restore-all-data data)
    (message "Data merged (currently implemented as replace)"))
  ```
  `kb-restore-all-data` begins by calling `kb-init-core-structures` (line 393), which wipes `kb-microtheories`, events, rules, TMS state. The public docstring promises "merge with existing data instead of replacing".
- **Impact**: A caller passing `merge-p=t` (e.g. importing an RDF-derived KB on top of a curated one — exactly what `kb-rdf-import-*` flows invite) loses all pre-existing knowledge with only a transient echo-area message.
- **Evidence**: quote above.
- **Remediation**: Until real merge exists, signal `kb-validation-error` ("merge not implemented") instead of silently replacing; or implement per-microtheory union with conflict detection.
- **Test idea**: Assert facts in MT A, `kb-load` file containing only MT B with `merge-p=t`, assert MT A facts still present (currently fails).

## Finding 6 — MEDIUM: RDF/Turtle export injection — unescaped literals and URIs

- **Location**: `lisp/kb-rdf.el:419-424` (`kb-rdf-format-turtle-term`), `396-417` (`kb-rdf-serialize-turtle`), `382-384` (`kb-symbol-to-uri`); also `379` (`kb-rdf-serialize-xml` referenced but **never defined** → `:rdf-xml` export is a void-function error)
- **Issue**: Turtle output is built by naive `format`:
  ```elisp
  (:uri (format "<%s>" term))
  (:literal (format "\"%s\"" term))
  ```
  Literals are not escaped for `"`, `\`, or newlines; URIs are not escaped for `>` or whitespace. A fact object that is the string `x" . <http://evil.example/p> <http://evil.example/o> . "` terminates the literal early and injects arbitrary additional triples into the exported document. Symbol-derived URIs (`http://kb.local/resource/<symbol-name>`) pass symbol names through unfiltered — readable symbols can contain `>`, spaces, or `#`. Separately, `kb-rdf-export-microtheory` dispatches `:rdf-xml` to `kb-rdf-serialize-xml`, which does not exist in the file (grep: only the call site at 379).
- **Impact**: Exported RDF is untrustworthy output: downstream consumers (triple stores, validators, web pages) can be fed attacker-controlled triples originating from KB *data* — a data-exfiltration/injection channel whenever KB content derives from imported RDF or user input. The missing XML serializer breaks the other export format entirely.
- **Evidence**: quote above; `kb-value-to-rdf-object` (386-392) passes strings through verbatim.
- **Remediation**: Escape literals per Turtle syntax (`\"`, `\\`, `\n`, or use `"..."@lang`/`^^<dt>` forms with full escaping); reject/percent-encode URIs containing `>`/space; either implement `kb-rdf-serialize-xml` or remove the `:rdf-xml` dispatch and the `("rdf-xml")` option from `kb-rdf-export-to-file`'s completing-read.
- **Test idea**: Assert a fact with object `"a\" . <http://evil/x> <http://evil/y> . \"b"`, export to Turtle, re-parse with an independent check (or regex) — output must contain exactly one triple, no injected predicate.

## Finding 7 — MEDIUM: `kb-rdf-import-url` — unbounded remote fetch, nil-buffer crash, symbol-table pollution

- **Location**: `lisp/kb-rdf.el:446-460` (import-url), `429-443` (import-file), `322-325` (`kb-rdf-uri-to-symbol`)
- **Issue**:
  1. `url-retrieve-synchronously` can return nil (network error); `(with-current-buffer nil ...)` then signals a confusing wrong-type error. No size limit, no content-type check, no scheme allow-list, no redirect control → SSRF against internal endpoints (e.g. `http://169.254.169.254/...`) from an interactive command, and memory DoS from a huge response.
  2. `(search-forward "\n\n")` (line 451) signals if the response has no header/body separator (e.g. `file://` URLs), aborting the import mid-way.
  3. `kb-rdf-uri-to-symbol` `intern`s arbitrary strings derived from untrusted input (`replace-regexp-in-string` only sanitizes character classes, not length or collision): an untrusted document can pollute the global symbol table unboundedly (memory leak / symbol-shadowing of internal names like `BASEMT` after sanitization collisions).
- **Impact**: Interactive users tricked into importing a URL get crashes or silent symbol collisions; in automation, SSRF + unbounded memory.
- **Evidence**:
  ```elisp
  (let ((content (with-current-buffer (url-retrieve-synchronously url)
                   (goto-char (point-min))
                   (search-forward "\n\n")  ; Skip headers
  ```
- **Remediation**: Check for nil buffer and signal a clear error; enforce a max byte count and `http/https`-only schemes; guard `search-forward` with a default; cap interned symbol length and namespace imports behind `kb-rdf-uri-to-symbol` with a collision-safe prefix.
- **Test idea**: Import from a `file://` URL with no blank line and from an unreachable host → expect clean `kb-validation-error`, not raw wrong-type/search-forward errors.

## Finding 8 — MEDIUM: Validation layer is fail-open in four places

- **Location**: `lisp/kb-validation.el:350-364` (`kb-with-validation`), `392-399` (`kb-with-error-recovery`), `403-432` (`kb-validate-system`); `lisp/kb-persistence.el:629-641` (`kb-validate-persistence-data`)
- **Issue**:
  1. `kb-with-validation` resolves its validator by name and **silently skips validation when no `kb-validate-<fn>-params` exists** (`(when validator-fn ...)`) or when `kb-validation-enabled` is nil (global kill switch, toggled by `kb-validation-toggle`). Any new public function is unvalidated by default — the guard is opt-in-by-accident.
  2. `kb-with-error-recovery` — used to wrap *all* of `kb-persist-save`/`kb-persist-load` — catches `error` (which includes every `kb-*-error` subclass) and returns nil after a `message`. Callers cannot distinguish success from failure except by side effects; "validation errors" are downgraded to echo noise.
  3. `kb-validate-system` binds `errors` to nil but its checks `signal` instead of pushing, so `errors` is always empty → the function **always reports "KB System validation passed"**. Its "recursion depth" counter actually counts microtheories, so a KB with >100 microtheory entries signals a spurious "Maximum recursion depth exceeded".
  4. `kb-validate-persistence-data` only *warns* on version mismatch (634-636) and proceeds to load forward-incompatible data; content beyond `:version`/`:timestamp` presence is never checked before restore (see Finding 1 for ordering).
- **Impact**: The safety layer gives the appearance of validation while defaulting to "let it through": malformed saves load, corrupt system state passes validation, and save/load failures return nil silently.
- **Evidence**:
  ```elisp
  (let ((validator-fn (intern-soft (format "kb-validate-%s-params" ',function-name))))
    (when validator-fn            ;; missing validator == no validation
      (apply validator-fn ,params)))
  ```
  ```elisp
  (let ((errors nil) ...)          ;; kb-validate-system
    ... ;; every check signals; nothing ever pushes to errors
    (if errors ... nil) (message "KB System validation passed") t))
  ```
- **Remediation**: Make `kb-with-validation` error when the named validator is missing (fail closed) or maintain an explicit registry; have `kb-with-error-recovery` re-signal `kb-validation-error` (catch only truly unexpected errors, and return a tagged result); fix `kb-validate-system` to collect errors properly and track actual recursion depth; treat version mismatch as an error or run an explicit migration.
- **Test idea**: `(kb-validate-system)` on a KB with 150 valid microtheories must pass (currently signals); a save file with `:version "0.9"` must be rejected or migrated, not silently loaded.

## Finding 9 — MEDIUM: Debugger profiling API is type-broken and crashes on nil; debug log retains full operation payloads

- **Location**: `lisp/kb-debugger.el:111-114` (`kb-debug-profile-start`), `117-129` (`kb-debug-profile-end`), `132-148` (`kb-debug-show-profile`), `268-276` (`kb-debug-show-config`), `66-99` (`kb-debug-log-entry`/`kb-debug-show-log`)
- **Issue**:
  1. `kb-debug-profile-start` stores a plain list `(list 0 0.0 0.0 most-positive-fixnum 0.0)` into `kb-debug-profile-data`, but `kb-debug-profile-end` immediately does `(- end-time start-time)` on that list (wrong-type-argument) and then `setf`s `kb-profile-entry-*` **struct accessors** on the list. Profiling can never complete a single measurement; `kb-debug-show-profile` has the same struct-vs-list confusion.
  2. `kb-debug-profile-data` defaults to nil (line 41-42), so `kb-debug-show-config`'s `(hash-table-count kb-debug-profile-data)` signals on a fresh session.
  3. `kb-debug-log-entry` stores the entire `details` rest-arg payload (arbitrary KB objects, including any secret-bearing facts passed through operations) and `kb-debug-show-log` prints them verbatim to a buffer; there is no redaction and no size/content policy beyond count.
- **Impact**: A documented debugging feature is non-functional (errors on first use), the status command crashes pre-first-use, and the debug buffer becomes a plaintext accumulator of whatever data flowed through the KB — the closest thing to "secrets into logs" in this codebase.
- **Evidence**:
  ```elisp
  (puthash operation (list 0 0.0 0.0 most-positive-fixnum 0.0) kb-debug-profile-data)
  ...
  (let ((start-time (gethash operation kb-debug-profile-data))  ;; a LIST, not a time
        ...
        (duration (- end-time start-time)))                     ;; wrong-type-argument
    ... (setf (kb-profile-entry-count entry) ...)                ;; struct accessor on list
  ```
- **Remediation**: Store a real start timestamp plus a `kb-profile-entry` struct (or consistently use lists with `nth`-based updates); default `kb-debug-profile-data` to a hash table at load; add a redaction/allow-list filter to `kb-debug-log-entry` for details.
- **Test idea**: profile-start/end/show-config on a fresh session must not signal; log an entry containing a sentinel "secret" string and assert it is not present in the shown log (after remediation).

## Finding 10 — MEDIUM: Saved state and backups are plaintext, unpermissioned, at predictable shared-/tmp paths in tests; no secret handling anywhere

- **Location**: `test/test-kb-persistence.el:72,108,144` (`/tmp/test-kb.el`, `/tmp/test-kb-inc.el`, `/tmp/test-kb-auto.el`), `test/test-simple-persistence.el:38`; `lisp/kb-persistence.el:690-697` (backups beside original), `735-741` + kb-advanced-system.el:513-519 (`kb-backup` writes `kb-backup-<timestamp>.el` into `default-directory`)
- **Issue**: The full KB — every fact, justification, microtheory, namespace, and any credential-like object a user ever asserted — is serialized with `prin1` (readable by anyone who can read the file; `copy-file` backups preserve mode and multiply copies up to `kb-persistence-backup-count` + unbounded `.backup` history in the same directory). There is no redaction, no encryption, no permission tightening (`set-file-modes` never called), and no path confinement: `kb-persist-save`/`kb-persist-load` accept any filename, including traversal (`../../...`), since they only check directory writability/existence. Tests compound this with fixed, predictable filenames in world-writable `/tmp` — in a multi-user environment another user can pre-create `/tmp/test-kb.el` as a symlink and have the test (or any automation using the same names) write through it.
- **Impact**: Secret exposure via saved state/backups; symlink-following write in shared-tmp test runs; library callers can be talked into reading/writing arbitrary paths.
- **Evidence**:
  ```elisp
  (let ((test-file "/tmp/test-kb.el"))   ;; test-kb-persistence.el:72
  ...
  (copy-file filename backup-name)       ;; kb-persistence.el:696, no mode control
  ```
- **Remediation**: Use `make-temp-file`/`make-temp-name` (or `temp-file` semantics with random suffixes) in tests; optionally `set-file-modes` saves to 0600; document (and ideally enforce an allow-list for) the save/load path contract in library use; add an optional secret-redaction hook applied at serialize time.
- **Test idea**: Run the persistence tests with `/tmp/test-kb.el` pre-created as a symlink to a sentinel file; assert the sentinel is untouched (currently would be overwritten).

## Finding 11 — LOW: Cache key collisions, regex-based subject invalidation, and size-stat drift

- **Location**: `lisp/kb-cache.el:92-95` (`kb-cache-key`), `218-234` (`kb-cache-invalidate-subject`), `114-134` (`kb-cache-put`), `165-180` (nil-result handling); duplicate `kb-cached-query` at kb-advanced-system.el:321-338
- **Issue**:
  1. Keys are `format "%s:%s"` over `%S`-rendered args with no escaping. Symbols may legally contain `:`, so `(query 'a 'b:c 'd)` and `(query 'a:b 'c 'd)` produce the identical key `"query:a:b:c:d"` — a collision serves one query's result for another (wrong answer, "hit"-labeled).
  2. `kb-cache-invalidate-subject` uses the subject's `%S` as an unquoted regex (`(string-match-p (format "%S" subject) key)`): metacharacters in subjects cause over-invalidation (e.g. subject `s` matches every key containing the letter), and subjects whose print form appears inside unrelated parts (mt name, predicate) are misattributed. `kb-cache-auto-invalidate-on-add` (241) formats `"inference.*%S"` with the subject as a format argument — regex injection by design.
  3. `kb-cache-put` increments `total-size` even when overwriting an existing key (134), so the stat drifts from `hash-table-count` over time; `kb-cache-get` treats a cached `nil` result as a miss (172: `if cached-result`), so negative results are never served from cache and `access-count`/hit-rate stats are misleading.
  4. `kb-cached-query` is defined twice (kb-cache.el:165 and kb-advanced-system.el:321); the advanced-system copy wins at load and drops the explicit `mt`/ttl arguments on put — maintenance hazard.
- **Impact**: Rare wrong-answer collisions, unpredictable invalidation breadth, misleading stats; not directly exploitable but undermines trust in the cache layer that Finding 2 already shows is unsound.
- **Evidence**:
  ```elisp
  (format "%s:%s" operation
          (mapconcat (lambda (arg) (format "%S" arg)) args ":"))
  ...
  (when (string-match-p (format "%S" subject) key)   ;; subject as regex
  ```
- **Remediation**: Build keys from a length-prefixed or quoted encoding (or hash the printed key); match subjects by parsing structured keys instead of regex; only increment size on insert-new; wrap results in a `(cached . value)` tag so nil results are cacheable; delete the duplicate definition.
- **Test idea**: Cache `(kb-cached-query 'a 'b:c 'd)` then query `(kb-cached-query 'a:b 'c 'd)` — must miss, not return the first result.

## Finding 12 — LOW: Test-suite defects — vacuous assertions, destructive /tmp cleanup, framework state leaks

- **Location**: `test/test-kb-persistence.el:140-156` (`test-auto-save`), `116-131` + `test/test-simple-persistence.el:56-75` (backup tests), `lisp/kb-testing.el:94-108` (`kb-deftest-suite`), `154-171` (`kb-assert-inference`), `416-431` (example suite)
- **Issue**:
  1. `test-auto-save` contains **no assertion**: it enables auto-save, sleeps 1.1 s, and deletes the file `when` it exists — it passes no matter what (this is one of the "incomplete-feature" tests AGENTS.md warns about; it asserts the wrong contract by asserting nothing).
  2. Both backup tests `cd "/tmp"` and then `delete-file` **every** `kb-backup-*.el` in `/tmp` — destructive to concurrent/other runs' backups and to any user file matching the pattern.
  3. `kb-deftest-suite` sets the global `kb-test-current-suite` and never resets it, so later top-level `kb-deftest` forms register into the last-defined suite (or error); `kb-assert-inference` adds premises to the global KB with no teardown, polluting subsequent tests; `kb-deftest` creates its temp microtheory **at macro-expansion/load time** with `(random 10000)` suffixes (collision-prone, and load-time side effects).
  4. Minor: the example suite's `bird-flying-default` asserts `(kb-assert-fact-exists 'Pingu 'can-fly nil)` — a *nil-object existence* check, a fragile contract that depends on the KB storing explicit nil facts (and interacts oddly with `kb-validate-fact-structure`'s `(eq subject object)` rejection logic, kb-validation.el:173-174).
- **Impact**: The suite gives false confidence (a test that can't fail), risks deleting unrelated files, and cross-contaminates tests through leaked global state.
- **Evidence**:
  ```elisp
  ;; Check if file was created
  (when (file-exists-p test-file)
    (delete-file test-file))     ;; no `should` anywhere in the test
  ```
- **Remediation**: Assert `(should (file-exists-p test-file))` with a deterministic trigger (call the save lambda directly rather than racing a timer); use per-test temp dirs instead of shared `/tmp` patterns and delete only files the test created; save/restore `kb-test-current-suite` and wrap `kb-assert-inference` premises in `unwind-protect` cleanup; move temp-MT creation into test setup.
- **Test idea**: Mutation-check the runner: temporarily break auto-save (e.g. point it at an unwritable dir) and confirm `test-auto-save` fails — today it stays green.

---

## Notes (not counted as findings)

- `kb-persistence.el` save path does check directory existence/writability and rejects empty/non-string filenames — those guards are fine; the gaps are post-read (Finding 1) and path scope (Finding 10).
- `run-tests.el` simply loads test files (no `ert-run-tests-batch` inside); per AGENTS.md invocation is `-f ert-run-tests-batch-and-exit`. `test-microtheories.el` is skipped there due to known corruption — consistent with AGENTS.md.
- `kb-cache-evict-lru` math is sound for sane `max-size` (evicts to 80%), though `max-size=0` would cause evict-on-every-put churn.
- No token/credential handling exists in any reviewed file, so "secrets in saved state" reduces to whatever users assert into the KB (Finding 10) and what the debug log accumulates (Finding 9).
