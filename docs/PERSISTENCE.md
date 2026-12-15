# KB Persistence System Documentation

The KB persistence system writes versioned Emacs Lisp s-expression snapshots. It preserves microtheories, facts, rules, events, non-monotonic rules, TMS records, and selected system settings. Save and load operations use the public `kb-save` and `kb-load` APIs.

## Basic Usage

### Save

```elisp
(kb-init)
(kb-assert 'Socrates 'is-a 'human)
(kb-save "my-knowledge-base.el")

;; This API also writes a complete snapshot. See "Incremental Saves".
(kb-incremental-save "kb-incremental.el")

;; Write a timestamped snapshot in the current directory.
(kb-backup)
```

The destination directory must already exist and be writable.

### Load

```elisp
;; Replace the current state with the snapshot.
(kb-load "my-knowledge-base.el")

;; This currently has the same replacement behavior.
(kb-load "my-knowledge-base.el" t)
```

A successful load returns `t`. A failed load returns `nil` through the KB error-recovery API and restores the prior live state.

### Interactive Commands

```text
M-x kb-save-to-file
M-x kb-load-from-file
M-x kb-backup
```

## Snapshot Format

A snapshot is one property list serialized with `print-circle`, unlimited print depth, and unlimited print length:

```elisp
(:version "1.0"
 :timestamp (25953 51234)
 :incremental-p nil
 :microtheories (...)
 :current-mt CommonSenseMt
 :events (...)
 :processes (...)
 :event-relations (...)
 :event-counters (...)
 :default-rules (...)
 :exceptions (...)
 :justifications (...)
 :tms-facts (...)
 :tms-justifications (...)
 :cache-enabled nil
 :debug-enabled nil
 ...)
```

Required sections include the version, timestamp, microtheories, current microtheory, events, processes, event relations, event counters, default rules, and exceptions. Optional sections are emitted when the corresponding optional modules and values are available.

Loading validates required keys and their serialized types before changing live state. The current microtheory must be a symbol present in the serialized microtheory alist. After restoration, consistency validation checks microtheory parents, fact microtheory references, and TMS premise references. Header-only files are not valid snapshots.

### Serialized State

- Microtheory metadata, facts, rules, inheritance settings, and local-fact indexes.
- Events, processes, event relations, and event counters.
- Default rules, exceptions, and available justification data.
- TMS fact records, justifications, belief status, and the next justification ID.
- Selected inference counters and settings.
- Cache enablement and cache configuration, debug enablement, and RDF namespaces.

Inference workers and active tasks are runtime state rather than snapshot contents. Cache entries are also not serialized.

## Incremental Saves

`kb-incremental-save` and `(kb-save filename t)` write a **complete state snapshot** with `:incremental-p` set to a non-nil value. They do not write a changed-items-only delta and do not reduce snapshot I/O.

The changed-items table and change-marking hooks exist, but the serializer does not use that table to select snapshot contents. Incremental snapshots are loaded with the same full-snapshot restore path as ordinary snapshots. An incremental save does not update the last-full-save timestamp.

## Merge Loads

Passing a non-nil second argument to `kb-load` currently replaces live state. Distinct merge behavior is not implemented. Existing facts that are absent from the snapshot do not survive either load form.

## Cache and Settings

Successful loads explicitly restore enabled and disabled cache and debug values, including nil. Cache size and TTL settings are restored when present in the snapshot.

All pre-load cache entries are cleared and cache statistics are reset. Cached answers from the replaced live state therefore cannot satisfy queries against the loaded snapshot. Cache contents and statistics are included in load rollback snapshots so a failed load restores the prior cache as well as the prior KB state.

## TMS Dependencies

TMS justifications and belief status are serialized. Dependent links are derived data and are rebuilt only after all TMS fact records have loaded:

1. Every restored justification in a fact record receives a back-reference to that record.
2. Every premise reference is resolved in the restored TMS fact table.
3. The dependent fact record is linked to each restored premise record.

This allows premise retraction and belief revision to propagate after a save/load cycle. Saved belief status is not recomputed merely because a file was loaded.

## Atomic Saves and Failure Semantics

A save serializes the complete snapshot in memory, writes a sibling temporary file, optionally backs up an existing target, and atomically renames the temporary file over the target. Temporary files are removed on pre-commit failures.

### Before replacement

Serialization, temporary-file, backup, and rename behavior has these semantics:

- Serialization or rename failure returns `nil` and leaves the previous target unchanged.
- Backup creation failure is reported as a warning, but does not by itself abort the save.
- A failed save does not advance the last-full-save timestamp unless atomic replacement has already occurred.

### After replacement

When a compatible `sync` executable is available, the parent directory is synced after rename. Directory sync failure has explicit post-commit semantics:

- The function returns `nil`.
- The message states that KB replacement succeeded but directory sync failed.
- The target contains the newly committed snapshot. No rollback is claimed or attempted.
- A full save's last-full-save timestamp remains updated because replacement succeeded.

If no compatible `sync` executable is available, the save can still succeed. Atomic replacement remains in effect, but crash durability of the rename is not guaranteed and a warning is emitted.

## Load Validation and Rollback

Read errors, malformed data, invalid required sections, restore errors, and consistency failures return `nil`. Load-affected global values and mutable hash contents are snapshotted before restoration. On failure, those values are restored, including microtheories, TMS state, settings, inheritance caches, and query cache contents.

Files larger than 50 MB prompt for confirmation before loading in interactive-capable sessions.

## Backups and Recovery

With `kb-persistence-auto-backup` non-nil, saving over an existing target creates a unique timestamped sibling backup before replacement. The default retention is five backups:

```elisp
(setq kb-persistence-backup-count 10)
(setq kb-persistence-auto-backup t)
```

`kb-recovery-restore-backup` loads the newest actual backup through the normal validation and rollback path.

## Auto-save

```elisp
(kb-auto-save-enable 30 "auto-save.el")
(kb-auto-save-disable)
```

Auto-save uses a cancelable periodic timer and the same snapshot and failure semantics as a direct incremental save. Disabling auto-save cancels its pending timer.

## Streaming and Compression

Streaming serialization and streaming loads are not implemented. The complete snapshot is constructed in memory, and the complete file is read as one s-expression.

Compression is not implemented. `kb-persistence-compress-files` is a reserved compatibility setting and has no effect on the plain s-expression output.

## Status and Validation

```elisp
(kb-persistence-status)
(kb-validate-kb)
(kb-validate-consistency)
```

Expected negative-path operations print KB error messages even though the public save or load API returns `nil` without propagating the original error to its caller.
