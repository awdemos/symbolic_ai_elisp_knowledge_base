;;; kb-persistence.el --- Persistent Storage System for KB
;; -*- lexical-binding: t; -*-

;; Author: AI Assistant
;; Keywords: ai, knowledge base, persistence, storage
;; Version: 1.0

;;; Commentary:

;; This module provides persistent storage capabilities for the KB system.
;; It handles serialization and deserialization of all KB components including
;; microtheories, facts, rules, events, TMS justifications, and system state.
;; The system uses s-expressions with print-circle for circular references
;; and supports both full and incremental save/load operations.

;;; Code:

(require 'cl-lib)
(require 'kb-structs)
(require 'kb-validation)

(defvar kb-event-counters)
(defvar kb-event-relations)

;;; Configuration

(defvar kb-persistence-file-version "1.0"
  "Version of the persistence file format.")

(defvar kb-persistence-backup-count 5
  "Number of backup files to maintain.")

(defvar kb-persistence-auto-backup t
  "Whether to create backups automatically on save.")

(defvar kb-persistence-compress-files nil
  "Reserved compatibility setting; persistence compression is not implemented.")

(defvar kb-persistence-validate-on-load t
  "Whether to validate data consistency on load.")

(defvar kb-auto-save-timer nil
  "Timer used for automatic KB saves, or nil when auto-save is disabled.")

(defvar kb-persistence-last-full-save nil
  "Timestamp of last full save operation.")

;;; Core persistence functions

(defun kb-persistence--sync-directory (directory)
  "Sync DIRECTORY after a rename when the platform provides sync.
Without sync, readers still see atomic replacement, but the rename is not
guaranteed to survive an operating-system crash."
  (let ((sync-program (executable-find "sync")))
    (if (not sync-program)
        (progn
          (message
           "KB directory sync unavailable; rename may not survive an OS crash")
          nil)
      (let ((status (call-process sync-program nil nil nil
                                  "-d" "--" directory)))
        (unless (and (integerp status) (zerop status))
          (signal 'kb-validation-error
                  (list "Failed to sync KB parent directory"
                        directory status)))
        t))))

(defun kb-persist-save (filename &optional incremental-p)
  "Save the entire KB state to FILENAME.
If INCREMENTAL-P is non-nil, mark the complete snapshot as incremental.
Atomic replacement is followed by parent-directory sync when available.
If sync fails after replacement, return nil, report the committed target,
and retain the updated full-save timestamp."
  (interactive "FSave KB to: ")
  (kb-with-error-recovery
    (unless (stringp filename)
      (signal 'kb-validation-error '("Filename must be a string")))
    (when (string= filename "")
      (signal 'kb-validation-error '("Filename cannot be empty")))
    (let* ((target-file (expand-file-name filename))
           (directory (file-name-directory target-file))
           (temporary-file nil)
           (data nil)
           (sync-failure nil))
      (unless (file-directory-p directory)
        (signal 'kb-validation-error
                (list "Directory does not exist" directory)))
      (unless (file-writable-p directory)
        (signal 'kb-validation-error
                (list "Directory not writable" directory)))
      (condition-case err
          (setq data (kb-serialize-all-data incremental-p))
        (error
         (signal 'kb-validation-error
                 (list "Failed to serialize KB data"
                       (error-message-string err)))))
      (unwind-protect
          (progn
            (condition-case err
                (progn
                  (setq temporary-file
                        (make-temp-file
                         (expand-file-name
                          (concat "." (file-name-nondirectory target-file)
                                  ".tmp-")
                          directory)
                         nil ".el"))
                  (with-temp-file temporary-file
                    (let ((print-circle t)
                          (print-level nil)
                          (print-length nil)
                          (print-readably t))
                      (prin1 data (current-buffer))))
                  (when kb-persistence-auto-backup
                    (condition-case backup-err
                        (kb-create-backup target-file)
                      (error
                       (message "Backup creation failed: %s"
                                (error-message-string backup-err)))))
                  (rename-file temporary-file target-file t)
                  (setq temporary-file nil)
                  (unless incremental-p
                    (setq kb-persistence-last-full-save (current-time)))
                  (condition-case sync-err
                      (kb-persistence--sync-directory directory)
                    (error
                     (setq sync-failure sync-err))))
              (error
               (signal 'kb-validation-error
                       (list "Failed to write KB atomically"
                             target-file (error-message-string err)))))
            (if sync-failure
                (progn
                  (message
                   "KB replacement succeeded at %s, but directory sync failed: %s"
                   target-file (error-message-string sync-failure))
                  nil)
              (condition-case err
                  (let ((size (file-attribute-size
                               (file-attributes target-file))))
                    (message "KB saved to %s (%d bytes)" target-file size))
                (error
                 (message "KB saved to %s (size unknown)" target-file)))
              t))
        (when (and temporary-file (file-exists-p temporary-file))
          (delete-file temporary-file))))))

(defconst kb-persistence--state-variables
  '(kb-microtheories kb-current-mt kb-events kb-processes
    kb-event-relations kb-event-counters kb-default-rules kb-exceptions
    kb-justifications kb-defeated-justifications kb-tms-facts
    kb-tms-justifications kb-tms-next-id kb-inference-timeout kb-task-counter
    kb-cache-enabled kb-cache-max-size kb-cache-default-ttl kb-cache-table
    kb-cache-stats kb-debug-enabled
    kb-rdf-namespaces kb-inheritance-cache kb-inference-workers kb-active-tasks
    kb-inference-blackboard)
  "Variables that a load can replace or mutate.")

(defun kb-persistence--snapshot-state ()
  "Snapshot all load-affected variables, including mutable hash contents."
  (mapcar
   (lambda (symbol)
     (if (boundp symbol)
         (let ((value (symbol-value symbol)))
           (list symbol t value
                 (when (hash-table-p value) (copy-hash-table value))))
       (list symbol nil nil nil)))
   kb-persistence--state-variables))

(defun kb-persistence--restore-state (snapshot)
  "Restore SNAPSHOT, preserving original objects and optional boundness."
  (dolist (entry snapshot)
    (let ((symbol (nth 0 entry))
          (bound-p (nth 1 entry))
          (value (nth 2 entry))
          (hash-copy (nth 3 entry)))
      (if bound-p
          (progn
            (when (hash-table-p value)
              (clrhash value)
              (maphash (lambda (key item) (puthash key item value))
                       hash-copy))
            (set symbol value))
        (when (boundp symbol)
          (makunbound symbol))))))

(defun kb-persist-load (filename &optional merge-p)
  "Load KB state from FILENAME, replacing current state.
MERGE-P currently selects the same replacement behavior.
Any failure restores all live state and returns nil through error recovery."
  (interactive "fLoad KB from: ")
  (kb-with-error-recovery
    (unless (stringp filename)
      (signal 'kb-validation-error '("Filename must be a string")))
    (when (string= filename "")
      (signal 'kb-validation-error '("Filename cannot be empty")))
    (unless (file-exists-p filename)
      (signal 'kb-validation-error (list "File does not exist" filename)))
    (unless (file-readable-p filename)
      (signal 'kb-validation-error (list "File not readable" filename)))
    (let ((size (file-attribute-size (file-attributes filename))))
      (when (and size (> size 50000000))
        (unless (y-or-n-p
                 (format "Large file (%d bytes). Continue loading? " size))
          (signal 'kb-validation-error '("Load cancelled by user")))))
    (let ((state-snapshot (kb-persistence--snapshot-state))
          (print-circle t)
          (data nil))
      (condition-case err
          (progn
            (condition-case read-err
                (setq data
                      (with-temp-buffer
                        (insert-file-contents filename)
                        ;; KB files must be plain data: reject reader-macro
                        ;; dispatch (#.) before read() can evaluate it.
                        (goto-char (point-min))
                        (when (search-forward "#." nil t)
                          (signal 'kb-validation-error
                                  (list "Refusing to load file containing reader-macro dispatch #."
                                        filename)))
                        (goto-char (point-min))
                        (read (current-buffer))))
              (error
               (signal 'kb-validation-error
                       (list "Failed to read or parse KB file"
                             filename (error-message-string read-err)))))
            (kb-validate-persistence-data data)
            (if merge-p
                (kb-merge-data data)
              (kb-restore-all-data data))
            (when kb-persistence-validate-on-load
              (unless (kb-validate-consistency)
                (signal 'kb-validation-error
                        '("Loaded KB failed consistency validation"))))
            (message "KB loaded from %s" filename)
            t)
        (error
         (condition-case rollback-err
             (kb-persistence--restore-state state-snapshot)
           (error
            (signal 'kb-validation-error
                    (list "KB load and state rollback failed"
                          filename
                          (error-message-string err)
                          (error-message-string rollback-err)))))
         (signal 'kb-validation-error
                 (list "KB load failed; previous state restored"
                       filename (error-message-string err))))))))

;;; Recovery Functions

(defun kb-recovery-restore-backup (filename)
  "Restore the newest actual backup of FILENAME."
  (let ((backup-file (car (kb-persistence--backup-files filename))))
    (unless backup-file
      (signal 'kb-validation-error '("No backup file available for recovery")))
    (message "Attempting recovery from backup: %s" backup-file)
    (kb-persist-load backup-file)))

;;; Data serialization

(defun kb-serialize-all-data (&optional incremental-p)
  "Serialize all KB data structures.
If INCREMENTAL-P is non-nil, mark the complete snapshot as incremental."
  (let ((data (list :version kb-persistence-file-version
                   :timestamp (current-time)
                   :incremental-p incremental-p)))
    
    ;; Core KB structures
    (setq data (plist-put data :microtheories (kb-serialize-microtheories incremental-p)))
    (setq data (plist-put data :current-mt kb-current-mt))
    
    ;; Event system
    (setq data (plist-put data :events (kb-serialize-events incremental-p)))
    (setq data (plist-put data :processes (kb-serialize-processes incremental-p)))
    (setq data (plist-put data :event-relations (kb-serialize-event-relations incremental-p)))
    (setq data (plist-put data :event-counters (kb-hash-table-to-alist kb-event-counters)))
    
    ;; Non-monotonic reasoning
    (setq data (plist-put data :default-rules (kb-serialize-default-rules incremental-p)))
    (setq data (plist-put data :exceptions (kb-serialize-exceptions incremental-p)))
    (when (boundp 'kb-justifications)
      (setq data (plist-put data :justifications
                            (kb-serialize-justifications incremental-p))))
    (when (boundp 'kb-defeated-justifications)
      (setq data (plist-put data :defeated-justifications
                            kb-defeated-justifications)))
    
    ;; TMS system (if available)
    (when (boundp 'kb-tms-facts)
      (setq data (plist-put data :tms-facts (kb-serialize-tms-facts incremental-p))))
    (when (boundp 'kb-tms-justifications)
      (setq data (plist-put data :tms-justifications (kb-serialize-tms-justifications incremental-p))))
    (when (boundp 'kb-tms-next-id)
      (setq data (plist-put data :tms-next-id kb-tms-next-id)))
    
    ;; Inference system (minimal state) - if available
    (when (boundp 'kb-inference-timeout)
      (setq data (plist-put data :inference-timeout kb-inference-timeout)))
    (when (boundp 'kb-task-counter)
      (setq data (plist-put data :task-counter kb-task-counter)))
    
    ;; Cache system
    (when (boundp 'kb-cache-enabled)
      (setq data (plist-put data :cache-enabled kb-cache-enabled)))
    (when (boundp 'kb-cache-max-size)
      (setq data (plist-put data :cache-max-size kb-cache-max-size)))
    (when (boundp 'kb-cache-default-ttl)
      (setq data (plist-put data :cache-default-ttl kb-cache-default-ttl)))
    
    ;; Debug settings (if available)
    (when (boundp 'kb-debug-enabled)
      (setq data (plist-put data :debug-enabled kb-debug-enabled)))
    
    ;; RDF namespaces (if available)
    (when (boundp 'kb-rdf-namespaces)
      (setq data (plist-put data :rdf-namespaces (kb-hash-table-to-alist kb-rdf-namespaces))))
    
    data))

(defun kb-serialize-microtheories (&optional incremental-p)
  "Serialize microtheories hash table."
  (let ((result (make-hash-table :test 'equal)))
    (maphash (lambda (key mt)
               (puthash key (kb-serialize-microtheory mt) result))
             kb-microtheories)
    (kb-hash-table-to-alist result)))

(defun kb-serialize-microtheory (mt)
  "Serialize a single microtheory."
  (list :name (kb-microtheory-name mt)
        :parent-mts (kb-microtheory-parent-mts mt)
        :facts (kb-serialize-microtheory-facts (kb-microtheory-facts mt))
        :rules (mapcar #'kb-serialize-rule (kb-microtheory-rules mt))
        :inherits-from (kb-microtheory-inherits-from mt)
        :temp-p (kb-microtheory-temp-p mt)
        :created-at (kb-microtheory-created-at mt)
        :priority (kb-microtheory-priority mt)
        :inheritance-mode (kb-microtheory-inheritance-mode mt)
        :local-facts (when (hash-table-p (kb-microtheory-local-facts mt))
                       (kb-hash-table-to-alist
                        (kb-microtheory-local-facts mt)))))

(defun kb-serialize-microtheory-facts (facts-hash)
  "Serialize microtheory facts hash table."
  (let ((facts-list nil))
    (maphash (lambda (key fact-list)
               (dolist (fact fact-list)
                 (push (kb-serialize-fact fact) facts-list)))
             facts-hash)
    (nreverse facts-list)))

(defun kb-serialize-fact (fact)
  "Serialize a fact structure."
  (list :subject (kb-fact-subject fact)
        :predicate (kb-fact-predicate fact)
        :object (kb-fact-object fact)
        :certainty (kb-fact-certainty fact)
        :microtheory (kb-fact-microtheory fact)
        :justification (kb-fact-justification fact)
        :temporal-info (kb-fact-temporal-info fact)))

(defun kb-serialize-rule (rule)
  "Serialize a rule structure."
  (list :name (kb-rule-name rule)
        :premises (kb-rule-premises rule)
        :conclusion (kb-rule-conclusion rule)
        :microtheory (kb-rule-microtheory rule)
        :priority (kb-rule-priority rule)
        :temporal-p (kb-rule-temporal-p rule)))



(defun kb-serialize-events (&optional incremental-p)
  "Serialize events hash table."
  (kb-hash-table-to-alist kb-events))

(defun kb-serialize-processes (&optional incremental-p)
  "Serialize processes hash table."
  (kb-hash-table-to-alist kb-processes))

(defun kb-serialize-event-relations (&optional incremental-p)
  "Serialize event relations list."
  kb-event-relations)

(defun kb-serialize-default-rules (&optional incremental-p)
  "Serialize default rules list."
  (mapcar #'kb-serialize-default-rule kb-default-rules))

(defun kb-serialize-default-rule (rule)
  "Serialize a default rule structure."
  (list :name (kb-default-rule-name rule)
        :premises (kb-default-rule-premises rule)
        :conclusion (kb-default-rule-conclusion rule)
        :exceptions (kb-default-rule-exceptions rule)
        :strength (kb-default-rule-strength rule)
        :specificity (kb-default-rule-specificity rule)
        :microtheory (kb-default-rule-microtheory rule)))

(defun kb-serialize-exceptions (&optional incremental-p)
  "Serialize exceptions list."
  (mapcar #'kb-serialize-exception kb-exceptions))

(defun kb-serialize-exception (exception)
  "Serialize an exception structure."
  (list :name (kb-exception-name exception)
        :applies-to (kb-exception-applies-to exception)
        :conditions (kb-exception-conditions exception)
        :conclusion (kb-exception-conclusion exception)
        :priority (kb-exception-priority exception)
        :microtheory (kb-exception-microtheory exception)))

(defun kb-serialize-justifications (&optional incremental-p)
  "Serialize justifications hash table."
  (kb-hash-table-to-alist kb-justifications))

(defun kb-serialize-tms-facts (&optional incremental-p)
  "Serialize TMS facts hash table."
  (let ((result (make-hash-table :test 'equal)))
    (maphash (lambda (key fact-record)
               (puthash key (kb-serialize-tms-fact-record fact-record) result))
             kb-tms-facts)
    (kb-hash-table-to-alist result)))

(defun kb-serialize-tms-fact-record (record)
  "Serialize a TMS fact record."
  (list :subject (kb-fact-record-subject record)
        :predicate (kb-fact-record-predicate record)
        :object (kb-fact-record-object record)
        :microtheory (kb-fact-record-microtheory record)
        :justifications (mapcar #'kb-serialize-tms-justification 
                               (kb-fact-record-justifications record))
        :dependents (mapcar (lambda (dep)
                             (list (kb-fact-record-subject dep)
                                   (kb-fact-record-predicate dep)
                                   (kb-fact-record-object dep)))
                           (kb-fact-record-dependents record))
        :belief-status (kb-fact-record-belief-status record)))

(defun kb-serialize-tms-justification (just)
  "Serialize a TMS justification."
  (list :premises (kb-justification-premises just)
        :rule (kb-justification-rule just)
        :support-type (kb-justification-support-type just)
        :timestamp (kb-justification-timestamp just)
        :active-p (kb-justification-active-p just)))

(defun kb-serialize-tms-justifications (&optional incremental-p)
  "Serialize TMS justifications hash table."
  (let ((result (make-hash-table :test 'equal)))
    (maphash (lambda (key just)
               (puthash key (kb-serialize-tms-justification just) result))
             kb-tms-justifications)
    (kb-hash-table-to-alist result)))

(defun kb-hash-table-to-alist (hash-table)
  "Convert hash table to alist for serialization."
  (let ((alist nil))
    (maphash (lambda (key value)
               (push (cons key value) alist))
             hash-table)
    (nreverse alist)))

;;; Data deserialization

(defun kb-restore-all-data (data)
  "Restore all KB data from serialized form."
  
  ;; Initialize all systems first
  (kb-init-core-structures)
  
  ;; Restore microtheories
  (when (plist-get data :microtheories)
    (kb-restore-microtheories (plist-get data :microtheories)))
  
  ;; Restore current microtheory
  (setq kb-current-mt (or (plist-get data :current-mt) 'BaseMt))
  
  ;; Restore events
  (when (plist-get data :events)
    (setq kb-events (kb-alist-to-hash-table (plist-get data :events))))
  
  ;; Restore processes
  (when (plist-get data :processes)
    (setq kb-processes (kb-alist-to-hash-table (plist-get data :processes))))
  
  ;; Restore event relations
  (when (plist-get data :event-relations)
    (setq kb-event-relations (plist-get data :event-relations)))
  
  ;; Restore event counters
  (when (plist-get data :event-counters)
    (setq kb-event-counters (kb-alist-to-hash-table (plist-get data :event-counters))))
  
  ;; Restore non-monotonic reasoning
  (when (plist-get data :default-rules)
    (setq kb-default-rules (mapcar #'kb-deserialize-default-rule 
                                  (plist-get data :default-rules))))
  
  (when (plist-get data :exceptions)
    (setq kb-exceptions (mapcar #'kb-deserialize-exception 
                               (plist-get data :exceptions))))
  
  (when (and (boundp 'kb-justifications)
             (plist-get data :justifications))
    (setq kb-justifications
          (kb-alist-to-hash-table (plist-get data :justifications))))
  
  (when (and (boundp 'kb-defeated-justifications)
             (plist-get data :defeated-justifications))
    (setq kb-defeated-justifications
          (plist-get data :defeated-justifications)))
  
  ;; Restore TMS system
  (when (and (boundp 'kb-tms-facts) (plist-get data :tms-facts))
    (kb-restore-tms-facts (plist-get data :tms-facts)))
  
  (when (and (boundp 'kb-tms-justifications)
             (plist-get data :tms-justifications))
    (kb-restore-tms-justifications
     (plist-get data :tms-justifications)))
  
  (when (and (boundp 'kb-tms-next-id) (plist-get data :tms-next-id))
    (setq kb-tms-next-id (plist-get data :tms-next-id)))

  (when (and (boundp 'kb-tms-facts)
             (hash-table-p kb-tms-facts)
             (fboundp 'kb-tms-fact-key))
    (kb-persistence--rebuild-tms-dependencies))

  ;; Restore inference system settings
  (when (plist-get data :inference-timeout)
    (setq kb-inference-timeout (plist-get data :inference-timeout)))
  
  (when (plist-get data :task-counter)
    (setq kb-task-counter (plist-get data :task-counter)))
  
  ;; Restore cache settings and discard answers from the replaced state
  (when (boundp 'kb-cache-enabled)
    (setq kb-cache-enabled (plist-get data :cache-enabled)))
  (when (and (boundp 'kb-cache-max-size)
             (plist-member data :cache-max-size))
    (setq kb-cache-max-size (plist-get data :cache-max-size)))
  (when (and (boundp 'kb-cache-default-ttl)
             (plist-member data :cache-default-ttl))
    (setq kb-cache-default-ttl (plist-get data :cache-default-ttl)))
  (when (boundp 'kb-cache-table)
    (clrhash kb-cache-table)
    (when (fboundp 'kb-cache-reset-stats)
      (kb-cache-reset-stats)))

  ;; Restore debug settings
  (when (boundp 'kb-debug-enabled)
    (setq kb-debug-enabled (plist-get data :debug-enabled)))
  
  ;; Restore RDF namespaces
  (when (plist-get data :rdf-namespaces)
    (setq kb-rdf-namespaces (kb-alist-to-hash-table (plist-get data :rdf-namespaces))))
  
  ;; Rebuild inference workers if needed
  (when (and (boundp 'kb-inference-workers) (null kb-inference-workers))
    (kb-init-inference-engine)))

(defun kb-init-core-structures ()
  "Initialize core KB data structures without loading optional modules."
  (setq kb-microtheories (make-hash-table :test 'equal))
  (setq kb-events (make-hash-table :test 'equal))
  (setq kb-processes (make-hash-table :test 'equal))
  (setq kb-default-rules nil)
  (setq kb-exceptions nil)
  (when (boundp 'kb-event-relations)
    (setq kb-event-relations (make-hash-table :test 'equal)))
  (when (boundp 'kb-event-counters)
    (setq kb-event-counters (make-hash-table :test 'equal)))
  (when (boundp 'kb-justifications)
    (setq kb-justifications (make-hash-table :test 'equal)))
  (when (boundp 'kb-defeated-justifications)
    (setq kb-defeated-justifications nil))
  (when (boundp 'kb-tms-facts)
    (setq kb-tms-facts (make-hash-table :test 'equal)))
  (when (boundp 'kb-tms-justifications)
    (setq kb-tms-justifications (make-hash-table :test 'equal)))
  (when (boundp 'kb-rdf-namespaces)
    (setq kb-rdf-namespaces (make-hash-table :test 'equal))))

(defun kb-restore-microtheories (mt-data)
  "Restore microtheories from serialized data."
  (dolist (mt-entry mt-data)
    (let ((name (car mt-entry))
          (data (cdr mt-entry)))
      (kb-restore-microtheory name data)))
  (when (fboundp 'kb-clear-inheritance-cache)
    (kb-clear-inheritance-cache)))

(defun kb-restore-microtheory (name data)
  "Restore a single microtheory."
  (let* ((parent-mts (plist-get data :parent-mts))
         (mt (kb-microtheory-create
              :name (or (plist-get data :name) name)
              :parent-mts parent-mts
              :facts (kb-deserialize-microtheory-facts
                      (plist-get data :facts))
              :rules (mapcar #'kb-deserialize-rule (plist-get data :rules))
              :inherits-from (or (plist-get data :inherits-from) parent-mts)
              :temp-p (plist-get data :temp-p)
              :created-at (or (plist-get data :created-at) (current-time))
              :priority (or (plist-get data :priority) 0)
              :inheritance-mode (or (plist-get data :inheritance-mode) 'merge)
              :local-facts (kb-alist-to-hash-table
                            (plist-get data :local-facts)))))
    (puthash name mt kb-microtheories)))

(defun kb-deserialize-microtheory-facts (facts-list)
  "Deserialize microtheory facts into a subject-keyed hash table."
  (let ((facts-hash (make-hash-table :test 'equal)))
    (dolist (fact-data facts-list)
      (let* ((fact (kb-deserialize-fact fact-data))
             (subject (kb-fact-subject fact))
             (existing-facts (gethash subject facts-hash)))
        (puthash subject (cons fact existing-facts) facts-hash)))
    facts-hash))

(defun kb-deserialize-fact (data)
  "Deserialize a fact structure."
  (kb-fact-create
   :subject (plist-get data :subject)
   :predicate (plist-get data :predicate)
   :object (plist-get data :object)
   :certainty (plist-get data :certainty)
   :microtheory (plist-get data :microtheory)
   :justification (plist-get data :justification)
   :temporal-info (plist-get data :temporal-info)))

(defun kb-deserialize-rule (data)
  "Deserialize a rule structure."
  (kb-rule-create
   :name (plist-get data :name)
   :premises (plist-get data :premises)
   :conclusion (plist-get data :conclusion)
   :microtheory (plist-get data :microtheory)
   :priority (plist-get data :priority)
   :temporal-p (plist-get data :temporal-p)))



(defun kb-deserialize-default-rule (data)
  "Deserialize a default rule structure."
  (kb-default-rule-create
   :name (plist-get data :name)
   :premises (plist-get data :premises)
   :conclusion (plist-get data :conclusion)
   :exceptions (plist-get data :exceptions)
   :strength (plist-get data :strength)
   :specificity (plist-get data :specificity)
   :microtheory (plist-get data :microtheory)))

(defun kb-deserialize-exception (data)
  "Deserialize an exception structure."
  (kb-exception-create
   :name (plist-get data :name)
   :applies-to (plist-get data :applies-to)
   :conditions (plist-get data :conditions)
   :conclusion (plist-get data :conclusion)
   :priority (plist-get data :priority)
   :microtheory (plist-get data :microtheory)))

(defun kb-restore-tms-facts (facts-data)
  "Restore TMS facts from serialized data."
  (dolist (fact-entry facts-data)
    (let ((key (car fact-entry))
          (data (cdr fact-entry)))
      (puthash key (kb-deserialize-tms-fact-record data) kb-tms-facts))))

(defun kb-deserialize-tms-fact-record (data)
  "Deserialize a TMS fact record."
  (make-kb-fact-record
   :subject (plist-get data :subject)
   :predicate (plist-get data :predicate)
   :object (plist-get data :object)
   :microtheory (plist-get data :microtheory)
   :justifications (mapcar #'kb-deserialize-tms-justification 
                          (plist-get data :justifications))
   :dependents nil  ; Will be rebuilt after all facts are loaded
   :belief-status (plist-get data :belief-status)))

(defun kb-deserialize-tms-justification (data)
  "Deserialize a TMS justification."
  (make-kb-justification
   :fact nil  ; Will be set by caller
   :premises (plist-get data :premises)
   :rule (plist-get data :rule)
   :support-type (plist-get data :support-type)
   :timestamp (plist-get data :timestamp)
   :active-p (plist-get data :active-p)))

(defun kb-restore-tms-justifications (just-data)
  "Restore TMS justifications from serialized data."
  (dolist (just-entry just-data)
    (let ((key (car just-entry))
          (data (cdr just-entry)))
      (puthash key (kb-deserialize-tms-justification data) kb-tms-justifications))))

(defun kb-persistence--rebuild-tms-dependencies ()
  "Reconnect restored TMS justifications and premise dependent links."
  (maphash
   (lambda (_key fact-record)
     (setf (kb-fact-record-dependents fact-record) nil)
     (dolist (justification (kb-fact-record-justifications fact-record))
       (setf (kb-justification-fact justification) fact-record)))
   kb-tms-facts)
  (maphash
   (lambda (_key fact-record)
     (dolist (justification (kb-fact-record-justifications fact-record))
       (dolist (premise (kb-justification-premises justification))
         (when premise
           (let ((premise-record
                  (gethash (kb-tms-fact-key (nth 0 premise)
                                            (nth 1 premise)
                                            (nth 2 premise))
                           kb-tms-facts)))
             (when premise-record
               (push fact-record
                     (kb-fact-record-dependents premise-record))))))))
   kb-tms-facts))

(defun kb-alist-to-hash-table (alist)
  "Convert alist to hash table for deserialization."
  (let ((hash-table (make-hash-table :test 'equal)))
    (dolist (entry alist)
      (puthash (car entry) (cdr entry) hash-table))
    hash-table))

;;; Data merging

(defun kb-merge-data (data)
  "Replace current KB state with DATA for the merge-load API."
  (kb-restore-all-data data)
  (message "Data loaded with replacement semantics; merge is not implemented"))

;;; Incremental save/load

(defvar kb-persistence-changed-items (make-hash-table :test 'equal)
  "Hash table tracking changed items for incremental saves.")

(defun kb-mark-changed (type id)
  "Mark an item as changed for incremental saves."
  (puthash (cons type id) t kb-persistence-changed-items))

(defun kb-incremental-save (filename)
  "Save a complete snapshot marked as incremental to FILENAME."
  (interactive "FSave incremental KB to: ")
  (kb-persist-save filename t))

;;; Validation

(defun kb-validate-persistence-data (data)
  "Validate the required sections and types in persistence DATA."
  (unless (listp data)
    (signal 'kb-validation-error '("KB file must contain a property list")))
  (let ((required-sections
         '((:version . stringp)
           (:timestamp . consp)
           (:microtheories . listp)
           (:current-mt . symbolp)
           (:events . listp)
           (:processes . listp)
           (:event-relations . listp)
           (:event-counters . listp)
           (:default-rules . listp)
           (:exceptions . listp))))
    (dolist (section required-sections)
      (let ((key (car section))
            (predicate (cdr section)))
        (unless (plist-member data key)
          (signal 'kb-validation-error
                  (list "Missing required KB file section" key)))
        (let ((value (plist-get data key)))
          (unless (or (and (eq key :event-relations)
                           (hash-table-p value))
                      (funcall predicate value))
            (signal 'kb-validation-error
                    (list "Invalid KB file section type" key value)))))))
  (unless (string= (plist-get data :version) kb-persistence-file-version)
    (warn "KB file version mismatch: expected %s, got %s"
          kb-persistence-file-version (plist-get data :version)))
  (dolist (entry (plist-get data :microtheories))
    (unless (and (consp entry) (symbolp (car entry)) (listp (cdr entry)))
      (signal 'kb-validation-error
              (list "Invalid serialized microtheory entry" entry))))
  (unless (assq (plist-get data :current-mt)
                (plist-get data :microtheories))
    (signal 'kb-validation-error
            (list "Current microtheory is not present in KB file"
                  (plist-get data :current-mt))))
  (dolist (key '(:justifications :defeated-justifications
                 :tms-facts :tms-justifications :rdf-namespaces))
    (when (and (plist-member data key)
               (not (listp (plist-get data key))))
      (signal 'kb-validation-error
              (list "Invalid KB file section type" key (plist-get data key)))))
  t)

(defun kb-validate-consistency ()
  "Validate consistency of loaded KB data."
  (let ((errors nil))
    
    ;; Check microtheory references
    (maphash (lambda (name mt)
               (let ((parents (kb-microtheory-parent-mts mt)))
                 (dolist (parent parents)
                   (when (and parent (not (kb-get-microtheory parent)))
                     (push (format "Microtheory %s references non-existent parent %s" 
                                 name parent) errors)))))
             kb-microtheories)
    
    ;; Check fact microtheory references
    (maphash (lambda (name mt)
               (let ((facts-ht (kb-microtheory-facts mt)))
                 (maphash (lambda (subject fact-list)
                            (dolist (fact fact-list)
                              (unless (kb-get-microtheory (kb-fact-microtheory fact))
                                (push (format "Fact references non-existent microtheory %s" 
                                            (kb-fact-microtheory fact)) errors))))
                          facts-ht)))
             kb-microtheories)
    
    ;; Check TMS consistency
    (when (and (boundp 'kb-tms-facts) (fboundp 'kb-tms-fact-key))
      (maphash (lambda (key fact-record)
                 (dolist (just (kb-fact-record-justifications fact-record))
                   (dolist (premise (kb-justification-premises just))
                     (when premise
                       (let ((premise-key
                              (kb-tms-fact-key (nth 0 premise)
                                               (nth 1 premise)
                                               (nth 2 premise))))
                         (unless (gethash premise-key kb-tms-facts)
                           (push (format "TMS justification references non-existent fact %s"
                                         premise-key)
                                 errors)))))))
               kb-tms-facts))
    
    (if errors
        (progn
          (message "KB consistency validation found %d errors:" (length errors))
          (dolist (error errors)
            (message "  %s" error))
          nil)
      (message "KB consistency validation passed")
      t)))

;;; Backup management

(defun kb-persistence--backup-files (filename)
  "Return actual backups of FILENAME, newest first."
  (let* ((target-file (expand-file-name filename))
         (directory (file-name-directory target-file))
         (base-name (file-name-nondirectory target-file))
         (pattern (concat "\\`" (regexp-quote base-name)
                          "\\.backup\\..+\\'")))
    (when (file-directory-p directory)
      (sort (directory-files directory t pattern t)
            (lambda (first second)
              (let ((first-time (file-attribute-modification-time
                                 (file-attributes first)))
                    (second-time (file-attribute-modification-time
                                  (file-attributes second))))
                (if (equal first-time second-time)
                    (string> first second)
                  (time-less-p second-time first-time))))))))

(defun kb-create-backup (filename)
  "Create a collision-free timestamped sibling backup of FILENAME."
  (when (file-exists-p filename)
    (let* ((target-file (expand-file-name filename))
           (prefix (concat target-file ".backup."
                           (format-time-string "%Y%m%d-%H%M%S"
                                               (current-time))
                           "."))
           (backup-name (make-temp-file prefix)))
      (condition-case err
          (progn
            (copy-file target-file backup-name t)
            (kb-cleanup-old-backups target-file)
            backup-name)
        (error
         (ignore-errors (delete-file backup-name))
         (signal (car err) (cdr err)))))))

(defun kb-cleanup-old-backups (filename)
  "Remove old backup files, keeping only the most recent ones."
  (dolist (backup (nthcdr kb-persistence-backup-count
                          (kb-persistence--backup-files filename)))
    (delete-file backup)))

;;; High-level API

;;;###autoload
(defun kb-save-to-file (filename)
  "Interactive command to save KB to file."
  (interactive "FSave KB to: ")
  (kb-persist-save filename))

;;;###autoload
(defun kb-load-from-file (filename)
  "Interactive command to load KB from file."
  (interactive "fLoad KB from: ")
  (kb-persist-load filename))

;;;###autoload
(defun kb-persist-backup ()
  "Create a backup of the current KB state."
  (interactive)
  (let ((backup-file (format "kb-backup-%s.el"
                            (format-time-string "%Y%m%d-%H%M%S"))))
    (kb-persist-save backup-file)
    (message "KB backed up to %s" backup-file)))

;;;###autoload
(defun kb-auto-save-enable (interval filename)
  "Enable automatic saving every INTERVAL seconds to FILENAME."
  (interactive "nAuto-save interval (seconds): \nFAuto-save file: ")
  (unless (and (numberp interval) (> interval 0))
    (signal 'kb-validation-error '("Auto-save interval must be positive")))
  (unless (and (stringp filename) (not (string= filename "")))
    (signal 'kb-validation-error
            '("Auto-save filename must be a non-empty string")))
  (when kb-auto-save-timer
    (cancel-timer kb-auto-save-timer))
  (setq kb-auto-save-timer
        (run-at-time interval interval #'kb-persist-save filename t)))

;;;###autoload
(defun kb-auto-save-disable ()
  "Disable automatic saving and cancel its pending timer."
  (interactive)
  (when kb-auto-save-timer
    (cancel-timer kb-auto-save-timer))
  (setq kb-auto-save-timer nil))

;;; Integration hooks

(defun kb-persistence-fact-added-hook (fact)
  "Hook called when a fact is added."
  (kb-mark-changed 'fact (kb-fact-signature fact)))

(defun kb-persistence-rule-added-hook (rule)
  "Hook called when a rule is added."
  (kb-mark-changed 'rule (kb-rule-name rule)))

(defun kb-persistence-microtheory-changed-hook (mt-name)
  "Hook called when a microtheory is changed."
  (kb-mark-changed 'microtheory mt-name))

;;; Utility functions

(defun kb-fact-signature (fact)
  "Generate a unique signature for a fact."
  (list (kb-fact-subject fact)
        (kb-fact-predicate fact)
        (kb-fact-object fact)
        (kb-fact-microtheory fact)))

(defun kb-persistence-status ()
  "Display persistence system status."
  (interactive)
  (message "KB Persistence v%s | Last full save: %s | Changed items: %d"
           kb-persistence-file-version
           (if kb-persistence-last-full-save
               (format-time-string "%Y-%m-%d %H:%M:%S" kb-persistence-last-full-save)
             "Never")
           (hash-table-count kb-persistence-changed-items)))

(provide 'kb-persistence)
;;; kb-persistence.el ends here
