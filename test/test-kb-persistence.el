;;; test-kb-persistence.el --- Tests for KB Persistence System
;; -*- lexical-binding: t; -*-

;; Author: AI Assistant
;; Keywords: ai, knowledge base, persistence, testing
;; Version: 1.0

;;; Commentary:

;; Test suite for the KB persistence system

;;; Code:

  (require 'ert)
  (require 'cl-lib)
  (require 'kb-advanced-system)
  (require 'kb-persistence)

(defun test-setup-kb ()
  "Setup a test knowledge base."
  ;; Clean up first
  (setq kb-microtheories (make-hash-table :test 'equal))
  (setq kb-events (make-hash-table :test 'equal))
  (setq kb-processes (make-hash-table :test 'equal))
  (setq kb-default-rules nil)
  (setq kb-exceptions nil)
  (setq kb-current-mt 'BaseMt)
  
  (kb-init)
  
  ;; Add some basic facts
  (kb-assert 'Socrates 'is-a 'human 0.9)
  (kb-assert 'human 'is-a 'mammal 1.0)
  (kb-assert 'mammal 'is-a 'animal 1.0)
  
  ;; Skip temporal facts due to validation issue
  ;; (kb-assert-temporal 'John 'location 'office "2025-01-01" "2025-01-02" 0.8)
  
  ;; Add a rule
  (kb-add-rule 'mortality-rule 
               '((human is-a ?x)) 
               '(?x is-a mortal)
               0.9)
  
  ;; Add default rule
  (kb-add-default 'birds-fly
                  '((?x is-a bird))
                  '(?x can-fly t)
                  nil 0.7)
  
  ;; Add exception
  (kb-add-exception 'penguin-exception
                    'birds-fly
                    '((?x is-a penguin))
                    '(?x can-fly nil)
                    0.8)
  
  ;; Create an event
  (kb-create-event 'walking
                   :participants '(John)
                   :location 'park
                   :start-time "2025-01-01T10:00:00")
  
  ;; Create another microtheory
  (kb-create-microtheory 'TestMt '(BaseMt))
  (in-microtheory TestMt
    (kb-assert 'Tweety 'is-a 'bird 1.0)
    (kb-assert 'Tweety 'color 'yellow 1.0)))

(ert-deftest test-basic-save-load ()
  "Test basic save and load functionality."
  (test-setup-kb)
  
  (let ((test-file "/tmp/test-kb.el"))
    ;; Save the KB
    (kb-save test-file)
    (should (file-exists-p test-file))
    
    ;; Clear the KB
    (setq kb-microtheories (make-hash-table :test 'equal))
    (setq kb-events (make-hash-table :test 'equal))
    (setq kb-processes (make-hash-table :test 'equal))
    (setq kb-default-rules nil)
    (setq kb-exceptions nil)
    
    ;; Load it back
    (kb-load test-file)
    
    ;; Check that data was restored
    (should (kb-get-microtheory 'BaseMt))
    (should (kb-get-microtheory 'CommonSenseMt))
    (should (kb-get-microtheory 'TestMt))
    
    ;; Check facts were restored
    (let ((facts (kb-query 'Socrates 'is-a)))
      (should facts)
      (should (member 'human facts)))
    
    ;; Check default rules were restored
    (should kb-default-rules)
    (should (cl-find 'birds-fly kb-default-rules :key #'kb-default-rule-name))
    
    ;; Clean up
    (delete-file test-file)))

(ert-deftest test-incremental-save ()
  "Test incremental save functionality."
  (test-setup-kb)
  
  (let ((test-file "/tmp/test-kb-inc.el"))
    ;; Make an incremental save
    (kb-incremental-save test-file)
    (should (file-exists-p test-file))
    
    ;; Clean up
    (delete-file test-file)))

(ert-deftest test-backup-functionality ()
  "Test backup creation."
  (test-setup-kb)
  
  (let ((original-dir default-directory))
    (unwind-protect
        (progn
          (cd "/tmp")
          (kb-backup)
          ;; Check that a backup file was created
          (let ((backup-files (directory-files "." nil "kb-backup-.*\\.el$")))
            (should backup-files)
            ;; Clean up backup files
            (dolist (file backup-files)
              (delete-file file))))
      (cd original-dir))))

(ert-deftest test-validation ()
  "Test KB validation."
  (test-setup-kb)
  
  ;; Validation should pass for a properly set up KB
  (should (kb-validate-consistency)))

(ert-deftest test-auto-save ()
  "Test auto-save functionality."
  (test-setup-kb)
  
  (let ((test-file "/tmp/test-kb-auto.el"))
    ;; Enable auto-save
    (kb-auto-save-enable 1 test-file)
    
    ;; Wait a bit for auto-save to trigger
    (sleep-for 1.1)
    
    ;; Disable auto-save
    (kb-auto-save-disable)
    
    ;; Check if file was created
    (should (file-exists-p test-file))
    (when (file-exists-p test-file)
      (delete-file test-file))))

(defmacro test-persistence-with-temp-directory (directory &rest body)
  "Run BODY with DIRECTORY bound to a temporary directory."
  `(let ((,directory (file-name-as-directory
                      (make-temp-file "kb-persistence-test-" t))))
     (unwind-protect
         (progn ,@body)
       (when (file-directory-p ,directory)
         (delete-directory ,directory t)))))

(defun test-persistence-file-contents (filename)
  "Return the contents of FILENAME as a string."
  (with-temp-buffer
    (insert-file-contents filename)
    (buffer-string)))

(ert-deftest test-direct-incremental-save-creates-loadable-file ()
  "Direct incremental saves delegate to the persistence implementation."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "incremental.el" directory)))
      (kb-incremental-save test-file)
      (should (file-exists-p test-file))
      (kb-load test-file)
      (should (member 'human (kb-query 'Socrates 'is-a 'CommonSenseMt))))))

(ert-deftest test-auto-save-completes-without-recursion ()
  "Auto-save writes its target file without recursive API calls."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "auto-save.el" directory)))
      (unwind-protect
          (progn
            (kb-auto-save-enable 0.02 test-file)
            (let ((deadline (+ (float-time) 1.0)))
              (while (and (not (file-exists-p test-file))
                          (< (float-time) deadline))
                (sleep-for 0.02)))
            (should (file-exists-p test-file)))
        (kb-auto-save-disable)))))

(ert-deftest test-auto-save-cancellation-prevents-save ()
  "Disabling auto-save cancels the pending timer."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "cancelled-auto-save.el" directory)))
      (kb-auto-save-enable 0.05 test-file)
      (kb-auto-save-disable)
      (should-not kb-auto-save-timer)
      (sleep-for 0.12)
      (should-not (file-exists-p test-file)))))

(ert-deftest test-backup-creation-in-relative-directory ()
  "Backup creation supports relative filenames in the current directory."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((default-directory directory))
      (kb-backup)
      (should (directory-files directory nil "^kb-backup-.*\\.el$")))))

(ert-deftest test-save-load-with-undefined-optional-state ()
  "Save and load do not require optional justification or TMS variables."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "optional-state.el" directory))
          (optional-symbols '(kb-justifications kb-defeated-justifications
                              kb-tms-facts kb-tms-justifications kb-tms-next-id))
          (bindings nil))
      (dolist (symbol optional-symbols)
        (when (boundp symbol)
          (push (cons symbol (symbol-value symbol)) bindings)))
      (unwind-protect
          (progn
            (dolist (symbol optional-symbols)
              (when (boundp symbol)
                (makunbound symbol)))
            (kb-save test-file)
            (should (file-exists-p test-file))
            (kb-load test-file)
            (should-not (boundp 'kb-tms-facts))
            (should-not (boundp 'kb-justifications))
            (should (member 'human
                            (kb-query 'Socrates 'is-a 'CommonSenseMt))))
        (dolist (symbol optional-symbols)
          (if (assoc symbol bindings)
              (set symbol (cdr (assoc symbol bindings)))
            (when (boundp symbol)
              (makunbound symbol))))))))

(ert-deftest test-restored-direct-and-inherited-queries ()
  "Round-tripped facts retain direct and inherited query behavior."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "queries.el" directory)))
      (kb-create-microtheory 'PersistenceParentMt nil 7 'override)
      (kb-create-microtheory 'PersistenceChildMt '(PersistenceParentMt) 9 'merge)
      (kb-assert 'parent-subject 'status 'inherited-value
                 1.0 nil 'PersistenceParentMt)
      (kb-assert 'child-subject 'status 'direct-value
                 1.0 nil 'PersistenceChildMt)
      (kb-save test-file)
      (should (file-exists-p test-file))
      (setq kb-microtheories (make-hash-table :test 'equal))
      (kb-load test-file)
      (should (equal '(direct-value)
                     (kb-query 'child-subject 'status 'PersistenceChildMt)))
      (should (member 'inherited-value
                      (kb-query 'parent-subject 'status 'PersistenceChildMt))))))

(ert-deftest test-restored-local-facts-and-microtheory-metadata ()
  "Round trips preserve local-fact indexes and inheritance metadata."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "metadata.el" directory)))
      (kb-create-microtheory 'PersistenceLocalParentMt nil 7 'strict)
      (kb-create-microtheory 'PersistenceLocalChildMt
                             '(PersistenceLocalParentMt) 9 'merge)
      (let ((kb-current-mt 'PersistenceLocalParentMt))
        (kb-add-fact 'private-subject 'visibility 'secret 1.0 nil t)
        (kb-add-fact 'public-subject 'visibility 'shared))
      (kb-save test-file)
      (should (file-exists-p test-file))
      (setq kb-microtheories (make-hash-table :test 'equal))
      (kb-load test-file)
      (let* ((mt (kb-get-microtheory 'PersistenceLocalParentMt))
             (local-facts (kb-microtheory-local-facts mt)))
        (should (= 7 (kb-microtheory-priority mt)))
        (should (eq 'strict (kb-microtheory-inheritance-mode mt)))
        (should (hash-table-p local-facts))
        (should (gethash '(private-subject visibility secret) local-facts)))
      (should-not (kb-query 'private-subject 'visibility
                            'PersistenceLocalChildMt))
      (should (member 'shared
                      (kb-query 'public-subject 'visibility
                                'PersistenceLocalChildMt))))))

(ert-deftest test-save-preserves-previous-file-on-serialization-failure ()
  "Failed serialization leaves the previous file untouched and creates no artifacts."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "atomic.el" directory)))
      (with-temp-file test-file
        (insert "previous-valid-kb"))
      (cl-letf (((symbol-function 'kb-serialize-all-data)
                 (lambda (&rest _ignored)
                   (error "Forced serialization failure"))))
        (should-not (kb-persist-save test-file)))
      (should (equal "previous-valid-kb"
                     (test-persistence-file-contents test-file)))
      (should-not (directory-files directory nil "\\.tmp-"))
      (should-not (directory-files directory nil "\\.backup\\.")))))

(ert-deftest test-save-preserves-previous-file-on-rename-failure ()
  "Failed atomic replacement preserves the old file and removes temporary files."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "atomic-rename.el" directory)))
      (with-temp-file test-file
        (insert "previous-valid-kb"))
      (cl-letf (((symbol-function 'kb-serialize-all-data)
                 (lambda (&rest _ignored)
                   (list :version kb-persistence-file-version
                         :timestamp (current-time))))
                ((symbol-function 'rename-file)
                 (lambda (&rest _ignored)
                   (signal 'file-error '("Forced rename failure")))))
        (should-not (kb-persist-save test-file)))
      (should (equal "previous-valid-kb"
                     (test-persistence-file-contents test-file)))
      (should-not (directory-files directory nil "\\.tmp-")))))

(defun test-persistence-write-data (filename data)
  "Write DATA to FILENAME in the persistence format."
  (with-temp-file filename
    (let ((print-circle t)
          (print-readably t))
      (prin1 data (current-buffer)))))

(ert-deftest test-malformed-load-restores-live-state ()
  "Malformed restore data cannot erase the live knowledge base."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "malformed.el" directory)))
      (kb-assert 'live-subject 'status 'live-value 1.0 nil 'CommonSenseMt)
      (let ((original-microtheories kb-microtheories)
            (original-events kb-events)
            (original-current-mt kb-current-mt))
        (test-persistence-write-data
         test-file
         (list :version kb-persistence-file-version
               :timestamp (current-time)
               :microtheories
               (list (cons 'BrokenMt (list :facts 42)))
               :current-mt 'BrokenMt
               :events nil
               :processes nil
               :event-relations nil
               :event-counters nil
               :default-rules nil
               :exceptions nil))
        (should-not (kb-persist-load test-file))
        (should (eq original-microtheories kb-microtheories))
        (should (eq original-events kb-events))
        (should (eq original-current-mt kb-current-mt))
        (should (equal '(live-value)
                       (kb-query 'live-subject 'status 'CommonSenseMt)))))))

(ert-deftest test-load-rejects-missing-parent-and-restores-state ()
  "A nil consistency result fails the load and restores live state."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "missing-parent.el" directory))
          (original-microtheories kb-microtheories))
      (kb-assert 'live-subject 'status 'live-value 1.0 nil 'CommonSenseMt)
      (test-persistence-write-data
       test-file
       (list :version kb-persistence-file-version
             :timestamp (current-time)
             :microtheories
             (list (cons 'ChildMt
                         (list :name 'ChildMt
                               :parent-mts '(MissingMt)
                               :facts nil
                               :rules nil)))
             :current-mt 'ChildMt
             :events nil
             :processes nil
             :event-relations nil
             :event-counters nil
             :default-rules nil
             :exceptions nil))
      (should-not (kb-persist-load test-file))
      (should (eq original-microtheories kb-microtheories))
      (should (equal '(live-value)
                     (kb-query 'live-subject 'status 'CommonSenseMt))))))

(ert-deftest test-temp-microtheory-save-load-round-trip ()
  "Temporary microtheories with nil local-facts survive persistence."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let* ((test-file (expand-file-name "temp-mt.el" directory))
           (temp-mt (kb-create-temp-microtheory 'CommonSenseMt))
           (temp-name (kb-microtheory-name temp-mt)))
      (should-not (kb-microtheory-local-facts temp-mt))
      (let ((kb-current-mt temp-name))
        (kb-add-fact 'temp-subject 'status 'temp-value))
      (kb-save test-file)
      (should (file-exists-p test-file))
      (setq kb-microtheories (make-hash-table :test 'equal))
      (kb-load test-file)
      (let ((restored (kb-get-microtheory temp-name)))
        (should restored)
        (should (kb-microtheory-temp-p restored))
        (should (hash-table-p (kb-microtheory-local-facts restored))))
      (should (equal '(temp-value)
                     (kb-query 'temp-subject 'status temp-name))))))

(ert-deftest test-backups-are-unique-with-fixed-time ()
  "Repeated saves create distinct backups even with a fixed clock."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "state.el" directory))
          (kb-persistence-backup-count 10))
      (cl-letf (((symbol-function 'current-time)
                 (lambda () '(26000 0))))
        (dotimes (_ 3)
          (should (kb-persist-save test-file))))
      (let ((backups (directory-files
                      directory nil "^state\\.el\\.backup\\.")))
        (should (= 2 (length backups)))
        (should (= 2 (length (delete-dups (copy-sequence backups)))))))))

(ert-deftest test-recovery-loads-real-timestamped-backup ()
  "Recovery finds and loads the timestamped backups created by saves."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "recovery.el" directory)))
      (kb-persist-save test-file)
      (kb-assert 'Socrates 'is-a 'alien 1.0 nil 'CommonSenseMt)
      (kb-persist-save test-file)
      (should (kb-recovery-restore-backup test-file))
      (let ((objects (kb-query 'Socrates 'is-a 'CommonSenseMt)))
        (should (member 'human objects))
        (should-not (member 'alien objects))))))

(ert-deftest test-save-syncs-parent-directory ()
  "Successful replacement syncs the parent directory when sync is available."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "sync.el" directory))
          (calls nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (program)
                   (and (string= program "sync") "/usr/bin/sync")))
                ((symbol-function 'call-process)
                 (lambda (program &rest arguments)
                   (push (cons program arguments) calls)
                   0)))
        (should (kb-persist-save test-file)))
      (should (= 1 (length calls)))
      (should (equal (list "/usr/bin/sync" nil nil nil
                           "-d" "--" directory)
                     (car calls))))))

(ert-deftest test-save-reports-directory-sync-failure-after-replacement ()
  "Sync failure reports the committed replacement and retains its contents."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "sync-failure.el" directory))
          (kb-persistence-last-full-save nil)
          (messages nil))
      (with-temp-file test-file
        (insert "previous-valid-kb"))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (program)
                   (and (string= program "sync") "/usr/bin/sync")))
                ((symbol-function 'call-process)
                 (lambda (&rest _ignored) 1))
                ((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (push (apply #'format format-string arguments) messages)
                   nil)))
        (should-not (kb-persist-save test-file)))
      (should (cl-find-if
               (lambda (text)
                 (string-match-p
                  "KB replacement succeeded.*directory sync failed" text))
               messages))
      (should-not (cl-find-if
                   (lambda (text)
                     (string-match-p "Failed to write KB atomically" text))
                   messages))
      (should kb-persistence-last-full-save)
      (let ((saved-data
             (with-temp-buffer
               (insert-file-contents test-file)
               (read (current-buffer)))))
        (should (kb-validate-persistence-data saved-data))
        (should (eq 'CommonSenseMt (plist-get saved-data :current-mt)))
        (should (assq 'CommonSenseMt
                      (plist-get saved-data :microtheories)))))))

(ert-deftest test-header-only-load-is-rejected-and-restores-live-state ()
  "A version and timestamp alone cannot replace a live knowledge base."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "header-only.el" directory))
          (original-microtheories kb-microtheories))
      (kb-assert 'live-subject 'status 'live-value 1.0 nil 'CommonSenseMt)
      (test-persistence-write-data
       test-file
       (list :version kb-persistence-file-version
             :timestamp (current-time)))
      (should-not (kb-persist-load test-file))
      (should (eq original-microtheories kb-microtheories))
      (should (equal '(live-value)
                     (kb-query 'live-subject 'status 'CommonSenseMt))))))

(ert-deftest test-persistence-validation-requires-core-section-types ()
  "Required top-level persistence sections must have their serialized types."
  (let ((data (list :version kb-persistence-file-version
                    :timestamp (current-time)
                    :microtheories
                    (list (cons 'BaseMt (list :name 'BaseMt :facts nil :rules nil)))
                    :current-mt 'BaseMt
                    :events nil
                    :processes nil
                    :event-relations nil
                    :event-counters nil
                    :default-rules nil
                    :exceptions nil)))
    (should (kb-validate-persistence-data data))
    (plist-put data :events 42)
    (should-error (kb-validate-persistence-data data)
                  :type 'kb-validation-error)))

(ert-deftest test-persistence-validation-requires-existing-current-microtheory ()
  "The serialized current microtheory must occur in the microtheory alist."
  (should-error
   (kb-validate-persistence-data
    (list :version kb-persistence-file-version
          :timestamp (current-time)
          :microtheories
          (list (cons 'BaseMt (list :name 'BaseMt :facts nil :rules nil)))
          :current-mt 'MissingMt
          :events nil
          :processes nil
          :event-relations nil
          :event-counters nil
          :default-rules nil
          :exceptions nil))
   :type 'kb-validation-error))

(ert-deftest test-enabled-cache-and-debug-settings-round-trip ()
  "Enabled cache settings and debug mode survive save and load."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "enabled-settings.el" directory)))
      (unwind-protect
          (progn
            (setq kb-cache-enabled t
                  kb-cache-max-size 42
                  kb-cache-default-ttl 17
                  kb-debug-enabled t)
            (kb-save test-file)
            (setq kb-cache-enabled nil
                  kb-cache-max-size 999
                  kb-cache-default-ttl 888
                  kb-debug-enabled nil)
            (should (kb-load test-file))
            (should kb-cache-enabled)
            (should (= 42 kb-cache-max-size))
            (should (= 17 kb-cache-default-ttl))
            (should kb-debug-enabled))
        (kb-cache-disable)
        (setq kb-debug-enabled nil)))))

(ert-deftest test-disabled-cache-and-debug-settings-round-trip ()
  "Saved nil cache and debug settings explicitly disable live settings."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "disabled-settings.el" directory)))
      (unwind-protect
          (progn
            (setq kb-cache-enabled nil
                  kb-debug-enabled nil)
            (kb-save test-file)
            (setq kb-cache-enabled t
                  kb-debug-enabled t)
            (should (kb-load test-file))
            (should-not kb-cache-enabled)
            (should-not kb-debug-enabled))
        (kb-cache-disable)
        (setq kb-debug-enabled nil)))))

(ert-deftest test-load-clears-warm-cache-before-restored-queries ()
  "A warm pre-load cache cannot return answers absent from the snapshot."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "warm-cache.el" directory)))
      (unwind-protect
          (progn
            (kb-cache-enable)
            (kb-cached-query 'Socrates 'is-a 'CommonSenseMt)
            (kb-save test-file)
            (kb-cache-clear)
            (kb-assert 'Socrates 'is-a 'alien 1.0 nil 'CommonSenseMt)
            (let ((pre-load-objects
                   (mapcar #'kb-fact-object
                           (kb-cached-query 'Socrates 'is-a 'CommonSenseMt))))
              (should (member 'alien pre-load-objects)))
            (should (kb-load test-file))
            (should (zerop (hash-table-count kb-cache-table)))
            (let ((post-load-objects
                   (mapcar #'kb-fact-object
                           (kb-cached-query 'Socrates 'is-a 'CommonSenseMt))))
              (should (member 'human post-load-objects))
              (should-not (member 'alien post-load-objects))))
        (kb-cache-disable)
        (setq kb-debug-enabled nil)))))

(ert-deftest test-tms-premise-retraction-after-save-load ()
  "Reloaded dependency links propagate premise retraction to dependents."
  (test-setup-kb)
  (test-persistence-with-temp-directory directory
    (let ((test-file (expand-file-name "tms-dependencies.el" directory)))
      (unwind-protect
          (progn
            (kb-tms-init)
            (kb-tms-assert-fact 'premise 'status 'supported)
            (kb-tms-assert-fact 'derived 'status 'supported
                                nil '((premise status supported))
                                'derivation-rule 'derived)
            (kb-save test-file)
            (kb-tms-init)
            (should (kb-load test-file))
            (let ((premise-record
                   (gethash (kb-tms-fact-key 'premise 'status 'supported)
                            kb-tms-facts))
                  (derived-record
                   (gethash (kb-tms-fact-key 'derived 'status 'supported)
                            kb-tms-facts)))
              (should premise-record)
              (should derived-record)
              (should (memq derived-record
                            (kb-fact-record-dependents premise-record)))
              (should (kb-tms-is-believed 'derived 'status 'supported))
              (kb-tms-retract-fact 'premise 'status 'supported)
              (should-not (kb-tms-is-believed 'premise 'status 'supported))
              (should-not (kb-tms-is-believed 'derived 'status 'supported))))
        (kb-tms-init)))))

(provide 'test-kb-persistence)
;;; test-kb-persistence.el ends here
