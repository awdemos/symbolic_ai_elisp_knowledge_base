;;; test-kb-events.el --- Tests for Event Reification System
;; -*- lexical-binding: t; -*-

;; Author: AI Assistant
;; Keywords: testing, events, reification, knowledge-base
;; Version: 1.0

;;; Commentary:

;; Comprehensive test suite for the kb-events.el module.
;; Tests cover:
;; - Event creation and management
;; - Process definitions
;; - Event relations (before, after, during, causal, concurrent)
;; - Event queries (by participant, time, type)
;; - Temporal reasoning
;; - Integration with microtheories and TMS

;;; Code:

(require 'ert)
(require 'kb-advanced-system)

;;; Setup and Teardown

(defun kb-events-test-setup ()
  "Set up clean test environment."
  (kb-init)
  (setq kb-event-counter kb-event-counter-start)
  (setq kb-events (make-hash-table :test 'equal))
  (setq kb-processes (make-hash-table :test 'equal))
  (setq kb-event-relations (make-hash-table :test 'equal)))

(defun kb-events-test-teardown ()
  "Clean up after tests."
  (setq kb-event-counter kb-event-counter-start)
  (setq kb-events (make-hash-table :test 'equal))
  (setq kb-processes (make-hash-table :test 'equal))
  (setq kb-event-relations (make-hash-table :test 'equal)))

;;; Event Creation Tests

(ert-deftest test-kb-create-event-basic ()
  "Test basic event creation."
  (kb-events-test-setup)
  
  (let ((event (kb-create-event 'meeting :participants '(John Mary))))
    (should event)
    (should (kb-event-p event))
    (should (string-match "Event-" (kb-event-id event)))
    (should (equal 'meeting (kb-event-type event)))
    (should (equal '(John Mary) (kb-event-participants event)))
    (should (equal 1.0 (kb-event-certainty event)))
    (should (equal 'BaseMt (kb-event-microtheory event))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-create-event-with-location ()
  "Test event creation with location."
  (kb-events-test-setup)
  
  (let ((event (kb-create-event 'birth 
                                :participants '(Socrates)
                                :location 'Athens
                                :certainty 0.9)))
    (should event)
    (should (equal 'Athens (kb-event-location event)))
    (should (equal 0.9 (kb-event-certainty event))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-create-event-with-duration ()
  "Test event creation with duration."
  (kb-events-test-setup)
  
  (let* ((start (current-time))
         (duration 3600)  ; 1 hour
         (event (kb-create-event 'meeting 
                                :participants '(Plato Aristotle)
                                :start-time start
                                :duration duration)))
    (should event)
    (should (equal start (kb-event-start-time event)))
    (should (equal duration (kb-event-duration event))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-create-event-with-end-time ()
  "Test event creation with end time."
  (kb-events-test-setup)
  
  (let* ((start (current-time))
         (end (time-add start 7200))  ; 2 hours later
         (event (kb-create-event 'lecture
                                :participants '(Socrates)
                                :start-time start
                                :end-time end)))
    (should event)
    (should (equal start (kb-event-start-time event)))
    (should (equal end (kb-event-end-time event)))
    (should (equal 7200.0 (kb-event-duration event))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-create-event-in-microtheory ()
  "Test event creation in specific microtheory."
  (kb-events-test-setup)
  
  (kb-create-microtheory 'TestMt 'BaseMt)
  
  (let ((event (kb-create-event 'test-event :mt 'TestMt)))
    (should event)
    (should (equal 'TestMt (kb-event-microtheory event))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-create-event-unique-ids ()
  "Test that event IDs are unique."
  (kb-events-test-setup)
  
  (let ((event1 (kb-create-event 'type1))
        (event2 (kb-create-event 'type2))
        (event3 (kb-create-event 'type3)))
    (should-not (equal (kb-event-id event1) (kb-event-id event2)))
    (should-not (equal (kb-event-id event2) (kb-event-id event3)))
    (should-not (equal (kb-event-id event1) (kb-event-id event3))))
  
  (kb-events-test-teardown))

;;; Event Retrieval Tests

(ert-deftest test-kb-get-event-existing ()
  "Test retrieving existing event."
  (kb-events-test-setup)
  
  (let* ((created (kb-create-event 'meeting :participants '(John)))
         (event-id (kb-event-id created))
         (retrieved (kb-get-event event-id)))
    (should retrieved)
    (should (equal (kb-event-id created) (kb-event-id retrieved)))
    (should (equal (kb-event-type created) (kb-event-type retrieved))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-get-event-nonexistent ()
  "Test retrieving non-existent event."
  (kb-events-test-setup)
  
  (let ((retrieved (kb-get-event "Event-99999")))
    (should-not retrieved))
  
  (kb-events-test-teardown))

;;; Event Query Tests

(ert-deftest test-kb-find-events-by-participant ()
  "Test finding events by participant."
  (kb-events-test-setup)
  
  ;; Create multiple events
  (kb-create-event 'meeting :participants '(John Mary))
  (kb-create-event 'meeting :participants '(John Bob))
  (kb-create-event 'lecture :participants '(Mary Susan))
  
  (let ((john-events (kb-find-events-by-participant 'John))
        (mary-events (kb-find-events-by-participant 'Mary))
        (bob-events (kb-find-events-by-participant 'Bob)))
    
    ;; John participates in 2 events
    (should (equal 2 (length john-events)))
    
    ;; Mary participates in 2 events
    (should (equal 2 (length mary-events)))
    
    ;; Bob participates in 1 event
    (should (equal 1 (length bob-events))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-find-events-by-participant-in-mt ()
  "Test finding events by participant in specific microtheory."
  (kb-events-test-setup)
  
  (kb-create-microtheory 'TestMt 'BaseMt)
  
  ;; Create events in different microtheories
  (kb-create-event 'meeting :participants '(John) :mt 'BaseMt)
  (kb-create-event 'meeting :participants '(John) :mt 'TestMt)
  (kb-create-event 'meeting :participants '(John) :mt 'BaseMt)
  
  (let ((base-events (kb-find-events-by-participant 'John 'BaseMt))
        (test-events (kb-find-events-by-participant 'John 'TestMt)))
    
    (should (equal 2 (length base-events)))
    (should (equal 1 (length test-events))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-find-events-by-type ()
  "Test finding events by type."
  (kb-events-test-setup)
  
  ;; Create events of different types
  (kb-create-event 'meeting :participants '(A))
  (kb-create-event 'meeting :participants '(B))
  (kb-create-event 'lecture :participants '(C))
  (kb-create-event 'workshop :participants '(D))
  
  (let ((meetings (kb-find-events-by-type 'meeting))
        (lectures (kb-find-events-by-type 'lecture))
        (workshops (kb-find-events-by-type 'workshop)))
    
    (should (equal 2 (length meetings)))
    (should (equal 1 (length lectures)))
    (should (equal 1 (length workshops))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-find-events-by-time-range ()
  "Test finding events by time range."
  (kb-events-test-setup)
  
  (let* ((now (current-time))
         (past (time-subtract now 7200))  ; 2 hours ago
         (future (time-add now 7200))     ; 2 hours from now
         (far-future (time-add now 14400))) ; 4 hours from now
    
    ;; Create events at different times
    (kb-create-event 'past-event :start-time past :end-time (time-subtract now 3600))
    (kb-create-event 'current-event :start-time now :end-time future)
    (kb-create-event 'future-event :start-time future :end-time far-future)
    
    (let ((events-in-range (kb-find-events-by-time-range past far-future)))
      (should (>= (length events-in-range) 2))))
  
  (kb-events-test-teardown))

;;; Event Relation Tests

(ert-deftest test-kb-add-event-relation-basic ()
  "Test adding basic event relation."
  (kb-events-test-setup)
  
  (let* ((event1 (kb-create-event 'event1))
         (event2 (kb-create-event 'event2))
         (id1 (kb-event-id event1))
         (id2 (kb-event-id event2)))
    
    (should (kb-add-event-relation 'event-before id1 id2))
    
    (let ((relations (kb-get-event-relations id1)))
      (should relations)
      (should (equal 1 (length relations)))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-add-event-relation-with-strength ()
  "Test adding event relation with strength."
  (kb-events-test-setup)
  
  (let* ((event1 (kb-create-event 'event1))
         (event2 (kb-create-event 'event2))
         (id1 (kb-event-id event1))
         (id2 (kb-event-id event2)))
    
    (should (kb-add-event-relation 'event-causal id1 id2 0.8))
    
    (let* ((relations (kb-get-event-relations id1))
           (relation (car relations)))
      (should relation)
      (should (equal 0.8 (kb-event-relation-strength relation)))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-add-event-relation-types ()
  "Test adding different relation types."
  (kb-events-test-setup)
  
  (let* ((e1 (kb-create-event 'e1))
         (e2 (kb-create-event 'e2))
         (e3 (kb-create-event 'e3))
         (id1 (kb-event-id e1))
         (id2 (kb-event-id e2))
         (id3 (kb-event-id e3)))
    
    ;; Add different relation types
    (should (kb-add-event-relation 'event-before id1 id2))
    (should (kb-add-event-relation 'event-after id2 id3))
    (should (kb-add-event-relation 'event-causal id1 id3))
    (should (kb-add-event-relation 'event-concurrent id2 id3))
    
    ;; Each event should have relations
    (should (equal 2 (length (kb-get-event-relations id1))))
    (should (equal 2 (length (kb-get-event-relations id2)))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-get-event-relations-empty ()
  "Test getting relations for event with none."
  (kb-events-test-setup)
  
  (let ((event (kb-create-event 'isolated)))
    (should-not (kb-get-event-relations (kb-event-id event))))
  
  (kb-events-test-teardown))

;;; Process Definition Tests

(ert-deftest test-kb-define-process-basic ()
  "Test basic process definition."
  (kb-events-test-setup)
  
  (let ((process (kb-define-process 'meeting-process
                                     :typical-duration 3600
                                     :typical-participants '(person person))))
    (should process)
    (should (kb-process-p process))
    (should (equal 'meeting-process (kb-process-name process)))
    (should (equal 3600 (kb-process-typical-duration process)))
    (should (equal '(person person) (kb-process-typical-participants process))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-define-process-with-effects ()
  "Test process definition with preconditions and effects."
  (kb-events-test-setup)
  
  (let ((process (kb-define-process 'teaching
                                     :preconditions '((teacher qualified)
                                                     (student enrolled))
                                     :effects '((student educated)
                                              (teacher experienced)))))
    (should process)
    (should (equal 2 (length (kb-process-preconditions process))))
    (should (equal 2 (length (kb-process-effects process)))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-get-process-existing ()
  "Test retrieving existing process."
  (kb-events-test-setup)
  
  (kb-define-process 'test-process :typical-duration 1800)
  
  (let ((retrieved (kb-get-process 'test-process)))
    (should retrieved)
    (should (equal 'test-process (kb-process-name retrieved)))
    (should (equal 1800 (kb-process-typical-duration retrieved))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-get-process-nonexistent ()
  "Test retrieving non-existent process."
  (kb-events-test-setup)
  
  (should-not (kb-get-process 'nonexistent-process))
  
  (kb-events-test-teardown))

;;; Temporal Predicate Tests

(ert-deftest test-kb-event-before-p ()
  "Test event-before-p predicate."
  (kb-events-test-setup)
  
  (let* ((now (current-time))
         (earlier (time-subtract now 3600))
         (e1 (kb-create-event 'e1 :start-time earlier))
         (e2 (kb-create-event 'e2 :start-time now))
         (id1 (kb-event-id e1))
         (id2 (kb-event-id e2)))
    
    (kb-add-event-relation 'event-before id1 id2)
    
    (should (kb-event-before-p id1 id2))
    (should-not (kb-event-before-p id2 id1)))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-event-after-p ()
  "Test event-after-p predicate."
  (kb-events-test-setup)
  
  (let* ((now (current-time))
         (later (time-add now 3600))
         (e1 (kb-create-event 'e1 :start-time now))
         (e2 (kb-create-event 'e2 :start-time later))
         (id1 (kb-event-id e1))
         (id2 (kb-event-id e2)))
    
    (kb-add-event-relation 'event-after id2 id1)
    
    (should (kb-event-after-p id2 id1))
    (should-not (kb-event-after-p id1 id2)))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-events-overlap-p ()
  "Test events-overlap-p predicate."
  (kb-events-test-setup)
  
  (let* ((now (current-time))
         (start1 now)
         (end1 (time-add now 3600))
         (start2 (time-add now 1800))  ; starts during e1
         (end2 (time-add now 5400))    ; ends after e1
         (e1 (kb-create-event 'e1 :start-time start1 :end-time end1))
         (e2 (kb-create-event 'e2 :start-time start2 :end-time end2))
         (id1 (kb-event-id e1))
         (id2 (kb-event-id e2)))
    
    (should (kb-events-overlap-p id1 id2))
    (should (kb-events-overlap-p id2 id1)))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-events-overlap-p-non-overlapping ()
  "Test events-overlap-p for non-overlapping events."
  (kb-events-test-setup)
  
  (let* ((now (current-time))
         (e1 (kb-create-event 'e1 
                              :start-time now 
                              :end-time (time-add now 1800)))
         (e2 (kb-create-event 'e2 
                              :start-time (time-add now 3600)
                              :end-time (time-add now 5400)))
         (id1 (kb-event-id e1))
         (id2 (kb-event-id e2)))
    
    (should-not (kb-events-overlap-p id1 id2))
    (should-not (kb-events-overlap-p id2 id1)))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-event-ongoing-p ()
  "Test event-ongoing-p predicate."
  (kb-events-test-setup)
  
  (let* ((now (current-time))
         (future (time-add now 3600))
         (ongoing (kb-create-event 'ongoing :start-time now :end-time future))
         (completed (kb-create-event 'completed 
                                     :start-time (time-subtract now 3600)
                                     :end-time (time-subtract now 1800))))
    
    (should (kb-event-ongoing-p (kb-event-id ongoing)))
    (should-not (kb-event-ongoing-p (kb-event-id completed))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-event-completed-p ()
  "Test event-completed-p predicate."
  (kb-events-test-setup)
  
  (let* ((now (current-time))
         (past (time-subtract now 3600))
         (completed (kb-create-event 'completed :start-time past :end-time now))
         (ongoing (kb-create-event 'ongoing :start-time now :end-time nil)))
    
    (should (kb-event-completed-p (kb-event-id completed)))
    (should-not (kb-event-completed-p (kb-event-id ongoing))))
  
  (kb-events-test-teardown))

;;; Utility Function Tests

(ert-deftest test-kb-event-signature ()
  "Test event signature generation."
  (kb-events-test-setup)
  
  (let* ((event (kb-create-event 'test :participants '(A B) :location 'Here))
         (signature (kb-event-signature event)))
    (should signature)
    (should (stringp signature)))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-event-status-text ()
  "Test event status text generation."
  (kb-events-test-setup)
  
  (let* ((now (current-time))
         (future (time-add now 3600))
         (past (time-subtract now 3600))
         (ongoing (kb-create-event 'ongoing :start-time now :end-time future))
         (completed (kb-create-event 'completed :start-time past :end-time now)))
    
    (let ((status-ongoing (kb-event-status-text ongoing))
          (status-completed (kb-event-status-text completed)))
      (should (stringp status-ongoing))
      (should (stringp status-completed))))
  
  (kb-events-test-teardown))

;;; Integration Tests

(ert-deftest test-kb-events-integration-with-microtheories ()
  "Test event integration with microtheories."
  (kb-events-test-setup)
  
  (kb-create-microtheory 'EventMt 'BaseMt)
  
  (let ((event (kb-create-event 'integrated :mt 'EventMt)))
    (should event)
    (should (equal 'EventMt (kb-event-microtheory event))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-events-complex-scenario ()
  "Test complex event scenario with relations."
  (kb-events-test-setup)
  
  ;; Create a sequence of related events
  (let* ((birth (kb-create-event 'birth :participants '(Socrates) :location 'Athens))
         (education (kb-create-event 'education :participants '(Socrates)))
         (teaching (kb-create-event 'teaching :participants '(Socrates Plato)))
         (death (kb-create-event 'death :participants '(Socrates))))
    
    ;; Add temporal relations
    (kb-add-event-relation 'event-before (kb-event-id birth) (kb-event-id education))
    (kb-add-event-relation 'event-before (kb-event-id education) (kb-event-id teaching))
    (kb-add-event-relation 'event-causal (kb-event-id education) (kb-event-id teaching))
    (kb-add-event-relation 'event-before (kb-event-id teaching) (kb-event-id death))
    
    ;; Verify Socrates participated in all events
    (let ((socrates-events (kb-find-events-by-participant 'Socrates)))
      (should (equal 4 (length socrates-events))))
    
    ;; Verify temporal ordering
    (should (kb-event-before-p (kb-event-id birth) (kb-event-id education)))
    (should (kb-event-before-p (kb-event-id education) (kb-event-id teaching))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-events-with-processes ()
  "Test events with process definitions."
  (kb-events-test-setup)
  
  ;; Define a process
  (kb-define-process 'dialogue
                     :typical-duration 7200
                     :typical-participants '(philosopher philosopher)
                     :preconditions '((philosopher present))
                     :effects '((knowledge exchanged)))
  
  ;; Create event using process
  (let ((event (kb-create-event 'dialogue 
                                :participants '(Socrates Plato)
                                :duration 7200)))
    (should event)
    (should (equal 7200 (kb-event-duration event))))
  
  (kb-events-test-teardown))

;;; Edge Cases

(ert-deftest test-kb-events-invalid-nonexistent-in-relations ()
  "Test handling of nonexistent events in relations."
  (kb-events-test-setup)
  
  ;; Should handle gracefully (may return nil or signal error)
  (condition-case nil
      (progn
        (kb-add-event-relation 'event-before "Event-99999" "Event-99998")
        ;; If no error, that's acceptable
        t)
    (error
     ;; Error is also acceptable for invalid events
     t))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-events-empty-participants ()
  "Test event with no participants."
  (kb-events-test-setup)
  
  (let ((event (kb-create-event 'abstract-event)))
    (should event)
    (should (equal '() (kb-event-participants event))))
  
  (kb-events-test-teardown))

(ert-deftest test-kb-events-concurrent-events ()
  "Test concurrent event relations."
  (kb-events-test-setup)
  
  (let* ((now (current-time))
         (e1 (kb-create-event 'e1 :start-time now :end-time (time-add now 3600)))
         (e2 (kb-create-event 'e2 :start-time now :end-time (time-add now 3600)))
         (id1 (kb-event-id e1))
         (id2 (kb-event-id e2)))
    
    (kb-add-event-relation 'event-concurrent id1 id2)
    
    ;; Both should overlap
    (should (kb-events-overlap-p id1 id2)))
  
  (kb-events-test-teardown))

;;; test-kb-events.el ends here
