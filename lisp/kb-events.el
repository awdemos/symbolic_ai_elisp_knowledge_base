;;; kb-events.el --- Event Reification and Event-based Reasoning
;; -*- lexical-binding: t; -*-

;; Author: AI Assistant
;; Keywords: ai, events, reification, processes
;; Version: 2.0

;;; Commentary:

;; This package implements event reification for advanced reasoning,
;; treating events and processes as first-class objects that can be
;; reasoned about, related, and queried.
;;
;; Features:
;; - Event creation and management
;; - Process types and definitions
;; - Event-relation support (before, after, concurrent, causal)
;; - Event querying by participants, time, and relations
;; - Integration with microtheory contexts
;; - Temporal reasoning over event sequences
;;
;; Event Relations:
;; - Event-before: E1 occurs before E2
;; - Event-after: E1 occurs after E2
;; - Event-during: E1 overlaps temporally with E2
;; - Event-causal: E1 causes E2
;; - Event-concurrent: E1 and E2 happen at same time

;;; Code:

(require 'cl-lib)
(require 'kb-structs)
(require 'kb-microtheories)
(require 'kb-tms)

;;; Variables

(defconst kb-event-counter-start 1000
  "Starting counter for generating event IDs.")

(defvar kb-event-counters (make-hash-table :test 'equal)
  "Hash table mapping microtheory names to their event counters.")

(defun kb-get-event-counter (mt-name)
  "Get the next event counter for microtheory MT-NAME."
  (let ((counter (gethash mt-name kb-event-counters kb-event-counter-start)))
    (puthash mt-name (1+ counter) kb-event-counters)
    counter))

(defvar kb-events (make-hash-table :test 'equal)
  "Hash table storing all events in the system.")

(defvar kb-processes (make-hash-table :test 'equal)
  "Hash table storing process type definitions.")

(defvar kb-event-relations (make-hash-table :test 'equal)
  "Hash table storing event relations.")

(defvar kb-current-event nil
  "Currently active event (if any).")

;;; Event Management API

;;;###autoload
(defun kb-create-event (event-type &rest properties)
  "Create a new event.
EVENT-TYPE is the type of event to create.
PROPERTIES are keyword-value pairs for event properties.
Returns the created event object."
  (interactive "sCreate event (s): ")
  (kb-with-validation kb-create-event (list event-type properties)
    (kb-with-error-recovery
      (let* ((kb-current-mt (or (plist-get properties :mt) kb-current-mt))
             (mt-obj (kb-get-microtheory kb-current-mt)))
        (unless mt-obj
          (signal 'kb-microtheory-error (list "Microtheory not found" kb-current-mt)))
        
         ;; Generate unique event ID scoped to microtheory
        (let* ((counter (kb-get-event-counter kb-current-mt))
                (id (or (plist-get properties :id)
                        (format "Event-%s-%d" kb-current-mt counter)))
               (start-time (or (plist-get properties :start-time) (current-time)))
               (end-time (plist-get properties :end-time))
               (duration (or (plist-get properties :duration)
                             (when (and end-time start-time)
                               (float-time (time-subtract end-time start-time)))))
               (participants (or (plist-get properties :participants) '()))
               (location (plist-get properties :location))
               (certainty (or (plist-get properties :certainty) 1.0))
               (temporal-info (list :valid-from start-time :valid-to end-time)))
          
          ;; Create event structure
          (let ((event (kb-event-create
                       :id id
                       :type event-type
                       :participants participants
                       :location location
                       :start-time start-time
                       :end-time end-time
                       :duration duration
                       :microtheory kb-current-mt
                       :properties properties
                       :temporal-info temporal-info
                       :certainty certainty
                       :justification nil
                       :created-at (current-time))))
            
            ;; Store event
            (puthash id event kb-events)
            
            ;; Add event facts to microtheory
            (let ((event-sym (intern id)))
              (kb-add-fact event-sym 'is-a event-type certainty)
              (kb-add-fact event-sym 'participants participants certainty)
              (when location
                (kb-add-fact event-sym 'location location certainty)))
            
            ;; Return event
            event))))))

;;;###autoload
(defun kb-get-event (event-id)
  "Retrieve an event by its ID.
EVENT-ID is the unique identifier of the event."
  (interactive "sGet event by ID: ")
  (gethash event-id kb-events))

;;;###autoload
(defun kb-find-events-by-participant (participant &optional mt-name)
  "Find all events where PARTICIPANT is involved.
MT-NAME limits search to a specific microtheory."
  (let ((results nil))
    (maphash (lambda (key event)
               (when (member participant (kb-event-participants event))
                 (push event results)))
             kb-events)
    (if mt-name
        (cl-remove-if-not (lambda (event) (eq (kb-event-microtheory event) mt-name)) results)
      results)))

;;;###autoload
(defun kb-find-events-by-time-range (start-time end-time &optional mt-name)
  "Find all events within a time range.
START-TIME and END-TIME define the time window.
MT-NAME limits search to a specific microtheory."
  (let ((results nil))
    (maphash (lambda (key event)
               (when (and (kb-event-start-time event)
                         (time-less-p start-time (kb-event-start-time event))
                         (time-less-p (kb-event-start-time event) end-time))
                 (push event results)))
             kb-events)
    (if mt-name
        (cl-remove-if-not (lambda (event) (eq (kb-event-microtheory event) mt-name)) results)
      results)))

;;;###autoload
(defun kb-find-events-by-type (event-type &optional mt-name)
  "Find all events of a specific type.
EVENT-TYPE is the type of events to find.
MT-NAME limits search to a specific microtheory."
  (let ((results nil))
    (maphash (lambda (key event)
               (when (eq (kb-event-type event) event-type)
                 (push event results)))
             kb-events)
    (if mt-name
        (cl-remove-if-not (lambda (event) (eq (kb-event-microtheory event) mt-name)) results)
      results)))

;;; Event Relations API

;;;###autoload
(defun kb-add-event-relation (relation-type from-event to-event &optional strength mt)
  "Add a relation between two events.
RELATION-TYPE is one of: :event-before, :event-after, :event-during, :event-causal, :event-concurrent.
FROM-EVENT and TO-EVENT are event IDs.
STRENGTH is confidence in the relation (default 1.0).
MT is the microtheory where the relation holds."
  (interactive "sAdd relation (s): ")
  (kb-with-validation kb-add-event-relation (list relation-type from-event to-event strength mt)
    (kb-with-error-recovery
      (let* ((kb-current-mt (or mt kb-current-mt))
             (from-event-obj (kb-get-event from-event))
             (to-event-obj (kb-get-event to-event)))
        (unless (and from-event-obj to-event-obj)
          (signal 'kb-validation-error '("Both events must exist")))
        
        (let ((relation (kb-event-relation-create
                        :relation-type relation-type
                        :from-event from-event
                        :to-event to-event
                        :strength (or strength 1.0)
                        :microtheory kb-current-mt
                        :justification nil
                        :created-at (current-time))))
          
          ;; Store relation
          (let ((relation-key (list from-event to-event relation-type)))
            (puthash relation-key relation kb-event-relations)
            
            ;; Add as microtheory fact
            (kb-add-fact-with-justification
             (intern from-event)
             'event-relation
             relation-type
             (list to-event from-event)
             strength
             kb-current-mt)
            
            relation))))))

;;;###autoload
(defun kb-get-event-relations (event-id)
  "Get all relations involving an event.
EVENT-ID is the event ID (compared with equal, not eq, since IDs are strings)."
  (let ((relations nil))
    (maphash (lambda (key relation)
               (when (or (equal (kb-event-relation-from-event relation) event-id)
                         (equal (kb-event-relation-to-event relation) event-id))
                 (push relation relations)))
             kb-event-relations)
    relations))

;;; Process Management API

;;;###autoload
(defun kb-define-process (name &key typical-duration typical-participants preconditions effects &rest properties)
  "Define a process type.
NAME is the identifier for the process.
TYPICAL-DURATION is the expected duration in seconds.
TYPICAL-PARTICIPANTS is a list of participant types.
PRECONDITIONS is a list of conditions that must hold.
EFFECTS is a list of conditions that result after process.
PROPERTIES are additional keyword-value pairs."
  (interactive "sDefine process (s): ")
  (let ((process (kb-process-create
                  :name name
                  :typical-duration typical-duration
                  :typical-participants typical-participants
                  :preconditions preconditions
                  :effects effects
                  :microtheory kb-current-mt
                  :properties properties)))
    (puthash name process kb-processes)
    process))

;;;###autoload
(defun kb-get-process (process-name)
  "Retrieve a process definition by name.
PROCESS-NAME is the identifier of the process."
  (gethash process-name kb-processes))

;;; Query and Reasoning API

;;;###autoload
(defun kb-event-before-p (event-id-1 event-id-2)
  "Check if EVENT-ID-1 occurs before EVENT-ID-2 (relation to-event must be EVENT-ID-2)."
  (let ((relations (kb-get-event-relations event-id-1))
        (before-p nil))
    (dolist (relation relations)
      (when (and (eq (kb-event-relation-relation-type relation) :event-before)
                 (equal (kb-event-relation-to-event relation) event-id-2))
        (setq before-p t)))
    before-p))

;;;###autoload
(defun kb-event-after-p (event-id-1 event-id-2)
  "Check if EVENT-ID-1 occurs after EVENT-ID-2 (relation to-event must be EVENT-ID-2)."
  (let ((relations (kb-get-event-relations event-id-1))
        (after-p nil))
    (dolist (relation relations)
      (when (and (eq (kb-event-relation-relation-type relation) :event-after)
                 (equal (kb-event-relation-to-event relation) event-id-2))
        (setq after-p t)))
    after-p))

;;;###autoload
(defun kb-events-overlap-p (event-id-1 event-id-2)
  "Check temporal overlap: intervals intersect iff neither ends before the other starts."
  (let ((event-1 (kb-get-event event-id-1))
        (event-2 (kb-get-event event-id-2)))
    (and event-1 event-2
         (kb-event-start-time event-1) (kb-event-start-time event-2)
         (kb-event-end-time event-1) (kb-event-end-time event-2)
         (not (time-less-p (kb-event-end-time event-1) (kb-event-start-time event-2)))
         (not (time-less-p (kb-event-end-time event-2) (kb-event-start-time event-1))))))

;;; Event Status

;;;###autoload
(defun kb-event-ongoing-p (event-id)
  "Check if an event is currently ongoing (has no end time)."
  (let ((event (kb-get-event event-id)))
    (and event (null (kb-event-end-time event)))))

;;;###autoload
(defun kb-event-completed-p (event-id)
  "Check if an event is completed (has end time and end time is past)."
  (let ((event (kb-get-event event-id)))
    (and event (kb-event-end-time event)
         (time-less-p (kb-event-end-time event) (current-time)))))

;;; Utility Functions

(defun kb-event-signature (event)
  "Generate a unique signature for an event."
  (list (kb-event-id event) (kb-event-type event)))

(defun kb-event-status-text (event)
  "Get a human-readable status text for an event."
  (cond
   ((not (kb-get-event event))
    "Event not found")
   ((kb-event-ongoing-p (kb-event-id event))
    "Ongoing")
   ((kb-event-completed-p (kb-event-id event))
    "Completed")
   (t "Unknown")))

(defun kb-setup-event-examples ()
  "Set up example events for testing.
This is a placeholder function to avoid void-function errors.")

(defun kb-infer-event-relations ()
  "Infer relations between events.
This is a placeholder function to avoid void-function errors.")

(provide 'kb-events)
;;; kb-events.el ends here
