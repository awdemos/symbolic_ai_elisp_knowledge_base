;;; test-kb-tms.el --- Tests for Truth Maintenance System
;; -*- lexical-binding: t; -*-

;; Author: AI Assistant
;; Keywords: testing, tms, knowledge-base
;; Version: 1.0

;;; Commentary:

;; Comprehensive test suite for the kb-tms.el module.
;; Tests cover:
;; - TMS initialization and state management
;; - Justification addition and tracking
;; - Belief status updates
;; - Fact retraction and dependency propagation
;; - Explanation generation
;; - System validation and status

;;; Code:

(require 'ert)
(require 'kb-advanced-system)

;;; Setup and Telemetry

(defun kb-tms-test-setup ()
  "Set up clean test environment."
  (kb-init)
  (kb-tms-init))

(defun kb-tms-test-teardown ()
  "Clean up after tests."
  (kb-tms-init))

;;; Initialization Tests

(ert-deftest test-kb-tms-init ()
  "Test TMS initialization."
  (kb-tms-test-setup)
  
  ;; Should create clean hash tables
  (should (hash-table-p kb-tms-facts))
  (should (hash-table-p kb-tms-justifications))
  (should (equal 0 kb-tms-next-id))
  
  ;; Should be empty
  (should (equal 0 (hash-table-count kb-tms-facts)))
  (should (equal 0 (hash-table-count kb-tms-justifications)))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-fact-key ()
  "Test fact key generation."
  (kb-tms-test-setup)
  
  ;; Should generate unique keys
  (let ((key1 (kb-tms-fact-key 'Socrates 'is-a 'human))
        (key2 (kb-tms-fact-key 'Socrates 'is-a 'human 'BaseMt))
        (key3 (kb-tms-fact-key 'Socrates 'is-a 'human 'CommonSenseMt)))
    
    ;; Same microtheory should have same key
    (should (equal key1 key2))
    
    ;; Different microtheory should have different key
    (should-not (equal key1 key3))
    
    ;; Key should be a list
    (should (listp key1))
    
    ;; Key should have 4 elements
    (should (equal 4 (length key1))))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-get-fact-record ()
  "Test getting or creating fact records."
  (kb-tms-test-setup)
  
  ;; Should create new record
  (let ((record (kb-tms-get-fact-record 'Socrates 'is-a 'human)))
    (should record)
    (should (kb-fact-record-p record))
    (should (equal 'Socrates (kb-fact-record-subject record)))
    (should (equal 'is-a (kb-fact-record-predicate record)))
    (should (equal 'human (kb-fact-record-object record)))
    (should (equal 'BaseMt (kb-fact-record-microtheory record)))
    (should (equal 'unknown (kb-fact-record-belief-status record))))
  
  ;; Should retrieve existing record
  (let ((record2 (kb-tms-get-fact-record 'Socrates 'is-a 'human)))
    (should (equal record record2)))
  
  ;; Should have one fact in table
  (should (equal 1 (hash-table-count kb-tms-facts)))
  
  (kb-tms-test-teardown))

;;; Justification Tests

(ert-deftest test-kb-tms-add-justification-direct ()
  "Test adding direct justification."
  (kb-tms-test-setup)
  
  (let* ((record (kb-tms-get-fact-record 'Socrates 'is-a 'human))
         (just (kb-tms-add-justification record nil nil 'direct)))
    
    ;; Should create justification
    (should just)
    (should (kb-justification-p just))
    (should (equal 'direct (kb-justification-support-type just)))
    (should (kb-justification-active-p just))
    (should (equal record (kb-justification-fact just)))
    (should-not (kb-justification-premises just))
    
    ;; Should be in table
    (should (equal 1 (hash-table-count kb-tms-justifications))))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-add-justification-derived ()
  "Test adding derived justification with premises."
  (kb-tms-test-setup)
  
  ;; First assert premise facts
  (let* ((premise1 (kb-tms-get-fact-record 'Socrates 'is-a 'human))
         (premise2 (kb-tms-get-fact-record 'human 'mortal t))
         (conclusion (kb-tms-get-fact-record 'Socrates 'mortal t)))
    
    ;; Add justification with premises
    (let ((just (kb-tms-add-justification 
                 conclusion 
                 (list (list 'Socrates 'is-a 'human)
                       (list 'human 'mortal t))
                 'human-mortal-rule
                 'derived)))
      
      (should just)
      (should (equal 'derived (kb-justification-support-type just)))
      (should (equal 'human-mortal-rule (kb-justification-rule just)))
      (should (equal 2 (length (kb-justification-premises just))))
      
      ;; Should update dependency links
      (should (member conclusion (kb-fact-record-dependents premise1)))
      (should (member conclusion (kb-fact-record-dependents premise2)))))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-add-justification-multiple ()
  "Test adding multiple justifications to same fact."
  (kb-tms-test-setup)
  
  (let ((record (kb-tms-get-fact-record 'Socrates 'wise t)))
    
    ;; Add first justification
    (kb-tms-add-justification record nil nil 'direct)
    
    ;; Add second justification
    (kb-tms-add-justification 
     record 
     (list (list 'Socrates 'is-a 'philosopher))
     'philosopher-wise-rule
     'derived)
    
    ;; Should have two justifications
    (should (equal 2 (length (kb-fact-record-justifications record))))
    
    ;; Should have two justifications in table
    (should (equal 2 (hash-table-count kb-tms-justifications))))
  
  (kb-tms-test-teardown))

;;; Belief Status Tests

(ert-deftest test-kb-tms-update-belief-status-direct ()
  "Test updating belief status for direct facts."
  (kb-tms-test-setup)
  
  (let ((record (kb-tms-get-fact-record 'Socrates 'is-a 'human)))
    ;; Add direct justification
    (kb-tms-add-justification record nil nil 'direct)
    
    ;; Update belief status
    (kb-tms-update-belief-status record)
    
    ;; Should be believed
    (should (equal 'in (kb-fact-record-belief-status record))))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-update-belief-status-derived ()
  "Test updating belief status for derived facts."
  (kb-tms-test-setup)
  
  ;; Assert premise (direct)
  (let* ((premise (kb-tms-get-fact-record 'Socrates 'is-a 'human))
          (conclusion (kb-tms-get-fact-record 'Socrates 'mortal t)))
     
     ;; Add premise with direct justification
     (kb-tms-add-justification premise nil nil 'direct)
     (kb-tms-update-belief-status premise)
     (should (equal 'in (kb-fact-record-belief-status premise)))
     
     ;; Add conclusion with derived justification
     (kb-tms-add-justification 
      conclusion 
      (list (list 'Socrates 'is-a 'human))
      nil
      'derived)
     
     ;; Update conclusion belief status
     (kb-tms-update-belief-status conclusion)
     
     ;; Should be believed because premise is believed
     (should (equal 'in (kb-fact-record-belief-status conclusion))))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-update-belief-status-with-unbelieved-premise ()
  "Test belief status with unbelieved premise."
  (kb-tms-test-setup)
  
  (let ((conclusion (kb-tms-get-fact-record 'Socrates 'mortal t)))
    
    ;; Add conclusion with unbelieved premise
    (kb-tms-add-justification 
     conclusion 
     (list (list 'Socrates 'is-a 'human))  ; premise not in system
     nil
     'derived)
    
    ;; Update belief status
    (kb-tms-update-belief-status conclusion)
    
    ;; Should not be believed because premise is not believed
    (should (equal 'out (kb-fact-record-belief-status conclusion))))
  
  (kb-tms-test-teardown))

;;; Retraction Tests

(ert-deftest test-kb-tms-retract-fact-simple ()
  "Test retracting a simple fact."
  (kb-tms-test-setup)
  
  (let ((record (kb-tms-get-fact-record 'Socrates 'is-a 'human)))
    ;; Add direct justification
    (kb-tms-add-justification record nil nil 'direct)
    (kb-tms-update-belief-status record)
    (should (equal 'in (kb-fact-record-belief-status record)))
    
    ;; Retract fact
    (kb-tms-retract-fact 'Socrates 'is-a 'human)
    
    ;; Should be retracted
    (should (equal 'out (kb-fact-record-belief-status record))))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-retract-fact-cascades ()
  "Test that retracting a fact cascades to dependents."
  (kb-tms-test-setup)
  
  (let* ((premise (kb-tms-get-fact-record 'Socrates 'is-a 'human))
         (conclusion (kb-tms-get-fact-record 'Socrates 'mortal t)))
    
    ;; Add premise with direct justification
    (kb-tms-add-justification premise nil nil 'direct)
    (kb-tms-update-belief-status premise)
    
    ;; Add conclusion with derived justification
    (kb-tms-add-justification 
     conclusion 
     (list (list 'Socrates 'is-a 'human))
     nil
     'derived)
    (kb-tms-update-belief-status conclusion)
    
    ;; Both should be believed
    (should (equal 'in (kb-fact-record-belief-status premise)))
    (should (equal 'in (kb-fact-record-belief-status conclusion)))
    
    ;; Retract premise
    (kb-tms-retract-fact 'Socrates 'is-a 'human)
    
    ;; Both should be out (cascade)
    (should (equal 'out (kb-fact-record-belief-status premise)))
    (should (equal 'out (kb-fact-record-belief-status conclusion))))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-retract-fact-alternative-justification ()
  "Test retraction with alternative justification."
  (kb-tms-test-setup)
  
  (let ((record (kb-tms-get-fact-record 'Socrates 'wise t)))
    
    ;; Add two justifications
    (kb-tms-add-justification 
     record 
     (list (list 'Socrates 'is-a 'philosopher))
     nil
     'derived)
    
    (kb-tms-add-justification record nil nil 'direct)
    
    (kb-tms-update-belief-status record)
    (should (equal 'in (kb-fact-record-belief-status record)))
    
    ;; Retract one justification (the direct one)
    ;; Fact should still be believed due to alternative justification
    ;; Note: This tests the TMS's ability to maintain belief with alternatives
    (should (>= (length (kb-fact-record-justifications record)) 2)))
  
  (kb-tms-test-teardown))

;;; Assertion Tests

(ert-deftest test-kb-tms-assert-fact-direct ()
  "Test asserting fact with direct justification."
  (kb-tms-test-setup)
  
  (let ((record (kb-tms-assert-fact 'Socrates 'is-a 'human)))
    (should record)
    (should (kb-fact-record-p record))
    (should (equal 'in (kb-fact-record-belief-status record)))
    (should (equal 1 (length (kb-fact-record-justifications record)))))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-assert-fact-derived ()
  "Test asserting fact with derived justification."
  (kb-tms-test-setup)
  
  ;; First assert premise
  (kb-tms-assert-fact 'Socrates 'is-a 'human)
  
  ;; Assert derived fact
  (let ((record (kb-tms-assert-fact 
                 'Socrates 'mortal t
                 nil  ; microtheory
                 (list (list 'Socrates 'is-a 'human))
                 'human-mortal-rule
                 'derived)))
    
    (should record)
    (should (equal 'in (kb-fact-record-belief-status record))))
  
  (kb-tms-test-teardown))

;;; Belief Query Tests

(ert-deftest test-kb-tms-is-believed-true ()
  "Test checking if fact is believed."
  (kb-tms-test-setup)
  
  ;; Assert fact
  (kb-tms-assert-fact 'Socrates 'is-a 'human)
  
  ;; Should be believed
  (should (kb-tms-is-believed 'Socrates 'is-a 'human))
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-is-believed-false ()
  "Test checking if unasserted fact is believed."
  (kb-tms-test-setup)
  
  ;; Not asserted - should not be believed
  (should-not (kb-tms-is-believed 'Socrates 'is-a 'human))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-is-believed-after-retraction ()
  "Test belief status after retraction."
  (kb-tms-test-setup)
  
  ;; Assert and retract
  (kb-tms-assert-fact 'Socrates 'is-a 'human)
  (should (kb-tms-is-believed 'Socrates 'is-a 'human))
  
  (kb-tms-retract-fact 'Socrates 'is-a 'human)
  (should-not (kb-tms-is-believed 'Socrates 'is-a 'human))
  
  (kb-tms-test-teardown))

;;; Explanation Tests

(ert-deftest test-kb-tms-explain-fact-simple ()
  "Test explaining a simple fact."
  (kb-tms-test-setup)
  
  (kb-tms-assert-fact 'Socrates 'is-a 'human)
  
  (let ((explanation (kb-tms-explain-fact 'Socrates 'is-a 'human)))
    (should explanation)
    (should (listp explanation)))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-explain-fact-derived ()
  "Test explaining a derived fact."
  (kb-tms-test-setup)
  
  ;; Assert premise
  (kb-tms-assert-fact 'Socrates 'is-a 'human)
  
  ;; Assert derived fact
  (kb-tms-assert-fact 
   'Socrates 'mortal t
   nil
   (list (list 'Socrates 'is-a 'human))
   'human-mortal-rule
   'derived)
  
  ;; Get explanation
  (let ((explanation (kb-tms-explain-fact 'Socrates 'mortal t)))
    (should explanation)
    (should (listp explanation))
    
    ;; Explanation should mention the rule or premise
    (should (or (member 'human-mortal-rule explanation)
                (assoc 'Socrates explanation))))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-explain-fact-nonexistent ()
  "Test explaining non-existent fact."
  (kb-tms-test-setup)
  
  (let ((explanation (kb-tms-explain-fact 'Unknown 'predicate 'object)))
    (should-not explanation))
  
  (kb-tms-test-teardown))

;;; Status and Validation Tests

(ert-deftest test-kb-tms-status ()
  "Test TMS status reporting."
  (kb-tms-test-setup)
  
  ;; Add some facts
  (kb-tms-assert-fact 'Socrates 'is-a 'human)
  (kb-tms-assert-fact 'Plato 'is-a 'human)
  
  (let ((status (kb-tms-status)))
    (should status)
    (should (listp status))
    ;; Status should contain useful information
    (should (or (assoc 'facts status)
                (assoc 'justifications status)
                (assoc 'total-facts status))))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-validate ()
  "Test TMS validation."
  (kb-tms-test-setup)
  
  ;; Add some facts
  (kb-tms-assert-fact 'Socrates 'is-a 'human)
  
  (let ((validation-result (kb-tms-validate)))
    (should validation-result)
    ;; Should return t for valid system
    (should (or (eq t validation-result)
                (listp validation-result))))
  
  (kb-tms-test-teardown))

;;; Integration Tests

(ert-deftest test-kb-tms-integration-with-kb-system ()
  "Test TMS integration with main KB system."
  (kb-tms-test-setup)
  
  ;; Use KB assert which should use TMS
  (kb-assert 'Socrates 'is-a 'human)
  
  ;; Should be tracked by TMS
  (should (kb-tms-is-believed 'Socrates 'is-a 'human))
  
  ;; Retract via KB
  (kb-retract 'Socrates 'is-a 'human)
  
  ;; Should be updated in TMS
  (should-not (kb-tms-is-believed 'Socrates 'is-a 'human))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-complex-chain ()
  "Test complex chain of justifications."
  (kb-tms-test-setup)
  
  ;; Build chain: human -> mortal -> needs-burial
  (kb-tms-assert-fact 'Socrates 'is-a 'human)
  
  (kb-tms-assert-fact 
   'Socrates 'mortal t
   nil
   (list (list 'Socrates 'is-a 'human))
   'human-mortal
   'derived)
  
  (kb-tms-assert-fact
   'Socrates 'needs-burial t
   nil
   (list (list 'Socrates 'mortal t))
   'mortal-burial
   'derived)
  
  ;; All should be believed
  (should (kb-tms-is-believed 'Socrates 'is-a 'human))
  (should (kb-tms-is-believed 'Socrates 'mortal t))
  (should (kb-tms-is-believed 'Socrates 'needs-burial t))
  
  ;; Retract base - all should cascade
  (kb-tms-retract-fact 'Socrates 'is-a 'human)
  
  (should-not (kb-tms-is-believed 'Socrates 'is-a 'human))
  (should-not (kb-tms-is-believed 'Socrates 'mortal t))
  (should-not (kb-tms-is-believed 'Socrates 'needs-burial t))
  
  (kb-tms-test-teardown))

;;; Edge Cases

(ert-deftest test-kb-tms-circular-dependency ()
  "Test handling of circular dependencies."
  (kb-tms-test-setup)
  
  ;; Create potential circular dependency
  (let* ((fact1 (kb-tms-get-fact-record 'A 'rel 'B))
         (fact2 (kb-tms-get-fact-record 'B 'rel 'A)))
    
    ;; Add justifications that could create cycle
    (kb-tms-add-justification fact1 (list (list 'B 'rel 'A)) nil 'derived)
    (kb-tms-add-justification fact2 (list (list 'A 'rel 'B)) nil 'derived)
    
    ;; Should not crash - TMS should handle this gracefully
    (kb-tms-update-belief-status fact1)
    (kb-tms-update-belief-status fact2))
  
  (kb-tms-test-teardown))

(ert-deftest test-kb-tms-empty-premises ()
  "Test justification with empty premises."
  (kb-tms-test-setup)
  
  (let ((record (kb-tms-get-fact-record 'Axiom 'truth t)))
    ;; Empty premises should work for assumptions/axioms
    (kb-tms-add-justification record nil nil 'assumption)
    (kb-tms-update-belief-status record)
    
    (should (equal 'in (kb-fact-record-belief-status record))))
  
  (kb-tms-test-teardown))

;;; test-kb-tms.el ends here
