;;; test-kb-validation.el --- Comprehensive tests for kb-validation module
;; -*- lexical-binding: t; -*-

;; Author: AI Assistant
;; Keywords: testing, validation, knowledge-base
;; Version: 1.0

;;; Commentary:

;; Comprehensive test suite for the kb-validation.el module.
;; Tests cover:
;; - Basic type validation (symbol, string, number, list)
;; - Microtheory validation
;; - Fact validation
;; - Rule validation
;; - Event validation
;; - Error handling and recovery
;; - Toggle and utility functions

;;; Code:

(require 'ert)
(require 'kb-advanced-system)

;;; Setup and Teardown

(defun kb-test-setup ()
  "Set up clean test environment."
  (kb-init)
  (setq kb-validation-enabled t)
  (setq kb-validation-strict-mode nil))

(defun kb-test-teardown ()
  "Clean up after tests."
  (setq kb-validation-enabled t)
  (setq kb-validation-strict-mode nil))

;;; Basic Type Validation Tests

(ert-deftest test-kb-validate-symbol ()
  "Test kb-validate-symbol function."
  ;; Valid symbols
  (should (kb-validate-symbol 'test))
  (should (kb-validate-symbol 'Socrates))
  (should (kb-validate-symbol :keyword))
  
  ;; Valid nil when allowed
  (should (kb-validate-symbol nil t))
  
  ;; Invalid: nil not allowed
  (should-error (kb-validate-symbol nil) :type 'kb-type-error)
  
  ;; Invalid: string instead of symbol
  (should-error (kb-validate-symbol "test") :type 'kb-type-error)
  
  ;; Invalid: number instead of symbol
  (should-error (kb-validate-symbol 42) :type 'kb-type-error)
  
  ;; Invalid: list instead of symbol
  (should-error (kb-validate-symbol '(test)) :type 'kb-type-error))

(ert-deftest test-kb-validate-string ()
  "Test kb-validate-string function."
  ;; Valid strings
  (should (kb-validate-string "test"))
  (should (kb-validate-string ""))
  (should (kb-validate-string "Hello World"))
  
  ;; Valid nil when allowed
  (should (kb-validate-string nil t))
  
  ;; Invalid: nil not allowed
  (should-error (kb-validate-string nil) :type 'kb-type-error)
  
  ;; Invalid: symbol instead of string
  (should-error (kb-validate-string 'test) :type 'kb-type-error)
  
  ;; Invalid: number instead of string
  (should-error (kb-validate-string 42) :type 'kb-type-error))

(ert-deftest test-kb-validate-number ()
  "Test kb-validate-number function."
  ;; Valid numbers
  (should (kb-validate-number 42))
  (should (kb-validate-number 3.14))
  (should (kb-validate-number -10))
  (should (kb-validate-number 0))
  
  ;; Valid nil when allowed
  (should (kb-validate-number nil t))
  
  ;; Invalid: nil not allowed
  (should-error (kb-validate-number nil) :type 'kb-type-error)
  
  ;; Invalid: string instead of number
  (should-error (kb-validate-number "42") :type 'kb-type-error)
  
  ;; Valid with min/max bounds
  (should (kb-validate-number 5 nil 0 10))
  (should (kb-validate-number 0 nil 0 10))
  (should (kb-validate-number 10 nil 0 10))
  
  ;; Invalid: below minimum
  (should-error (kb-validate-number -1 nil 0 10) :type 'kb-type-error)
  
  ;; Invalid: above maximum
  (should-error (kb-validate-number 11 nil 0 10) :type 'kb-type-error))

(ert-deftest test-kb-validate-list ()
  "Test kb-validate-list function."
  ;; Valid lists
  (should (kb-validate-list '(1 2 3)))
  (should (kb-validate-list '()))
  (should (kb-validate-list '(a b c d e)))
  
  ;; Valid nil when allowed
  (should (kb-validate-list nil t))
  
  ;; Invalid: nil not allowed
  (should-error (kb-validate-list nil) :type 'kb-type-error)
  
  ;; Invalid: symbol instead of list
  (should-error (kb-validate-list 'test) :type 'kb-type-error)
  
  ;; Valid with length constraints
  (should (kb-validate-list '(1 2 3) nil 1 5))
  (should (kb-validate-list '(1) nil 1 5))
  (should (kb-validate-list '(1 2 3 4 5) nil 1 5))
  
  ;; Invalid: too short
  (should-error (kb-validate-list '() nil 1 5) :type 'kb-type-error)
  
  ;; Invalid: too long
  (should-error (kb-validate-list '(1 2 3 4 5 6) nil 1 5) :type 'kb-type-error))

;;; Microtheory Validation Tests

(ert-deftest test-kb-validate-microtheory-name ()
  "Test kb-validate-microtheory-name function."
  (kb-test-setup)
  
  ;; Valid microtheory names
  (should (kb-validate-microtheory-name 'BaseMt))
  (should (kb-validate-microtheory-name 'CommonSenseMt))
  (should (kb-validate-microtheory-name 'TestMt123))
  (should (kb-validate-microtheory-name 'my-microtheory))
  
  ;; Invalid: nil
  (should-error (kb-validate-microtheory-name nil) :type 'kb-microtheory-error)
  
  ;; Invalid: string instead of symbol
  (should-error (kb-validate-microtheory-name "TestMt") :type 'kb-microtheory-error)
  
  ;; Invalid: starts with digit
  (should-error (kb-validate-microtheory-name '123Test) :type 'kb-microtheory-error)
  
  ;; Invalid: contains special characters
  (should-error (kb-validate-microtheory-name 'Test@Mt) :type 'kb-microtheory-error)
  (should-error (kb-validate-microtheory-name 'Test!Mt) :type 'kb-microtheory-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-microtheory-exists ()
  "Test kb-validate-microtheory-exists function."
  (kb-test-setup)
  
  ;; BaseMt should exist after init
  (should (kb-validate-microtheory-exists 'BaseMt t))
  
  ;; Non-existent microtheory should fail when should-exist is t
  (should-error (kb-validate-microtheory-exists 'NonExistentMt t) 
                :type 'kb-microtheory-error)
  
  ;; Non-existent microtheory should pass when should-exist is nil
  (should (kb-validate-microtheory-exists 'NewMt nil))
  
  ;; Existing microtheory should fail when should-exist is nil
  (should-error (kb-validate-microtheory-exists 'BaseMt nil) 
                :type 'kb-microtheory-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-microtheory-parents ()
  "Test kb-validate-microtheory-parents function."
  (kb-test-setup)
  
  ;; Valid: nil parents (no inheritance)
  (should (kb-validate-microtheory-parents nil))
  
  ;; Valid: single parent
  (should (kb-validate-microtheory-parents '(BaseMt)))
  
  ;; Valid: multiple parents
  (should (kb-validate-microtheory-parents '(BaseMt CommonSenseMt)))
  
  ;; Invalid: empty list
  (should-error (kb-validate-microtheory-parents '()) :type 'kb-type-error)
  
  ;; Invalid: non-existent parent
  (should-error (kb-validate-microtheory-parents '(NonExistentMt)) 
                :type 'kb-microtheory-error)
  
  ;; Invalid: not a list
  (should-error (kb-validate-microtheory-parents 'BaseMt) :type 'kb-type-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-inheritance-mode ()
  "Test kb-validate-inheritance-mode function."
  (kb-test-setup)
  
  ;; Valid: nil (use default)
  (should (kb-validate-inheritance-mode nil))
  
  ;; Valid: strict mode
  (should (kb-validate-inheritance-mode 'strict))
  
  ;; Valid: override mode
  (should (kb-validate-inheritance-mode 'override))
  
  ;; Valid: merge mode
  (should (kb-validate-inheritance-mode 'merge))
  
  ;; Invalid: unknown mode
  (should-error (kb-validate-inheritance-mode 'unknown) 
                :type 'kb-microtheory-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-microtheory-priority ()
  "Test kb-validate-microtheory-priority function."
  (kb-test-setup)
  
  ;; Valid: nil (use default)
  (should (kb-validate-microtheory-priority nil))
  
  ;; Valid: in range
  (should (kb-validate-microtheory-priority 0))
  (should (kb-validate-microtheory-priority 500))
  (should (kb-validate-microtheory-priority 1000))
  
  ;; Invalid: below range
  (should-error (kb-validate-microtheory-priority -1) :type 'kb-type-error)
  
  ;; Invalid: above range
  (should-error (kb-validate-microtheory-priority 1001) :type 'kb-type-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-create-microtheory-params ()
  "Test kb-validate-create-microtheory-params function."
  (kb-test-setup)
  
  ;; Valid: minimal parameters
  (should (kb-validate-create-microtheory-params 'TestMt))
  
  ;; Valid: with parents
  (should (kb-validate-create-microtheory-params 'TestMt '(BaseMt)))
  
  ;; Valid: with all parameters
  (should (kb-validate-create-microtheory-params 'TestMt '(BaseMt) 500 'strict))
  
  ;; Invalid: bad name
  (should-error (kb-validate-create-microtheory-params nil) 
                :type 'kb-microtheory-error)
  
  ;; Invalid: bad parents
  (should-error (kb-validate-create-microtheory-params 'TestMt '(NonExistent))
                :type 'kb-microtheory-error)
  
  (kb-test-teardown))

;;; Fact Validation Tests

(ert-deftest test-kb-validate-fact-component ()
  "Test kb-validate-fact-component function."
  (kb-test-setup)
  
  ;; Valid: symbols
  (should (kb-validate-fact-component 'Socrates "subject"))
  (should (kb-validate-fact-component 'is-a "predicate"))
  
  ;; Valid: strings
  (should (kb-validate-fact-component "hello" "object"))
  
  ;; Valid: numbers
  (should (kb-validate-fact-component 42 "object"))
  (should (kb-validate-fact-component 3.14 "object"))
  
  ;; Valid: lists
  (should (kb-validate-fact-component '(1 2 3) "object"))
  
  ;; Invalid: nil
  (should-error (kb-validate-fact-component nil "subject") 
                :type 'kb-fact-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-fact-component-strict-mode ()
  "Test kb-validate-fact-component in strict mode."
  (kb-test-setup)
  (setq kb-validation-strict-mode t)
  
  ;; Valid in strict mode: symbols, strings, numbers
  (should (kb-validate-fact-component 'Socrates "subject"))
  (should (kb-validate-fact-component "hello" "object"))
  (should (kb-validate-fact-component 42 "object"))
  
  ;; Valid in strict mode: small lists
  (should (kb-validate-fact-component '(1 2 3) "object"))
  
  ;; Invalid in strict mode: large lists (> 10 elements)
  (should-error (kb-validate-fact-component 
                 '(1 2 3 4 5 6 7 8 9 10 11) "object")
                :type 'kb-fact-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-fact-structure ()
  "Test kb-validate-fact-structure function."
  (kb-test-setup)
  
  ;; Valid fact structure
  (should (kb-validate-fact-structure 'Socrates 'is-a 'human))
  (should (kb-validate-fact-structure 'John 'age 30))
  (should (kb-validate-fact-structure 'Paris 'capital-of 'France))
  
  ;; Invalid: nil subject
  (should-error (kb-validate-fact-structure nil 'is-a 'human)
                :type 'kb-fact-error)
  
  ;; Invalid: nil predicate
  (should-error (kb-validate-fact-structure 'Socrates nil 'human)
                :type 'kb-fact-error)
  
  ;; Invalid: nil object
  (should-error (kb-validate-fact-structure 'Socrates 'is-a nil)
                :type 'kb-fact-error)
  
  ;; Invalid: subject = object
  (should-error (kb-validate-fact-structure 'Socrates 'is-a 'Socrates)
                :type 'kb-fact-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-fact-structure-strict-mode ()
  "Test kb-validate-fact-structure in strict mode."
  (kb-test-setup)
  (setq kb-validation-strict-mode t)
  
  ;; Valid: predicate is symbol
  (should (kb-validate-fact-structure 'Socrates 'is-a 'human))
  
  ;; Invalid in strict mode: predicate is not a symbol
  (should-error (kb-validate-fact-structure 'Socrates "is-a" 'human)
                :type 'kb-fact-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-certainty ()
  "Test kb-validate-certainty function."
  (kb-test-setup)
  
  ;; Valid: nil (use default)
  (should (kb-validate-certainty nil))
  
  ;; Valid: in range [0.0, 1.0]
  (should (kb-validate-certainty 0.0))
  (should (kb-validate-certainty 0.5))
  (should (kb-validate-certainty 1.0))
  
  ;; Invalid: below range
  (should-error (kb-validate-certainty -0.1) :type 'kb-type-error)
  
  ;; Invalid: above range
  (should-error (kb-validate-certainty 1.1) :type 'kb-type-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-assert-params ()
  "Test kb-validate-assert-params function."
  (kb-test-setup)
  
  ;; Valid: minimal parameters
  (should (kb-validate-assert-params 'Socrates 'is-a 'human))
  
  ;; Valid: with certainty
  (should (kb-validate-assert-params 'Socrates 'is-a 'human 0.9))
  
  ;; Valid: with microtheory
  (should (kb-validate-assert-params 'Socrates 'is-a 'human nil nil 'BaseMt))
  
  ;; Invalid: bad subject
  (should-error (kb-validate-assert-params nil 'is-a 'human)
                :type 'kb-fact-error)
  
  ;; Invalid: bad certainty
  (should-error (kb-validate-assert-params 'Socrates 'is-a 'human 1.5)
                :type 'kb-type-error)
  
  ;; Invalid: bad microtheory
  (should-error (kb-validate-assert-params 'Socrates 'is-a 'human nil nil 'NonExistent)
                :type 'kb-microtheory-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-query-params ()
  "Test kb-validate-query-params function."
  (kb-test-setup)
  
  ;; Valid: minimal parameters
  (should (kb-validate-query-params 'Socrates 'is-a))
  
  ;; Valid: with microtheory
  (should (kb-validate-query-params 'Socrates 'is-a 'BaseMt))
  
  ;; Invalid: bad subject
  (should-error (kb-validate-query-params nil 'is-a)
                :type 'kb-fact-error)
  
  ;; Invalid: bad microtheory
  (should-error (kb-validate-query-params 'Socrates 'is-a 'NonExistent)
                :type 'kb-microtheory-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-retract-params ()
  "Test kb-validate-retract-params function."
  (kb-test-setup)
  
  ;; Valid: minimal parameters
  (should (kb-validate-retract-params 'Socrates 'is-a 'human))
  
  ;; Valid: with microtheory
  (should (kb-validate-retract-params 'Socrates 'is-a 'human 'BaseMt))
  
  ;; Invalid: bad subject
  (should-error (kb-validate-retract-params nil 'is-a 'human)
                :type 'kb-fact-error)
  
  (kb-test-teardown))

;;; Rule Validation Tests

(ert-deftest test-kb-validate-rule-name ()
  "Test kb-validate-rule-name function."
  (kb-test-setup)
  
  ;; Valid rule names
  (should (kb-validate-rule-name 'human-mortal))
  (should (kb-validate-rule-name 'transitivity-rule))
  
  ;; Invalid: nil
  (should-error (kb-validate-rule-name nil) :type 'kb-rule-error)
  
  ;; Invalid: not a symbol
  (should-error (kb-validate-rule-name "rule-name") :type 'kb-rule-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-rule-premises-structure ()
  "Test kb-validate-rule-premises-structure function."
  (kb-test-setup)
  
  ;; Valid premises
  (should (kb-validate-rule-premises-structure '((?x is-a human))))
  (should (kb-validate-rule-premises-structure 
           '((?x is-a human) (?y is-a mortal))))
  
  ;; Invalid: nil
  (should-error (kb-validate-rule-premises-structure nil) 
                :type 'kb-rule-error)
  
  ;; Invalid: empty list
  (should-error (kb-validate-rule-premises-structure '()) 
                :type 'kb-rule-error)
  
  ;; Invalid: premise too short
  (should-error (kb-validate-rule-premises-structure '((?x))) 
                :type 'kb-rule-error)
  
  ;; Invalid: premise not a list
  (should-error (kb-validate-rule-premises-structure '(invalid)) 
                :type 'kb-rule-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-rule-conclusion ()
  "Test kb-validate-rule-conclusion function."
  (kb-test-setup)
  
  ;; Valid conclusion
  (should (kb-validate-rule-conclusion '(?x mortal t)))
  (should (kb-validate-rule-conclusion '(?x is-a mortal)))
  
  ;; Invalid: nil
  (should-error (kb-validate-rule-conclusion nil) :type 'kb-rule-error)
  
  ;; Invalid: not a list
  (should-error (kb-validate-rule-conclusion 'invalid) :type 'kb-rule-error)
  
  ;; Invalid: too short
  (should-error (kb-validate-rule-conclusion '(?x)) :type 'kb-rule-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-rule-priority ()
  "Test kb-validate-rule-priority function."
  (kb-test-setup)
  
  ;; Valid: nil (use default)
  (should (kb-validate-rule-priority nil))
  
  ;; Valid: in range
  (should (kb-validate-rule-priority 0.0))
  (should (kb-validate-rule-priority 500.0))
  (should (kb-validate-rule-priority 1000.0))
  
  ;; Invalid: below range
  (should-error (kb-validate-rule-priority -0.1) :type 'kb-type-error)
  
  ;; Invalid: above range
  (should-error (kb-validate-rule-priority 1000.1) :type 'kb-type-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-rule-params ()
  "Test kb-validate-rule-params function."
  (kb-test-setup)
  
  ;; Valid: minimal parameters
  (should (kb-validate-rule-params 
           'human-mortal 
           '((?x is-a human))
           '(?x mortal t)))
  
  ;; Valid: with all optional parameters
  (should (kb-validate-rule-params 
           'human-mortal 
           '((?x is-a human))
           '(?x mortal t)
           500.0
           nil
           'BaseMt))
  
  ;; Invalid: bad name
  (should-error (kb-validate-rule-params nil '((?x is-a human)) '(?x mortal t))
                :type 'kb-rule-error)
  
  ;; Invalid: bad premises
  (should-error (kb-validate-rule-params 'test nil '(?x mortal t))
                :type 'kb-rule-error)
  
  ;; Invalid: bad conclusion
  (should-error (kb-validate-rule-params 'test '((?x is-a human)) nil)
                :type 'kb-rule-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-check-rule ()
  "Test kb-check-rule function."
  (kb-test-setup)
  
  ;; Valid rule check
  (should (kb-check-rule 'test-rule '((?x is-a human)) '(?x mortal t)))
  
  ;; Invalid: will signal error
  (should-error (kb-check-rule nil nil nil) :type 'kb-rule-error)
  
  (kb-test-teardown))

;;; Event Validation Tests

(ert-deftest test-kb-validate-event-type ()
  "Test kb-validate-event-type function."
  (kb-test-setup)
  
  ;; Valid event types
  (should (kb-validate-event-type 'birth))
  (should (kb-validate-event-type 'death))
  (should (kb-validate-event-type 'meeting))
  
  ;; Invalid: nil
  (should-error (kb-validate-event-type nil) :type 'kb-type-error)
  
  ;; Invalid: not a symbol
  (should-error (kb-validate-event-type "birth") :type 'kb-type-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-event-participants ()
  "Test kb-validate-event-participants function."
  (kb-test-setup)
  
  ;; Valid participants
  (should (kb-validate-event-participants '(John)))
  (should (kb-validate-event-participants '(John Mary)))
  
  ;; Invalid: nil
  (should-error (kb-validate-event-participants nil) :type 'kb-type-error)
  
  ;; Invalid: empty list
  (should-error (kb-validate-event-participants '()) :type 'kb-type-error)
  
  ;; Invalid: not a list
  (should-error (kb-validate-event-participants 'John) :type 'kb-type-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-event-duration ()
  "Test kb-validate-event-duration function."
  (kb-test-setup)
  
  ;; Valid: nil (no duration)
  (should (kb-validate-event-duration nil))
  
  ;; Valid: positive numbers
  (should (kb-validate-event-duration 0))
  (should (kb-validate-event-duration 1.5))
  (should (kb-validate-event-duration 100))
  
  ;; Invalid: negative
  (should-error (kb-validate-event-duration -1) :type 'kb-type-error)
  
  ;; Invalid: not a number
  (should-error (kb-validate-event-duration "1") :type 'kb-type-error)
  
  (kb-test-teardown))

;;; Utility Function Tests

(ert-deftest test-kb-validation-toggle ()
  "Test kb-validation-toggle function."
  (kb-test-setup)
  
  ;; Should be enabled initially
  (should kb-validation-enabled)
  
  ;; Toggle off
  (kb-validation-toggle)
  (should-not kb-validation-enabled)
  
  ;; Toggle back on
  (kb-validation-toggle)
  (should kb-validation-enabled)
  
  (kb-test-teardown))

(ert-deftest test-kb-validation-toggle-strict-mode ()
  "Test kb-validation-toggle-strict-mode function."
  (kb-test-setup)
  
  ;; Should be disabled initially
  (should-not kb-validation-strict-mode)
  
  ;; Toggle on
  (kb-validation-toggle-strict-mode)
  (should kb-validation-strict-mode)
  
  ;; Toggle back off
  (kb-validation-toggle-strict-mode)
  (should-not kb-validation-strict-mode)
  
  (kb-test-teardown))

(ert-deftest test-kb-check-fact ()
  "Test kb-check-fact function."
  (kb-test-setup)
  
  ;; Valid fact check
  (should (kb-check-fact 'Socrates 'is-a 'human))
  
  ;; Invalid: will signal error
  (should-error (kb-check-fact nil nil nil) :type 'kb-fact-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-check-microtheory ()
  "Test kb-check-microtheory function."
  (kb-test-setup)
  
  ;; Valid microtheory check
  (should (kb-check-microtheory 'TestMt '(BaseMt)))
  
  ;; Invalid: will signal error
  (should-error (kb-check-microtheory nil nil) :type 'kb-microtheory-error)
  
  (kb-test-teardown))

(ert-deftest test-kb-validate-system ()
  "Test kb-validate-system function."
  (kb-test-setup)
  
  ;; Should return t for valid system
  (let ((result (kb-validate-system)))
    (should result)
    (should (listp result)))
  
  (kb-test-teardown))

(ert-deftest test-kb-validation-show-stats ()
  "Test kb-validation-show-stats function."
  (kb-test-setup)
  
  ;; Should not signal error
  (should (kb-validation-show-stats))
  
  (kb-test-teardown))

;;; Integration Tests

(ert-deftest test-validation-integration-with-assert ()
  "Test that validation is integrated with kb-assert."
  (kb-test-setup)
  
  ;; Valid assertion should succeed
  (should (kb-assert 'Socrates 'is-a 'human))
  
  ;; Invalid assertion should fail with validation error
  (should-error (kb-assert nil 'is-a 'human) :type 'kb-fact-error)
  
  ;; Disable validation and try invalid assertion
  (setq kb-validation-enabled nil)
  (should-error (kb-assert nil 'is-a 'human)) ; Still fails, but different error
  
  (kb-test-teardown))

(ert-deftest test-validation-integration-with-query ()
  "Test that validation is integrated with kb-query."
  (kb-test-setup)
  
  ;; Valid query should succeed
  (kb-assert 'Socrates 'is-a 'human)
  (should (kb-query 'Socrates 'is-a))
  
  ;; Invalid query should fail with validation error
  (should-error (kb-query nil 'is-a) :type 'kb-fact-error)
  
  (kb-test-teardown))

(ert-deftest test-validation-integration-with-create-microtheory ()
  "Test that validation is integrated with kb-create-microtheory."
  (kb-test-setup)
  
  ;; Valid creation should succeed
  (should (kb-create-microtheory 'TestMt 'BaseMt))
  
  ;; Invalid: already exists
  (should-error (kb-create-microtheory 'TestMt 'BaseMt)
                :type 'kb-microtheory-error)
  
  ;; Invalid: bad parent
  (should-error (kb-create-microtheory 'TestMt2 'NonExistent)
                :type 'kb-microtheory-error)
  
  (kb-test-teardown))

;;; Error Recovery Tests

(ert-deftest test-validation-error-recovery ()
  "Test that validation errors provide helpful messages."
  (kb-test-setup)
  
  ;; Test error message quality
  (condition-case err
      (kb-validate-symbol nil)
    (kb-type-error
     (should (listp err))
     (should (stringp (car err)))))
  
  (condition-case err
      (kb-validate-microtheory-name '123Invalid)
    (kb-microtheory-error
     (should (listp err))
     (should (stringp (car err)))))
  
  (kb-test-teardown))

(ert-deftest test-validation-with-custom-depth ()
  "Test validation with custom recursion depth."
  (kb-test-setup)
  
  ;; Set custom depth
  (let ((kb-validation-max-recursion-depth 50))
    (should (kb-validate-list '(1 2 3))))
  
  (kb-test-teardown))

;;; test-kb-validation.el ends here
