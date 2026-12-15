;;; test-kb-system.el --- Tests for the legacy KB interface
;; -*- lexical-binding: t; -*-

;;; Commentary:

;; Regression tests for legacy fact storage and premise matching.

;;; Code:

(require 'ert)
(require 'kb-system)

(ert-deftest test-kb-system-assert-and-query ()
  "Assertions remain available through the raw-object query API."
  (let ((kb-system-facts nil)
        (kb-system-rules nil))
    (kb-system-assert 'socrates 'is-a 'human)
    (should (equal '(human) (kb-system-query 'socrates 'is-a)))
    (should-not (kb-system-query 'plato 'is-a))))

(ert-deftest test-kb-system-match-variable-binding ()
  "A variable premise returns bindings for matching facts."
  (let ((kb-system-facts nil)
        (kb-system-rules nil))
    (kb-system-assert 'socrates 'is-a 'human)
    (kb-system-assert 'plato 'is-a 'philosopher)
    (should (equal '(((\?who . socrates)))
                   (kb-system-match-premises '((\?who is-a human)))))))

(ert-deftest test-kb-system-match-mixed-constants-and-variables ()
  "Constant fields restrict a match while variable fields bind values."
  (let ((kb-system-facts nil)
        (kb-system-rules nil))
    (kb-system-assert 'socrates 'teaches 'philosophy)
    (kb-system-assert 'plato 'teaches 'ethics)
    (should (equal '(((\?what . philosophy)))
                   (kb-system-match-premises
                    '((socrates teaches \?what)))))))

(ert-deftest test-kb-system-match-joins-premises ()
  "Repeated variables join premises on a consistent value."
  (let ((kb-system-facts nil)
        (kb-system-rules nil))
    (kb-system-assert 'socrates 'is-a 'human)
    (kb-system-assert 'socrates 'likes 'plato)
    (kb-system-assert 'plato 'is-a 'philosopher)
    (kb-system-assert 'plato 'likes 'socrates)
    (should (equal '(((\?y . plato) (\?x . socrates)))
                   (kb-system-match-premises
                    '((\?x is-a human) (\?x likes \?y)))))))

(ert-deftest test-kb-system-match-no-match ()
  "A constant or variable pattern with no matching fact returns no bindings."
  (let ((kb-system-facts nil)
        (kb-system-rules nil))
    (kb-system-assert 'socrates 'is-a 'human)
    (should-not (kb-system-match-premises '((socrates is-a robot))))
    (should-not (kb-system-match-premises '((\?who is-a robot))))))

(provide 'test-kb-system)
;;; test-kb-system.el ends here
