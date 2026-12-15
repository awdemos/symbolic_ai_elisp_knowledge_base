;;; kb-system.el --- Knowledge Base System DSL (Legacy Interface) -*- lexical-binding: t; -*-

;; Author: AI Assistant
;; Keywords: ai, knowledge base, ontology
;; Version: 2.0

;;; Commentary:

;; This package provides backward compatibility for the original knowledge base
;; system. For new development, use kb-advanced-system.el which provides
;; the full interface including microtheories, layered inference, non-monotonic
;; reasoning, temporal logic, event reification, debugging tools, query caching,
;; testing framework, RDF/OWL import, and database persistence.

;; The legacy interface supports a simple fact-query-assert API:
;; - kb-system-assert: Add facts
;; - kb-system-query: Query for facts
;; - kb-system-add-rule: Add inference rules
;; - kb-system-match-premises: Match rule premises

;;; Code:

(require 'cl-lib)

;;; Structures

(cl-defstruct (kb-system-fact (:constructor kb-system-fact-create)
                            (:copier nil))
  subject
  predicate
  object)

(cl-defstruct (kb-system-rule (:constructor kb-system-rule-create)
                             (:copier nil))
  name
  premises
  conclusion)

;;; Variables

(defvar kb-system-facts nil
  "Hash table storing all facts in the system.
Keys are (subject predicate) pairs, values are lists of fact structs.")

(defvar kb-system-rules nil
  "List of all inference rules in the system.")

;;; API Functions

;;;###autoload
(defun kb-system-assert (subject predicate object)
  "Assert a fact into the knowledge base.
SUBJECT, PREDICATE and OBJECT define the fact to add."
  (interactive "sAssert fact (s p o): ")
  (unless kb-system-facts
    (setq kb-system-facts (make-hash-table :test 'equal)))
  (let* ((key (cons subject predicate))
         (facts (gethash key kb-system-facts))
         (fact (kb-system-fact-create :subject subject
                                      :predicate predicate
                                      :object object)))
    (puthash key (cons fact facts) kb-system-facts)
    (message "Asserted: (%s %s %s)" subject predicate object)))

;;;###autoload
(defun kb-system-query (subject predicate)
  "Query the knowledge base for facts matching SUBJECT and PREDICATE.
Returns a list of all objects matching the query."
  (interactive "sQuery facts (s p): ")
  (when kb-system-facts
    (let ((key (cons subject predicate)))
      (mapcar #'kb-system-fact-object (gethash key kb-system-facts)))))

;;;###autoload
(defun kb-system-add-rule (name premises conclusion)
  "Add an inference rule to the system.
NAME identifies the rule.
PREMISES are the conditions that must hold.
CONCLUSION is what can be inferred when premises are true."
  (interactive "sAdd rule (s): \nNew rule name: ")
  (push (kb-system-rule-create
         :name name
         :premises premises
         :conclusion conclusion)
        kb-system-rules)
  (message "Added rule: %s" name))

(defun kb-system--variable-p (value)
  "Return non-nil when VALUE is a question-mark-prefixed symbol."
  (and (symbolp value)
       (string-match-p "^?" (symbol-name value))))

(defun kb-system--unify-component (pattern value binding)
  "Unify PATTERN and VALUE with BINDING, returning a success cons or nil."
  (let ((existing (and (kb-system--variable-p pattern)
                       (assq pattern binding))))
    (cond
     ((not (kb-system--variable-p pattern))
      (and (equal pattern value) (cons t binding)))
     (existing
      (and (equal (cdr existing) value) (cons t binding)))
     (t
      (cons t (cons (cons pattern value) binding))))))

(defun kb-system--match-pattern (premise fact binding)
  "Match PREMISE against FACT under BINDING."
  (let ((result (cons t binding))
        (patterns premise)
        (values (list (kb-system-fact-subject fact)
                      (kb-system-fact-predicate fact)
                      (kb-system-fact-object fact))))
    (while (and patterns result)
      (setq result (kb-system--unify-component
                    (pop patterns) (pop values) (cdr result))))
    result))

(defun kb-system-match-premises (premises)
  "Match PREMISES against knowledge in the base, returning possible bindings.
PREMISES is a list of (subject predicate object) patterns or variables.
Returns binding lists containing (variable . value) pairs."
  (let ((bindings '(()))
        (all-facts (kb-system-get-all-facts)))
    (dolist (premise premises)
      (let ((new-bindings nil))
        (dolist (binding bindings)
          (dolist (fact all-facts)
            (let ((match (kb-system--match-pattern premise fact binding)))
              (when match
                (push (cdr match) new-bindings)))))
        (setq bindings (nreverse new-bindings))))
    bindings))

(defun kb-system-get-all-facts ()
  "Get all facts from the knowledge base."
  (let ((all-facts nil))
    (when kb-system-facts
      (maphash (lambda (_key facts)
                  (dolist (fact facts)
                    (push fact all-facts)))
                kb-system-facts))
    (nreverse all-facts)))

(provide 'kb-system)
;;; kb-system.el ends here
