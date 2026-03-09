;;; test-inheritance.el --- Test enhanced microtheory inheritance system
;; -*- lexical-binding: t; -*-

(require 'ert)
(require 'kb-advanced-system)

(ert-deftest test-microtheory-inheritance-basic ()
  "Test basic microtheory inheritance."
  (kb-init)
  
  ;; Test 1: Basic inheritance
  (kb-with-microtheory 'BaseMt
    (kb-add-fact 'socrates 'isa 'human)
    (kb-add-fact 'human 'mortal 'yes))
  
  (kb-with-microtheory 'CommonSenseMt
    (kb-add-fact 'socrates 'wise 'yes)
    (kb-add-fact 'socrates 'mortal 'very-much))  ; shadows parent
  
  (let ((inherited-facts (kb-query-with-inheritance 'socrates 'isa 'CommonSenseMt))
        (shadowed-facts (kb-query-with-inheritance 'socrates 'mortal 'CommonSenseMt)))
    (should inherited-facts)
    (should shadowed-facts)))

(ert-deftest test-microtheory-multiple-inheritance ()
  "Test multiple inheritance with conflict resolution."
  (kb-init)
  
  ;; Test 2: Multiple inheritance with conflict resolution
  (kb-create-microtheory 'PhilosophyMt '(BaseMt) 2 'override)
  (kb-create-microtheory 'GreekMt '(BaseMt) 2 'merge)
  (kb-create-microtheory 'AncientPhilosopherMt (list 'PhilosophyMt 'GreekMt) 4 'merge)
  
  (kb-with-microtheory 'PhilosophyMt
    (kb-add-fact 'socrates 'profession 'philosopher)
    (kb-add-fact 'socrates 'famous 'very))
    
  (kb-with-microtheory 'GreekMt
    (kb-add-fact 'socrates 'nationality 'greek)
    (kb-add-fact 'socrates 'famous 'somewhat))  ; conflict with PhilosophyMt
    
  (kb-with-microtheory 'AncientPhilosopherMt
    (kb-add-fact 'socrates 'period 'ancient))
  
  (let ((chain (kb-get-inheritance-chain 'AncientPhilosopherMt)))
    (should chain)))

(ert-deftest test-microtheory-cycle-detection ()
  "Test cycle detection in microtheory hierarchy."
  (kb-init)
  
  (kb-create-microtheory 'TestMt1 '(BaseMt))
  (kb-create-microtheory 'TestMt2 '(TestMt1))
  
  ;; Test 3: Cycle detection - should prevent cycle
  (should-error (kb-add-parent-microtheory 'BaseMt 'TestMt2)))

(ert-deftest test-microtheory-local-facts ()
  "Test local facts (non-inheritable)."
  (kb-init)
  
  ;; Test 4: Local facts (non-inheritable)
  (kb-with-microtheory 'BaseMt
    (kb-add-fact 'secret 'password '12345 1.0 nil t))  ; local fact
  
  (let ((inherited (kb-query-with-inheritance 'secret 'password 'CommonSenseMt))
        (local (kb-query-in-mt 'secret 'password 'BaseMt)))
    (should local)
    (should-not inherited)))

(ert-deftest test-microtheory-relationships ()
  "Test microtheory relationship queries."
  (kb-init)
  
  ;; Test 7: Microtheory relationships
  (let ((ancestors (kb-get-ancestors 'CommonSenseMt))
        (descendants (kb-get-descendants 'BaseMt))
        (is-ancestor (kb-is-ancestor-p 'BaseMt 'CommonSenseMt)))
    (should ancestors)
    (should descendants)
    (should is-ancestor)))

;;; test-inheritance.el ends here
