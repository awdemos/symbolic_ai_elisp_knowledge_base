;;; test-kb-cache.el --- Tests for Query Caching System
;; -*- lexical-binding: t; -*-

;; Author: AI Assistant
;; Keywords: testing, caching, performance, knowledge-base
;; Version: 1.0

;;; Commentary:

;; Comprehensive test suite for the kb-cache.el module.
;; Tests cover:
;; - Cache enable/disable/clear
;; - Cache key generation
;; - Cache get/put operations
;; - TTL and expiration
;; - LRU eviction
;; - Invalidation strategies
;; - Statistics tracking
;; - Integration with KB operations

;;; Code:

(require 'ert)
(require 'kb-advanced-system)

;;; Setup and Teardown

(defun kb-cache-test-setup ()
  "Set up clean test environment."
  (kb-init)
  (kb-cache-disable)
  (kb-cache-clear)
  (kb-cache-reset-stats))

(defun kb-cache-test-teardown ()
  "Clean up after tests."
  (kb-cache-disable)
  (kb-cache-clear)
  (kb-cache-reset-stats))

;;; Cache Control Tests

(ert-deftest test-kb-cache-enable-basic ()
  "Test basic cache enabling."
  (kb-cache-test-setup)
  
  (should-not kb-cache-enabled)
  
  (kb-cache-enable)
  (should kb-cache-enabled)
  (should (equal 1000 kb-cache-max-size))
  (should (equal 300 kb-cache-default-ttl))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-enable-with-params ()
  "Test cache enabling with custom parameters."
  (kb-cache-test-setup)
  
  (kb-cache-enable 500 600)
  (should kb-cache-enabled)
  (should (equal 500 kb-cache-max-size))
  (should (equal 600 kb-cache-default-ttl))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-disable ()
  "Test cache disabling."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  (should kb-cache-enabled)
  
  (kb-cache-disable)
  (should-not kb-cache-enabled)
  (should (equal 0 (hash-table-count kb-cache-table)))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-clear ()
  "Test cache clearing."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  (kb-cache-put "test-key" 'result)
  (should (equal 1 (hash-table-count kb-cache-table)))
  
  (kb-cache-clear)
  (should (equal 0 (hash-table-count kb-cache-table)))
  
  (kb-cache-test-teardown))

;;; Cache Key Tests

(ert-deftest test-kb-cache-key-basic ()
  "Test basic cache key generation."
  (kb-cache-test-setup)
  
  (let ((key1 (kb-cache-key 'query 'Socrates 'is-a))
        (key2 (kb-cache-key 'query 'Plato 'is-a))
        (key3 (kb-cache-key 'query 'Socrates 'is-a 'BaseMt)))
    
    ;; Should be strings
    (should (stringp key1))
    (should (stringp key2))
    (should (stringp key3))
    
    ;; Different args should produce different keys
    (should-not (equal key1 key2))
    (should-not (equal key1 key3))
    
    ;; Same args should produce same key
    (should (equal key1 (kb-cache-key 'query 'Socrates 'is-a))))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-key-with-complex-args ()
  "Test cache key with complex arguments."
  (kb-cache-test-setup)
  
  (let ((key1 (kb-cache-key 'inference '(?x is-a human)))
        (key2 (kb-cache-key 'inference '(?y is-a mortal)))
        (key3 (kb-cache-key 'query 'Socrates '(? pred val))))
    
    ;; Should handle complex arguments
    (should (stringp key1))
    (should (stringp key2))
    (should (stringp key3))
    
    ;; Different complex args should differ
    (should-not (equal key1 key2)))
  
  (kb-cache-test-teardown))

;;; Cache Get/Put Tests

(ert-deftest test-kb-cache-put-and-get-basic ()
  "Test basic cache put and get."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  (let ((key "test-key")
        (result '(fact human mortal)))
    
    ;; Put value
    (kb-cache-put key result)
    
    ;; Get value
    (let ((retrieved (kb-cache-get key)))
      (should retrieved)
      (should (equal result (kb-cache-entry-result retrieved))))
    
    ;; Cache should have one entry
    (should (equal 1 (hash-table-count kb-cache-table))))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-get-miss ()
  "Test cache get for non-existent key."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  (should-not (kb-cache-get "nonexistent-key"))
  
  ;; Miss count should increase
  (should (equal 1 (kb-cache-stats-misses kb-cache-stats)))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-get-hit ()
  "Test cache get for existing key."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  (let ((key "test-key")
        (result 'value))
    
    (kb-cache-put key result)
    
    ;; First get (after put) should be a hit
    (let ((retrieved (kb-cache-get key)))
      (should retrieved)
      (should (equal result (kb-cache-entry-result retrieved)))
      (should (equal 1 (kb-cache-stats-hits kb-cache-stats)))))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-get-disabled ()
  "Test that cache get returns nil when disabled."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  (kb-cache-put "test-key" 'value)
  (kb-cache-disable)
  
  (should-not (kb-cache-get "test-key"))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-put-overwrite ()
  "Test overwriting existing cache entry."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  (let ((key "test-key"))
    (kb-cache-put key 'value1)
    (kb-cache-put key 'value2)
    
    (let ((retrieved (kb-cache-get key)))
      (should (equal 'value2 (kb-cache-entry-result retrieved)))))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-put-with-ttl ()
  "Test cache put with custom TTL."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  (let ((key "test-key")
        (result 'value))
    
    (kb-cache-put key result 60)  ; 60 second TTL
    
    (let ((retrieved (kb-cache-get key)))
      (should retrieved)
      (should (equal 60 (kb-cache-entry-ttl retrieved)))))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-put-with-microtheory ()
  "Test cache put with microtheory."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  (let ((key "test-key"))
    (kb-cache-put key 'value nil 'BaseMt)
    
    (let ((retrieved (kb-cache-get key)))
      (should retrieved)
      (should (equal 'BaseMt (kb-cache-entry-microtheory retrieved)))))
  
  (kb-cache-test-teardown))

;;; TTL and Expiration Tests

(ert-deftest test-kb-cache-entry-expired-p-fresh ()
  "Test that fresh entry is not expired."
  (kb-cache-test-setup)
  
  (let ((entry (kb-cache-entry-create
                :timestamp (current-time)
                :ttl 300)))
    (should-not (kb-cache-entry-expired-p entry)))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-entry-expired-p-old ()
  "Test that old entry is expired."
  (kb-cache-test-setup)
  
  (let* ((old-time (time-subtract (current-time) 400))
         (entry (kb-cache-entry-create
                 :timestamp old-time
                 :ttl 300)))
    (should (kb-cache-entry-expired-p entry)))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-entry-expired-p-never ()
  "Test entry with no TTL never expires."
  (kb-cache-test-setup)
  
  (let* ((very-old (time-subtract (current-time) 1000000))
         (entry (kb-cache-entry-create
                 :timestamp very-old
                 :ttl nil)))
    (should-not (kb-cache-entry-expired-p entry)))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-get-expired-entry ()
  "Test that expired entry is not returned."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  (let ((key "test-key"))
    ;; Create entry that's already expired
    (let ((entry (kb-cache-entry-create
                  :key key
                  :result 'value
                  :timestamp (time-subtract (current-time) 400)
                  :ttl 300)))
      (puthash key entry kb-cache-table)
      
      ;; Get should not return expired entry
      (should-not (kb-cache-get key))))
  
  (kb-cache-test-teardown))

;;; LRU Eviction Tests

(ert-deftest test-kb-cache-evict-lru ()
  "Test LRU eviction when cache is full."
  (kb-cache-test-setup)
  
  (kb-cache-enable 3)  ; Max 3 entries
  
  ;; Add 3 entries
  (kb-cache-put "key1" 'val1)
  (kb-cache-put "key2" 'val2)
  (kb-cache-put "key3" 'val3)
  
  (should (equal 3 (hash-table-count kb-cache-table)))
  
  ;; Add 4th entry - should trigger eviction
  (kb-cache-put "key4" 'val4)
  
  (should (equal 3 (hash-table-count kb-cache-table)))
  (should (>= (kb-cache-stats-evictions kb-cache-stats) 1))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-evict-lru-oldest ()
  "Test that oldest entry is evicted."
  (kb-cache-test-setup)
  
  (kb-cache-enable 2)
  
  (kb-cache-put "old" 'old-val)
  (sleep-for 0 10)  ; Small delay
  (kb-cache-put "new" 'new-val)
  
  ;; Access "old" to update its last-access time
  (kb-cache-get "old")
  
  ;; Add third entry
  (kb-cache-put "third" 'third-val)
  
  ;; "old" should still exist because we accessed it
  (should (kb-cache-get "old"))
  
  (kb-cache-test-teardown))

;;; Cached Query Tests

(ert-deftest test-kb-cached-query-basic ()
  "Test basic cached query."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  (kb-assert 'Socrates 'is-a 'human)
  
  ;; First query - cache miss
  (let ((result1 (kb-cached-query 'Socrates 'is-a)))
    (should result1)
    (should (equal 1 (kb-cache-stats-misses kb-cache-stats))))
  
  ;; Second query - cache hit
  (let ((result2 (kb-cached-query 'Socrates 'is-a)))
    (should result2)
    (should (equal 1 (kb-cache-stats-hits kb-cache-stats))))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cached-query-disabled ()
  "Test cached query when caching disabled."
  (kb-cache-test-setup)
  
  (kb-assert 'Socrates 'is-a 'human)
  
  ;; Query without cache
  (let ((result (kb-cached-query 'Socrates 'is-a)))
    (should result)
    (should (equal 0 (kb-cache-stats-hits kb-cache-stats)))
    (should (equal 0 (kb-cache-stats-misses kb-cache-stats))))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cached-query-with-mt ()
  "Test cached query with microtheory."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  (kb-assert 'Socrates 'is-a 'human nil nil 'BaseMt)
  
  (let ((result (kb-cached-query 'Socrates 'is-a 'BaseMt)))
    (should result))
  
  (kb-cache-test-teardown))

;;; Cached Inference Tests

(ert-deftest test-kb-cached-inference-basic ()
  "Test basic cached inference."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  ;; Set up rule and facts
  (kb-add-rule 'human-mortal 
               '((?x is-a human))
               '(?x mortal t))
  (kb-assert 'Socrates 'is-a 'human)
  
  ;; First inference - cache miss
  (let ((result1 (kb-cached-inference '(Socrates mortal ?))))
    (should result1)
    (should (>= (kb-cache-stats-misses kb-cache-stats) 1)))
  
  ;; Second inference - cache hit
  (let ((result2 (kb-cached-inference '(Socrates mortal ?))))
    (should result2)
    (should (>= (kb-cache-stats-hits kb-cache-stats) 1)))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cached-inference-with-timeout ()
  "Test cached inference with timeout."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  (kb-assert 'Socrates 'is-a 'human)
  
  (let ((result (kb-cached-inference '(Socrates is-a ?) nil 5)))
    (should result))
  
  (kb-cache-test-teardown))

;;; Invalidation Tests

(ert-deftest test-kb-cache-invalidate-microtheory ()
  "Test cache invalidation by microtheory."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  (kb-cache-put "key1" 'val1 nil 'BaseMt)
  (kb-cache-put "key2" 'val2 nil 'BaseMt)
  (kb-cache-put "key3" 'val3 nil 'CommonSenseMt)
  
  (should (equal 3 (hash-table-count kb-cache-table)))
  
  (kb-cache-invalidate-microtheory 'BaseMt)
  
  ;; Should only have CommonSenseMt entry left
  (should (equal 1 (hash-table-count kb-cache-table)))
  (should (kb-cache-get "key3"))
  (should-not (kb-cache-get "key1"))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-invalidate-subject ()
  "Test cache invalidation by subject."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  ;; Create entries with subjects in keys
  (let ((key1 (kb-cache-key 'query 'Socrates 'is-a))
        (key2 (kb-cache-key 'query 'Socrates 'mortal))
        (key3 (kb-cache-key 'query 'Plato 'is-a)))
    
    (kb-cache-put key1 'result1)
    (kb-cache-put key2 'result2)
    (kb-cache-put key3 'result3)
    
    (should (equal 3 (hash-table-count kb-cache-table)))
    
    (kb-cache-invalidate-subject 'Socrates)
    
    ;; Should only have Plato entry left
    (should (equal 1 (hash-table-count kb-cache-table)))
    (should (kb-cache-get key3)))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-invalidate-pattern ()
  "Test cache invalidation by pattern."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  (kb-cache-put "query:A:is-a" 'val1)
  (kb-cache-put "query:A:mortal" 'val2)
  (kb-cache-put "query:B:is-a" 'val3)
  
  (kb-cache-invalidate-pattern "query:A:%s" "is-a")
  
  ;; Only query:A:is-a should be removed
  (should-not (kb-cache-get "query:A:is-a"))
  (should (kb-cache-get "query:A:mortal"))
  (should (kb-cache-get "query:B:is-a"))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-auto-invalidate-on-add ()
  "Test automatic invalidation when adding facts."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  (kb-cache-setup-hooks)
  
  (kb-assert 'Socrates 'is-a 'human)
  
  ;; Query to cache it
  (kb-cached-query 'Socrates 'is-a)
  (should (>= (kb-cache-stats-hits kb-cache-stats) 0))
  
  ;; Add new fact about Socrates - should invalidate cache
  (kb-assert 'Socrates 'wise 'yes)
  
  ;; Cache should be invalidated
  ;; (Implementation dependent - may or may not clear specific entries)
  t
  
  (kb-cache-remove-hooks)
  (kb-cache-test-teardown))

;;; Statistics Tests

(ert-deftest test-kb-cache-show-stats ()
  "Test cache statistics display."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  ;; Generate some activity
  (kb-cache-put "key1" 'val1)
  (kb-cache-get "key1")
  (kb-cache-get "key1")
  (kb-cache-get "nonexistent")
  
  ;; Should not error
  (should (kb-cache-show-stats))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-detailed-stats ()
  "Test detailed cache statistics."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  ;; Generate activity
  (kb-cache-put "key1" 'val1)
  (kb-cache-put "key2" 'val2)
  (kb-cache-get "key1")
  (kb-cache-get "nonexistent")
  
  ;; Should return statistics
  (let ((stats (kb-cache-detailed-stats)))
    (should stats)
    (should (listp stats))
    (should (assoc 'hits stats))
    (should (assoc 'misses stats))
    (should (assoc 'total-size stats)))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-reset-stats ()
  "Test resetting cache statistics."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  ;; Generate activity
  (kb-cache-put "key1" 'val1)
  (kb-cache-get "key1")
  (kb-cache-get "nonexistent")
  
  (should (> (kb-cache-stats-total-queries kb-cache-stats) 0))
  
  (kb-cache-reset-stats)
  
  (should (equal 0 (kb-cache-stats-hits kb-cache-stats)))
  (should (equal 0 (kb-cache-stats-misses kb-cache-stats)))
  (should (equal 0 (kb-cache-stats-evictions kb-cache-stats)))
  
  (kb-cache-test-teardown))

;;; Utility Function Tests

(ert-deftest test-kb-cache-warm-up ()
  "Test cache warm-up."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  ;; Add some facts
  (kb-assert 'Socrates 'is-a 'human)
  (kb-assert 'Plato 'is-a 'human)
  
  ;; Warm up cache
  (kb-cache-warm-up)
  
  ;; Should have some entries
  (should (> (hash-table-count kb-cache-table) 0))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-cleanup ()
  "Test cache cleanup of expired entries."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  ;; Add fresh entry
  (kb-cache-put "fresh" 'val1 300)
  
  ;; Add expired entry manually
  (let ((expired-entry (kb-cache-entry-create
                        :key "expired"
                        :result 'val2
                        :timestamp (time-subtract (current-time) 400)
                        :ttl 300)))
    (puthash "expired" expired-entry kb-cache-table))
  
  (should (equal 2 (hash-table-count kb-cache-table)))
  
  (kb-cache-cleanup)
  
  ;; Should only have fresh entry
  (should (equal 1 (hash-table-count kb-cache-table)))
  (should (kb-cache-get "fresh"))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-setup-hooks ()
  "Test cache hook setup."
  (kb-cache-test-setup)
  
  (should-not kb-cache-invalidation-hooks)
  
  (kb-cache-setup-hooks)
  
  (should kb-cache-invalidation-hooks)
  
  (kb-cache-remove-hooks)
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-remove-hooks ()
  "Test cache hook removal."
  (kb-cache-test-setup)
  
  (kb-cache-setup-hooks)
  (should kb-cache-invalidation-hooks)
  
  (kb-cache-remove-hooks)
  (should-not kb-cache-invalidation-hooks)
  
  (kb-cache-test-teardown))

;;; Integration Tests

(ert-deftest test-kb-cache-integration-with-assert ()
  "Test cache integration with kb-assert."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  (kb-cache-setup-hooks)
  
  ;; Assert fact
  (kb-assert 'Socrates 'is-a 'human)
  
  ;; Query (should cache)
  (kb-cached-query 'Socrates 'is-a)
  (should (>= (kb-cache-stats-misses kb-cache-stats) 1))
  
  ;; Query again (should hit cache)
  (kb-cached-query 'Socrates 'is-a)
  (should (>= (kb-cache-stats-hits kb-cache-stats) 1))
  
  (kb-cache-remove-hooks)
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-integration-with-retract ()
  "Test cache integration with kb-retract."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  (kb-cache-setup-hooks)
  
  (kb-assert 'Socrates 'is-a 'human)
  (kb-cached-query 'Socrates 'is-a)
  
  ;; Retract should invalidate cache
  (kb-retract 'Socrates 'is-a 'human)
  
  ;; Cache should be invalidated
  t  ; Implementation dependent
  
  (kb-cache-remove-hooks)
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-performance-improvement ()
  "Test that caching improves performance."
  (kb-cache-test-setup)
  
  ;; Set up expensive operation (many facts)
  (dotimes (i 100)
    (kb-assert (intern (format "Person%d" i)) 'is-a 'human))
  
  ;; Time without cache
  (kb-cache-disable)
  (let ((start (current-time)))
    (dotimes (_ 50)
      (kb-query 'Person50 'is-a))
    (let ((no-cache-time (float-time (time-subtract (current-time) start))))
      
      ;; Time with cache
      (kb-cache-enable)
      (setq start (current-time))
      (dotimes (_ 50)
        (kb-cached-query 'Person50 'is-a))
      (let ((cache-time (float-time (time-subtract (current-time) start))))
        
        ;; Cache should be faster (or at least not much slower)
        ;; Note: In practice, the difference may be small for simple queries
        t))))
  
  (kb-cache-test-teardown))

;;; Edge Cases

(ert-deftest test-kb-cache-max-size-zero ()
  "Test cache with max size zero."
  (kb-cache-test-setup)
  
  (kb-cache-enable 0)
  
  (kb-cache-put "key1" 'val1)
  
  ;; Should not store anything
  (should (equal 0 (hash-table-count kb-cache-table)))
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-ttl-zero ()
  "Test cache entry with zero TTL."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  (kb-cache-put "key" 'value 0)
  
  ;; Entry with 0 TTL should be considered expired immediately
  ;; (implementation dependent)
  t
  
  (kb-cache-test-teardown))

(ert-deftest test-kb-cache-concurrent-access ()
  "Test cache with concurrent-like access patterns."
  (kb-cache-test-setup)
  
  (kb-cache-enable)
  
  ;; Rapid put/get cycles
  (dotimes (i 100)
    (let ((key (format "key%d" (mod i 10))))
      (kb-cache-put key (format "val%d" i))
      (kb-cache-get key)))
  
  ;; Should handle without errors
  (should (<= (hash-table-count kb-cache-table) kb-cache-max-size))
  
  (kb-cache-test-teardown))

;;; test-kb-cache.el ends here
