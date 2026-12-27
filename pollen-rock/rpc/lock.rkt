#lang racket/base

;; One change to the project at a time

(require racket/contract)

(provide exclusively)

;; Otherwise two editors could both pass a version check, or a file could be saved to
;; its old path while it is being moved.
(define lock (make-semaphore 1))
(define server-custodian (current-custodian))

;; Does `change` and returns its result. The web server kills the thread of a request
;; when the client leaves, even if it holds a lock, which would then never be free
;; again. So this is done by a thread that is not part of the request.
(define/contract (exclusively change)
  (-> (-> any/c) any/c)
  (define result #f)
  (define problem #f)
  (thread-wait
   (parameterize ([current-custodian server-custodian])
     (thread
      (λ ()
        (with-handlers ([(λ (_) #t) (λ (e) (set! problem (box e)))])
          (set! result (call-with-semaphore lock change)))))))
  (if problem (raise (unbox problem)) result))

(module+ test
  (require rackunit)
  (check-equal? (exclusively (λ () 1)) 1)
  (check-exn #rx"no" (λ () (exclusively (λ () (error "no")))))
  (test-case
   "a client that leaves does not keep the lock"
   (define request (make-custodian))
   (define begun (make-semaphore 0))
   (parameterize ([current-custodian request])
     (thread (λ () (exclusively (λ () (semaphore-post begun) (sleep 0.1))))))
   (semaphore-wait begun)
   (custodian-shutdown-all request)
   (check-not-false (sync/timeout 5 (thread (λ () (exclusively void)))))))
