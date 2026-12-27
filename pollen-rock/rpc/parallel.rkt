#lang racket/base

;; Reading thousands of files on several processors

(require racket/contract
         racket/future
         version/utils)

(provide map/parallel)

;; Half of the processors, but no more than four: people do other things on their machine too
(define threads
  (if (version<=? "8.18" (version)) ; before, all threads shared one processor
      (max 1 (min 4 (quotient (processor-count) 2)))
      1))
(define worthwhile 32) ; starting threads for fewer items takes longer than it saves

;; Like `map`, but `f` runs in several threads at once, so it must not change what others use
(define/contract (map/parallel f items)
  (-> (-> any/c any/c) list? list?)
  (define all (list->vector items))
  (define count (vector-length all))
  (cond
    [(or (= threads 1) (< count worthwhile)) (map f items)]
    [else
     (define results (make-vector count #f))
     (define problem (box #f))
     (define (work first)
       (with-handlers ([(λ (_) #t) (λ (e) (set-box! problem (list e)))])
         (for ([i (in-range first count threads)]) (vector-set! results i (f (vector-ref all i))))))
     (for-each thread-wait (for/list ([first threads]) (thread (λ () (work first)) #:pool 'own)))
     (when (unbox problem) (raise (car (unbox problem))))
     (vector->list results)]))

(module+ test
  (require rackunit
           racket/list)
  (for ([count '(0 1 31 32 33 1000)])
    (check-equal? (map/parallel add1 (range count)) (map add1 (range count))))
  (check-exn #rx"seven" (λ () (map/parallel (λ (n) (when (= n 7) (error "seven")) n) (range 100))))
  (check-true (<= 1 threads 4)))
