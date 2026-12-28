#lang racket/base

;; Run-time half of tracing: wraps a function so that calling it reports the
;; arguments, then the result or the error. See traced-lang.rkt.

(require racket/contract)

(provide trace-proc
         start-recording!
         recording?
         current-report)

;; Receives one of
;;   (list 'call id name position span keywords+values args)
;;   (list 'return id values)
;;   (list 'raised id exn position span)
;;   (list 'truncated)
;; and returns #f to ask for no further calls.
(define current-report (make-parameter void))

(define max-calls 2000)
(define next-id 0)
(define recording? #t) ; traced-lang.rkt skips trace-proc once this is #f

(define/contract (report . event)
  (->* () #:rest list? void?)
  (unless ((current-report) event)
    (stop-recording!)))

(define/contract (start-recording!)
  (-> void?)
  (set! next-id 0)
  (set! recording? #t))

(define/contract (stop-recording!)
  (-> void?)
  (when recording?
    (set! recording? #f)
    ((current-report) '(truncated))
    (void)))

(define/contract (trace-proc f source-name position span)
  (-> any/c string? exact-positive-integer? exact-nonnegative-integer? any/c)
  (cond
    [(not (procedure? f)) f] ; Racket will raise its usual error
    [else
     (define name (if (symbol? (object-name f)) (symbol->string (object-name f)) source-name))
     (make-keyword-procedure
      (λ (kws kw-args . args)
        (when (>= next-id max-calls) (stop-recording!))
        (cond
          [recording?
           (define id next-id)
           (set! next-id (add1 id))
           (report 'call id name position span (map cons kws kw-args) args)
           (call-with-values
            (λ ()
              (with-handlers ([(λ (e) #t) (λ (e) (report 'raised id e position span) (raise e))])
                (keyword-apply f kws kw-args args)))
            (λ results
              (report 'return id results)
              (apply values results)))]
          [else (keyword-apply f kws kw-args args)])))]))
