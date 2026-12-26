#lang racket/base

;; Prints what Pollen's own reader makes of documents, for parser.test.ts.
;; stdin: a JSON list of texts. stdout: for each, either {"error": message} or a
;; list of commands {"range": [from, to], "datums": n or null, "body": boolean}.

(require json racket/contract scribble/reader)

(define read-document (make-at-reader #:command-char #\◊ #:syntax? #t #:inside? #t))

(define/contract (commands stx)
  (-> syntax? (listof jsexpr?))
  (define found '())
  (let loop ([v stx])
    (when (syntax? v)
      (define form (syntax-property v 'scribble))
      ;; ◊"text" is marked as a form too, but it is only a way to quote text
      (when (and (pair? form) (eq? (car form) 'form) (not (string? (syntax-e v))))
        (define from (sub1 (syntax-position v)))
        (set! found (cons (hasheq 'range (list from (+ from (syntax-span v)))
                                  'datums (or (cadr form) (json-null))
                                  'body (and (caddr form) #t))
                          found))))
    (define e (if (syntax? v) (syntax-e v) v))
    (cond [(pair? e) (loop (car e)) (loop (cdr e))]
          [(vector? e) (for ([x e]) (loop x))]
          [(box? e) (loop (unbox e))]
          [(hash? e) (for ([x (in-hash-values e)]) (loop x))]))
  found)

(write-json
 (for/list ([text (read-json)])
   (with-handlers ([exn:fail:read? (λ (e) (hasheq 'error (exn-message e)))])
     (define in (open-input-string text))
     (port-count-lines! in)
     (commands (read-document 'test in)))))
