#lang racket/base

;; Racket values as the Value of protocol/schema.json, shortened for display

(require json
         racket/contract
         racket/string
         "run.rkt")

(provide encode
         raised-message)

(define max-nodes 200)
(define max-string 1000)

(define/contract (encode v)
  (-> any/c jsexpr?)
  (define nodes-left max-nodes)
  (define (list-value items)
    (let loop ([items items] [done '()])
      (cond
        [(null? items) (hasheq 'kind "list" 'items (reverse done) 'truncated #f)]
        [(<= nodes-left 0) (hasheq 'kind "list" 'items (reverse done) 'truncated #t)]
        [else (loop (cdr items) (cons (enc (car items)) done))])))
  (define (enc v)
    (set! nodes-left (sub1 nodes-left))
    (cond
      [(string? v)
       (define long? (> (string-length v) max-string))
       (hasheq 'kind "string" 'text (if long? (substring v 0 max-string) v) 'truncated long?)]
      [(json-number? v) (hasheq 'kind "number" 'value v)]
      [(boolean? v) (hasheq 'kind "boolean" 'value v)]
      [(symbol? v) (hasheq 'kind "symbol" 'text (symbol->string v))]
      [(void? v) (hasheq 'kind "void")]
      [(list? v) (list-value v)]
      [else (hasheq 'kind "opaque" 'printed (print-short v))]))
  (enc v))

(define/contract (json-number? v)
  (-> any/c boolean?)
  (or (and (exact-integer? v) (< (abs v) (expt 2 53)))
      (and (flonum? v) (< -inf.0 v +inf.0))))

(define/contract (print-short v)
  (-> any/c string?)
  (parameterize ([error-print-width print-width]) (format "~.s" (first-part v))))

(define print-width 200)

;; Enough of a value to fill print-width. Racket walks all of a value before it
;; prints any, which would be slow for each lookup in a large hash.
(define/contract (first-part v)
  (-> any/c any/c)
  (define left (* 2 print-width))
  (let part ([v v])
    (set! left (sub1 left))
    (cond
      [(pair? v) (if (> left 0) (cons (part (car v)) (part (cdr v))) '())]
      [(vector? v) (for/vector ([x (in-vector v)] #:break (<= left 0)) (part x))]
      [(hash? v)
       (define entries
         (for/list ([(key value) (in-hash v)] #:break (<= left 0)) (cons (part key) (part value))))
       (cond
         [(hash-eq? v) (make-immutable-hasheq entries)]
         [(hash-eqv? v) (make-immutable-hasheqv entries)]
         [else (make-immutable-hash entries)])]
      [else v])))

;; Files are named as the editor does, from the project's directory
(define/contract (raised-message e)
  (-> any/c string?)
  (string-replace (if (exn? e) (exn-message e) (print-short e)) (path->string project-directory) ""))
