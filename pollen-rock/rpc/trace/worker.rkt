#lang racket/base

;; Runs one Pollen document and reports what happened, one JSON object per line
;; on stdout: the BuildEvents of protocol/schema.json, without "seq".
;;
;;   racket worker.rkt PATH MEGABYTES      (current directory: project root)
;;
;; This is a process of its own because a document can loop forever, exhaust
;; memory or call (exit). It is not a sandbox: like any Pollen project, the
;; document runs with the user's permissions.

(require json
         racket/contract
         racket/file
         racket/list
         racket/path
         racket/runtime-path
         syntax/modread
         pollen/setup
         pollen/file
         pollen/render
         "recorder.rkt"
         "../version.rkt")

(define-runtime-path traced-lang "traced-lang.rkt")
(define-runtime-module-path-index recorder "recorder.rkt")
(define-namespace-anchor anchor)

;; ---------------------------------------------------------------- output

(define max-output-bytes (* 4 1024 1024)) ; for recorded calls
(define json-out (current-output-port))

(define/contract (send type . fields)
  (->* (string?) #:rest (listof (or/c symbol? jsexpr?)) void?)
  (write-json (apply hasheq 'type type fields) json-out)
  (newline json-out)
  (flush-output json-out))

;; ---------------------------------------------------------------- values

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

;; Range in protocol/schema.json
(define range/c (list/c exact-nonnegative-integer? exact-nonnegative-integer?))

(define/contract (range position span)
  (-> exact-positive-integer? exact-nonnegative-integer? range/c)
  (list (sub1 position) (+ (sub1 position) span)))

;; ---------------------------------------------------------------- tracing

(define/contract (report event)
  (-> (cons/c symbol? list?) boolean?)
  (case (car event)
    [(call)
     (define-values (id name position span kws args) (apply values (cdr event)))
     (send "call" 'id id 'name name 'range (range position span)
           'args (map encode args)
           'kwargs (for/list ([kw kws])
                     (hasheq 'name (keyword->string (car kw)) 'value (encode (cdr kw)))))]
    [(return) (send "return" 'id (second event) 'values (map encode (third event)))]
    [(raised) (send "raised" 'id (second event) 'message (raised-message (third event)))]
    [(truncated) (send "truncated")])
  (< (file-position json-out) max-output-bytes))

(define/contract (raised-message e)
  (-> any/c string?)
  (if (exn? e) (exn-message e) (print-short e)))

;; The reader wraps a document in a module written in pollen/private/main-base.
;; Put our language in its place.
(define/contract (use-traced-lang stx)
  (-> syntax? syntax?)
  (let loop ([v stx])
    (cond
      [(syntax? v) (datum->syntax v (loop (syntax-e v)) v v)]
      [(pair? v) (cons (loop (car v)) (loop (cdr v)))]
      [(eq? v 'pollen/private/main-base) `(file ,(path->string (simplify-path traced-lang)))]
      [else v])))

(define/contract (run-traced source)
  (-> complete-path? void?)
  (define ns (make-base-namespace))
  ;; share this module's recorder, so that the document reports to us
  (namespace-attach-module (namespace-anchor->empty-namespace anchor)
                           (module-path-index-resolve recorder) ns)
  (parameterize ([current-namespace ns]
                 [current-directory (path-only source)]
                 [current-report report])
    (define stx
      (with-module-reading-parameterization
        (λ ()
          (call-with-input-file source
            (λ (in) (port-count-lines! in) (read-syntax source in))))))
    (parameterize ([current-module-declare-name (make-resolved-module-path source)])
      (eval (namespace-syntax-introduce (use-traced-lang stx))))
    (dynamic-require source #f)))

;; ---------------------------------------------------------------- main

(define/contract (error-ranges e source)
  (-> any/c complete-path? (listof range/c))
  (define locations
    (cond
      [(exn:srclocs? e) ((exn:srclocs-accessor e) e)]
      [else '()]))
  (for/list ([l locations]
             #:when (and (equal? (srcloc-source l) source) (srcloc-position l)))
    (range (srcloc-position l) (or (srcloc-span l) 0))))

(define/contract (build source)
  (-> complete-path? void?)
  (send "started" 'version (version-of (file->bytes source)))
  (parameterize ([current-directory (path-only source)])
    (send "config" 'commandChar (string (setup:command-char))))
  (run-traced source)
  (render-to-file-if-needed source)
  (send "preview" 'output
        (path->portable-string
         (find-relative-path (simplify-path (current-directory)) (->output-path source)))))

(define/contract (path->portable-string p)
  (-> path? string?)
  (apply string-append (add-between (map path->string (explode-path p)) "/")))

(module+ main
  (define-values (path megabytes)
    (vector->values (current-command-line-arguments)))
  (define source (simplify-path (path->complete-path path)))
  (custodian-limit-memory (current-custodian) (* (string->number megabytes) 1024 1024))
  (parameterize ([current-output-port (current-error-port)] ; keep prints out of the JSON
                 [exit-handler (λ (code) (error "the document called (exit)"))])
    (with-handlers ([(λ (e) (not (exn:break? e)))
                     (λ (e)
                       (send "error" 'reason "document"
                             'message (raised-message e)
                             'ranges (error-ranges e source)))])
      (build source)
      (send "done")))
  (exit)) ; even if the document left threads running
