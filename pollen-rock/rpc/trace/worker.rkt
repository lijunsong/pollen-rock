#lang racket/base

;; Runs one Pollen document and reports what happened, one JSON object per line
;; on stdout: the BuildEvents of protocol/schema.json, without "seq".
;;
;;   racket worker.rkt MEGABYTES PATH [TARGET]      (current directory: project root)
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
         pollen/setup
         pollen/file
         pollen/render
         "compile.rkt"
         "recorder.rkt"
         "run.rkt"
         "values.rkt"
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
  ;; share this module's recorder, so that the document reports to us, and Pollen's
  ;; settings, so that it can ask for the target
  (for ([shared (list (module-path-index-resolve recorder) 'pollen/setup)])
    (namespace-attach-module (namespace-anchor->empty-namespace anchor) shared ns))
  (parameterize ([current-namespace ns]
                 [current-directory (path-only source)]
                 [current-report report])
    (call-with-input-file source (λ (in) (declare-document source in use-traced-lang)))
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

;; `target`: which of its targets to render a poly source to; #f is the first
(define/contract (build source target)
  (-> complete-path? (or/c symbol? #f) void?)
  (send "started" 'version (version-of (file->bytes source)))
  (define targets (targets-of source))
  (send "config"
        'commandChar (string (setup:command-char (path-only source)))
        'targets (map symbol->string targets))
  (when (and target (not (memq target targets)))
    (raise-user-error (format "~a is not one of the poly-targets of this source" target)))
  (parameterize ([current-poly-target (target-for source target)])
    (compile-code-for source)
    (run-traced source)
    (render-to-file-if-needed source)
    (send "preview" 'output
          (path->portable-string
           (find-relative-path (simplify-path (current-directory)) (->output-path source))))))

(define/contract (path->portable-string p)
  (-> path? string?)
  (apply string-append (add-between (map path->string (explode-path p)) "/")))

(module+ main
  (define arguments (cdr (vector->list (current-command-line-arguments))))
  (define source (simplify-path (path->complete-path (first arguments))))
  (define target (and (pair? (rest arguments)) (string->symbol (second arguments))))
  (call-in-limits
   (λ ()
     (with-handlers ([(λ (e) (not (exn:break? e)))
                      (λ (e)
                        (send "error" 'reason "document"
                              'message (raised-message e)
                              'ranges (error-ranges e source)))])
       (build source target)
       (send "done"))))
  (exit)) ; even if the document left threads running
