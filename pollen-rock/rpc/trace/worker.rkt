#lang racket/base

;; Runs Pollen documents and reports what happens, as one JSON object per line on stdout,
;; which build.rkt puts together.
;;
;;   racket worker.rkt MEGABYTES      (current directory: project root)
;;
;; Each line on stdin asks for a run: {"path": ..., "target": ...}. `target` says which of its
;; targets to render a poly source to; null is the first.
;; The process stays, because loading Racket and Pollen takes most of a run, and reads nearly
;; a thousand files. Each run has a namespace of its own, in which the project's code starts anew.
;;
;; It is a process of its own because a document can loop forever, exhaust memory or call
;; (exit). It is not a sandbox: like any Pollen project, the document runs with the user's
;; permissions.

(require json
         racket/contract
         racket/file
         racket/list
         racket/path
         racket/runtime-path
         pollen/setup
         pollen/file
         pollen/render
         "recorder.rkt"
         "render.rkt"
         "run.rkt"
         "values.rkt"
         (only-in "../paths.rkt" page?)
         "../version.rkt")

(define-runtime-path traced-lang "traced-lang.rkt")
(define-runtime-module-path-index recorder "recorder.rkt")

;; ---------------------------------------------------------------- output

(define max-output-bytes (* 4 1024 1024)) ; for recorded calls
(define json-out (current-output-port))
(define output-before 0) ; that of the runs before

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

;; What was raised last and the range of the call that did so, or #f. The calls around it
;; raise the same again.
(define raised #f)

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
    [(raised)
     (define-values (id e position span) (apply values (cdr event)))
     (unless (and raised (eq? (car raised) e))
       (set! raised (cons e (range position span))))
     (send "raised" 'id id 'message (raised-message e))]
    [(truncated) (send "truncated")])
  (< (- (file-position json-out) output-before) max-output-bytes))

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

(define/contract (run-traced source text)
  (-> complete-path? bytes? (values any/c hash?))
  (start-recording!)
  (set! raised #f)
  (set! output-before (file-position json-out))
  (parameterize ([current-report report])
    (run-document source (open-input-bytes text)
                  #:change use-traced-lang
                  ;; This module's recorder, so that the document reports to us
                  #:namespace (fresh-namespace (module-path-index-resolve recorder)))))

;; ---------------------------------------------------------------- main

;; Mistakes in the syntax know their place. For others, it is that of the call that raised them.
(define/contract (error-ranges e source)
  (-> any/c complete-path? (listof range/c))
  (define locations
    (cond
      [(exn:srclocs? e) ((exn:srclocs-accessor e) e)]
      [else '()]))
  (define ranges
    (for/list ([l locations]
               #:when (and (equal? (srcloc-source l) source) (srcloc-position l)))
      (range (srcloc-position l) (or (srcloc-span l) 0))))
  (if (and (null? ranges) raised (eq? (car raised) e))
      (list (cdr raised))
      ranges))

(define/contract (build source target)
  (-> complete-path? (or/c symbol? #f) void?)
  (define text (file->bytes source))
  (send "started" 'version (version-of text))
  (define targets (targets-of source))
  (send "config"
        'commandChar (string (setup:command-char (path-only source)))
        'targets (map symbol->string targets))
  (when (and target (not (memq target targets)))
    (raise-user-error (format "~a is not one of the poly-targets of this source" target)))
  (parameterize ([current-poly-target (target-for source target)])
    (define-values (doc metas) (run-traced source text))
    (define output (->output-path source))
    (cond
      [(setup:external-renderer) (render-to-file source)] ; only Pollen knows how to use it
      [else
       ;; What a preprocessor made has no template, nor has what is no text
       (define page (if (and (page? (path->string source)) (not (bytes? doc))) (apply-template source doc metas) doc))
       (display-to-file page output #:exists 'replace #:mode (if (bytes? page) 'binary 'text))])
    (send "preview"
          'path (path->portable-string (find-relative-path project-directory output))
          'version (version-of (file->bytes output)))))

(define/contract (path->portable-string p)
  (-> path? string?)
  (apply string-append (add-between (map path->string (explode-path p)) "/")))

(define/contract (serve request)
  (-> jsexpr? void?)
  (call-with-source
   (hash-ref request 'path)
   (λ (source)
     (with-handlers ([(λ (e) (not (exn:break? e)))
                      (λ (e)
                        (send "error"
                              'message (raised-message e)
                              'ranges (error-ranges e source)))])
       (define target (hash-ref request 'target))
       (build source (and target (string->symbol target)))
       (send "done")))))

(module+ main
  (for-each-request serve))
