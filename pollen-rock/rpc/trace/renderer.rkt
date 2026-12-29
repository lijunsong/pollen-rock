#lang racket/base

;; Renders the pages whose paths come in on stdin, a JSON string per line, and
;; answers each with null, or with a string that says what went wrong. A path is that of a
;; source, which the project can omit, or of an output that someone opens.
;;
;;   racket renderer.rkt MEGABYTES PROJECT

(require json
         racket/contract
         racket/path
         pollen/file
         pollen/render
         pollen/setup
         "compile.rkt"
         "run.rkt"
         "values.rkt")

(define/contract (render path)
  (-> string? jsexpr?)
  (with-handlers ([(λ (e) (not (exn:break? e))) raised-message])
    (call-with-source
     path
     (λ (asked)
       (define source (get-source asked))
       (define target (and (not (equal? asked source)) (path-get-extension asked)))
       (unless (or (not source) (and (equal? asked source) ((setup:omitted-path?) source)))
         (compile-code-for source)
         (parameterize ([current-poly-target (target-for source (and target (string->symbol (substring (bytes->string/utf-8 target) 1))))])
           (render-from-source-or-output-path asked)))))
    (json-null)))

(module+ main
  (answer-lines render))
