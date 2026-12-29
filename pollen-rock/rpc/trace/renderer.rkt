#lang racket/base

;; Renders the pages whose paths come in on stdin, a JSON string per line, and
;; answers each with null, or with a string that says what went wrong.
;;
;;   racket renderer.rkt MEGABYTES PROJECT

(require json
         racket/contract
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
     (λ (source)
       (unless ((setup:omitted-path?) source)
         (compile-code-for source)
         (parameterize ([current-poly-target (target-for source #f)])
           (render-to-file-if-needed source)))))
    (json-null)))

(module+ main
  (answer-lines render))
