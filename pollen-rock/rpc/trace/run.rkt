#lang racket/base

;; What the processes that run the project's code have in common. Each is started
;; as `racket script MEGABYTES argument ...`, in the project's directory.

(require json
         racket/contract
         racket/path
         syntax/modread
         pollen/file
         pollen/setup
         (only-in pollen/private/file-utils has-inner-poly-ext?))

(provide project-directory
         call-in-limits
         answer-lines
         call-with-source
         targets-of
         target-for
         declare-document)

(define project-directory (path->directory-path (simplify-path (current-directory))))

;; Keeps the document from using all memory, from ending the process, and from
;; printing into the JSON that we write
(define/contract (call-in-limits run)
  (-> (-> any) any)
  (define megabytes (string->number (vector-ref (current-command-line-arguments) 0)))
  (custodian-limit-memory (current-custodian) (* megabytes 1024 1024))
  (parameterize ([current-output-port (current-error-port)]
                 [exit-handler (λ (code) (error "the document called (exit)"))])
    (run)))

;; Answers each line of JSON on stdin with one on stdout
(define/contract (answer-lines answer)
  (-> (-> jsexpr? jsexpr?) none/c)
  (define json-out (current-output-port))
  (call-in-limits
   (λ ()
     (for ([line (in-lines)])
       (write-json (answer (string->jsexpr line #:null #f)) json-out)
       (newline json-out)
       (flush-output json-out))))
  (exit))

;; Calls `use` with the whole path of a source, set up as Pollen expects it
(define/contract (call-with-source path use)
  (-> string? (-> complete-path? any) any)
  (define source (simplify-path (path->complete-path path project-directory)))
  (parameterize ([current-directory (path-only source)]
                 [current-project-root project-directory])
    (use source)))

;; What a poly source can be rendered to. Other sources have one output, and no choice.
(define/contract (targets-of source)
  (-> complete-path? (listof symbol?))
  (if (has-inner-poly-ext? source) (setup:poly-targets (path-only source)) '()))

;; What `current-poly-target` is while a source is rendered: `wanted` if it is a poly
;; source with that target, or else its first. For others, as in pollen/render, it is
;; told by the output: html for a.html.pm, even if the first of the project is pdf.
(define/contract (target-for source wanted)
  (-> complete-path? (or/c symbol? #f) symbol?)
  (define targets (targets-of source))
  (define extension (path-get-extension (->output-path source)))
  (cond
    [(memq wanted targets) wanted]
    [(pair? targets) (car targets)]
    [extension (string->symbol (substring (bytes->string/utf-8 extension) 1))]
    [else (current-poly-target)]))

;; Reads a document from `in` and declares it as the module `source`, without
;; running it. `change` can put something else in its place.
(define/contract (declare-document source in [change values])
  (->* (complete-path? input-port?) ((-> syntax? syntax?)) any)
  (port-count-lines! in)
  (define document (with-module-reading-parameterization (λ () (read-syntax source in))))
  (parameterize ([current-module-declare-name (make-resolved-module-path source)])
    (eval (namespace-syntax-introduce (change document)))))
