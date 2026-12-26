#lang racket/base

;; What the processes that run the project's code have in common. Each is started
;; as `racket script MEGABYTES argument ...`, in the project's directory.

(require json
         racket/contract
         racket/path
         syntax/modread
         pollen/setup)

(provide project-directory
         call-in-limits
         answer-lines
         call-with-source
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

;; Reads a document from `in` and declares it as the module `source`, without
;; running it. `change` can put something else in its place.
(define/contract (declare-document source in [change values])
  (->* (complete-path? input-port?) ((-> syntax? syntax?)) any)
  (port-count-lines! in)
  (define document (with-module-reading-parameterization (λ () (read-syntax source in))))
  (parameterize ([current-module-declare-name (make-resolved-module-path source)])
    (eval (namespace-syntax-introduce (change document)))))
