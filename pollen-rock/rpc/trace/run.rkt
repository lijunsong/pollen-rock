#lang racket/base

;; What the processes that run the project's code have in common. Each is started
;; as `racket script MEGABYTES PROJECT`, outside the project (see started-in.rkt).

(require json
         racket/contract
         racket/match
         racket/path
         syntax/modread
         pollen/file
         pollen/setup
         (only-in pollen/private/file-utils has-inner-poly-ext?)
         ;; for `fresh-namespace`
         (only-in racket) (only-in pollen/core) (only-in pollen/tag) (only-in pollen/decode) (only-in pollen/template)
         (only-in pollen/pagetree) (only-in pollen/top) (only-in pollen/private/main-base))

(provide project-directory
         answer-lines
         for-each-request
         call-with-source
         targets-of
         target-for
         declare-document
         fresh-namespace)

(define-namespace-anchor anchor)

;; A namespace for one run. The project's code starts anew in it, and with that its state,
;; such as a counter of footnotes. What documents use that keeps no such state is there
;; already, loaded once with this process, and so is `shared`.
(define/contract (fresh-namespace . shared)
  (->* () #:rest (listof resolved-module-path?) namespace?)
  (define ns (make-base-empty-namespace))
  (define loaded (namespace-anchor->empty-namespace anchor))
  (for ([module (append '(racket pollen/setup pollen/core pollen/tag pollen/decode pollen/file pollen/template
                          pollen/pagetree pollen/top pollen/private/main-base)
                        shared)])
    (namespace-attach-module loaded module ns))
  (parameterize ([current-namespace ns]) (namespace-require 'racket/base))
  ns)

;; The current directory is in it only while a source is used (`call-with-source`)
(define project-directory
  (match (current-command-line-arguments)
    [(vector _ project) (path->directory-path (simplify-path (string->path project)))]
    [_ (current-directory)])) ; `raco test` loads this without a project
(current-directory-for-user project-directory) ; from which Racket names files in its messages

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
  (for-each-request
   (λ (request)
     (write-json (answer request) json-out)
     (newline json-out)
     (flush-output json-out))))

;; Calls `serve` with each line of JSON on stdin, as if each had a process of its own: what
;; the project's code loads, sets or starts, such as threads, is gone with its request. A
;; document that reads input gets nothing.
(define/contract (for-each-request serve)
  (-> (-> jsexpr? any) none/c)
  (define requests (current-input-port))
  (call-in-limits
   (λ ()
     (for ([line (in-lines requests)])
       (define its-custodian (make-custodian))
       (define served? #f)
       (parameterize ([current-custodian its-custodian]
                      [current-namespace (fresh-namespace)]
                      [current-environment-variables (environment-variables-copy (current-environment-variables))]
                      [current-input-port (open-input-bytes #"")])
         ;; In a thread, because parameters that are set, and not parameterized, are those of the thread
         (thread-wait (thread (λ () (serve (string->jsexpr line #:null #f)) (set! served? #t)))))
       (custodian-shutdown-all its-custodian)
       #:break (not served?) ; it ended its own thread, so nobody would be told
       (void))))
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
    [else (car (setup:poly-targets (path-only source)))]))

;; Reads a document from `in` and declares it as the module `source`, without
;; running it. `change` can put something else in its place.
(define/contract (declare-document source in [change values])
  (->* (complete-path? input-port?) ((-> syntax? syntax?)) any)
  (port-count-lines! in)
  (define document (with-module-reading-parameterization (λ () (read-syntax source in))))
  (parameterize ([current-module-declare-name (make-resolved-module-path source)])
    (eval (namespace-syntax-introduce (change document)))))
