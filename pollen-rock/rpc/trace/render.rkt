#lang racket/base

;; Renders a document as Pollen does, but in a process that stays, from a text that need
;; not be saved, and without Pollen's cache. That knows only some of the files that a page
;; depends on. So what comes out is always as new as the files are.

(require racket/contract
         racket/file
         racket/match
         racket/path
         racket/runtime-path
         pollen/setup
         pollen/file
         (only-in pollen/core select-from-metas)
         (only-in pollen/private/file-utils find-upward-from)
         "compile.rkt"
         (only-in "page.rkt") ; loaded with this process
         "run.rkt")

(provide run-document
         apply-template)

(define-runtime-module-path-index page-language "page.rkt")

;; -> doc and metas of a document that is read from `in` as if it were the file `source`.
;; `change` can put something else in the place of what was read. `namespace`: where it runs.
(define/contract (run-document source in #:change [change values] #:namespace [namespace (fresh-namespace)])
  (->* (complete-path? input-port?) (#:change (-> syntax? syntax?) #:namespace namespace?) (values any/c hash?))
  (compile-code-for source)
  (parameterize ([current-namespace namespace]
                 [current-directory (path-only source)])
    (declare-document source in change)
    (values (dynamic-require source pollen-main-export (λ () ""))
            (dynamic-require source pollen-meta-export (λ () (hasheq))))))

;; -> the page. As in Pollen, the template does not see what the document did to variables
;; of the project.
(define/contract (apply-template source doc metas)
  (-> complete-path? any/c hash? (or/c string? bytes?))
  (define language (module-path-index-resolve page-language))
  (parameterize ([current-namespace (fresh-namespace language)])
    (define template (template-for source metas))
    ;; Not from the project, so that nothing next to it is found and compiled
    (define copy (make-temporary-file "pollen-rock-~a.html"))
    ;; A template can have a source, such as template.html.p. As Pollen does, this takes its
    ;; text as it is, also that of a template.html.pp.
    (copy-file (or (get-preproc-source template) (get-null-source template) template) copy #t)
    (dynamic-wind
     void
     (λ ()
       (eval `(module page (file ,(path->string (resolved-module-path-name language)))
                ,(path->string source) ,(path->string copy) result))
       ((dynamic-require ''page 'result) doc metas))
     (λ () (delete-file copy)))))

;; The template that a page with these metas uses. `get-template-for` of Pollen finds
;; it in the same way, but takes the metas from the saved page, which may be broken.
(define/contract (template-for source metas)
  (-> complete-path? hash? path?)
  (define output (->output-path source))
  (define extension (path-get-extension output))
  (define (name-with prefix) (path-add-extension (format "~a" prefix) extension #"."))
  (define chosen
    (match (select-from-metas pollen-template-meta-key metas)
      [(? list? names) (findf (λ (name) (equal? (path-get-extension (format "~a" name)) extension)) names)]
      [name name]))
  ;; A template can also be made from a source of its own
  (define (exists? path) (or (file-exists? path) (ormap (λ (source-of) (source-of path)) (list get-preproc-source get-null-source))))
  (define (usable path) (and path (exists? path) path))
  (or (usable (and chosen (build-path (path-only source) (format "~a" chosen))))
      (and extension
           (or (find-upward-from source (name-with pollen-template-prefix) exists?)
               (usable (build-path (current-server-extras-path) (name-with pollen-fallback-template-prefix)))))
      (raise-user-error (format "There is no template for ~a" output))))
