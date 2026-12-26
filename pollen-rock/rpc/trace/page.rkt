#lang racket/base

;; The language of a module that applies a template:
;;
;;   (module name (file ".../page.rkt") SOURCE TEMPLATE result)
;;
;; provides `result`, a function from a document's doc and metas to the page.
;; It is pollen/private/render-helper, except that Pollen reads the document from
;; its file, and here it is handed over: it may not be saved, or not even exist.

(require (for-syntax racket/base
                     syntax/strip-context
                     pollen/private/project
                     pollen/setup)
         racket/splicing
         racket/stxparam
         pollen/core
         pollen/pagetree
         pollen/private/external/include-template
         pollen/setup
         pollen/template
         pollen/top)

(provide (rename-out [page-module-begin #%module-begin])
         (except-out (all-from-out racket/base) #%module-begin))

(define-syntax-parameter doc (λ (stx) (raise-syntax-error #f "only for a template" stx)))
(define-syntax-parameter metas (λ (stx) (raise-syntax-error #f "only for a template" stx)))
(define-syntax-parameter result (λ (stx) (raise-syntax-error #f "only for a template" stx)))

(define-syntax (page-module-begin stx)
  (syntax-case stx ()
    [(_ SOURCE TEMPLATE RESULT-ID)
     (let ([source (syntax->datum #'SOURCE)])
       (with-syntax ([REQUIRES (replace-context #'here (require-directory-require-files source))]
                     [DOC-ID pollen-main-export]
                     [METAS-ID pollen-meta-export]
                     [COMMAND-CHAR (setup:command-char source)])
         #'(#%module-begin
            REQUIRES
            (splicing-syntax-parameterize ([doc (make-rename-transformer #'DOC-ID)]
                                           [metas (make-rename-transformer #'METAS-ID)]
                                           [result (make-rename-transformer #'RESULT-ID)])
              (define (result doc metas)
                (parameterize ([current-pagetree (make-project-pagetree (current-project-root))]
                               [current-metas metas])
                  (define here (path->pagenode (or (select-from-metas pollen-here-path-key metas) 'unknown)))
                  ;; allows `require` in a template
                  (splicing-let-syntax ([require (make-rename-transformer #'local-require)])
                    (include-template #:command-char COMMAND-CHAR (file TEMPLATE)))))
              (provide result)))))]))
