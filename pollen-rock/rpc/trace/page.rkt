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
         racket/contract
         racket/splicing
         racket/stxparam
         (except-in pollen/core select select* select-from-doc select-from-metas get-doc get-metas)
         (prefix-in pollen: (only-in pollen/core select select* select-from-doc select-from-metas get-doc get-metas))
         pollen/pagetree
         pollen/private/external/include-template
         pollen/setup
         pollen/template
         pollen/top)

(provide (rename-out [page-module-begin #%module-begin])
         (except-out (all-from-out racket/base) #%module-begin))

;; Templates often say `here` for the page itself, as in (select-from-doc 'body here).
;; Pollen would then read the saved file, so these functions of pollen/core give what
;; was handed over. For all other pages they are the same.
(struct/contract page ([here symbol?] [doc any/c] [metas hash?]))
(define current-page (make-parameter #f))

(define/contract (this-page source)
  (-> any/c (or/c page? #f))
  (define page (current-page))
  (and page (member source (list (page-here page) (symbol->string (page-here page)))) page))

(define/contract (get-doc source)
  (-> any/c any/c)
  (define page (this-page source))
  (if page (page-doc page) (pollen:get-doc source)))

(define/contract (get-metas source)
  (-> any/c hash?)
  (define page (this-page source))
  (if page (page-metas page) (pollen:get-metas source)))

(define/contract (select-from-doc key source)
  (-> any/c any/c any/c)
  (pollen:select-from-doc key (if (this-page source) (get-doc source) source)))

(define/contract (select-from-metas key source)
  (-> any/c any/c any/c)
  (pollen:select-from-metas key (if (this-page source) (get-metas source) source)))

(define/contract (select* key source)
  (-> any/c any/c (or/c list? #f))
  (define page (this-page source))
  (cond
    [page
     (define found (append (or (pollen:select* key (page-metas page)) '())
                           (or (pollen:select-from-doc key (page-doc page)) '())))
     (and (pair? found) found)]
    [else (pollen:select* key source)]))

(define/contract (select key source)
  (-> any/c any/c any/c)
  (define found (select* key source))
  (and found (car found)))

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
                  (parameterize ([current-page (page here doc metas)])
                    ;; allows `require` in a template
                    (splicing-let-syntax ([require (make-rename-transformer #'local-require)])
                      (include-template #:command-char COMMAND-CHAR (file TEMPLATE))))))
              (provide result)))))]))
