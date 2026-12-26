#lang racket/base

;; Renders pages from text that is not saved, without writing any file.
;;
;;   racket previewer.rkt MEGABYTES      (current directory: project root)
;;
;; For each line on stdin, a document.preview request, it writes one line, the
;; PreviewResult of protocol/schema.json. It stays warm in between: Racket, Pollen
;; and the project's code are loaded once, which is most of the time a build
;; takes. preview.rkt starts another one when the project's code changes.

(require json
         racket/contract
         racket/file
         racket/runtime-path
         pollen/setup
         pollen/file
         pollen/render
         "compile.rkt"
         "run.rkt"
         "values.rkt")

(define-runtime-path page-language "page.rkt")
(define-namespace-anchor anchor)

;; ---------------------------------------------------------------- namespaces

;; What a preview uses that keeps no state of the project's. Loaded once.
(define libraries
  '(racket pollen/setup pollen/core pollen/tag pollen/decode pollen/file pollen/template
    pollen/pagetree pollen/top pollen/private/main-base))

;; Has the project's code compiled
(define warm (make-base-namespace))
(namespace-attach-module (namespace-anchor->empty-namespace anchor) 'pollen/setup warm)
(parameterize ([current-namespace warm])
  (for ([library libraries]) (dynamic-require library #f)))

;; A namespace in which the project's code is compiled but has not run. Its state,
;; such as a counter of footnotes, starts anew for each page.
(define/contract (fresh-namespace modules)
  (-> (listof (or/c path? module-path?)) namespace?)
  (define ns (make-base-empty-namespace))
  (for ([library libraries]) (namespace-attach-module warm library ns))
  (for ([name modules]) (namespace-attach-module-declaration warm name ns))
  (parameterize ([current-namespace ns]) (namespace-require 'racket/base))
  ns)

(define/contract (project-code source)
  (-> complete-path? (listof path?))
  (define files (compile-code-for source))
  (parameterize ([current-namespace warm])
    ;; Only to compile them; running them here does no harm
    (for ([file files]) (dynamic-require file #f)))
  files)

;; ---------------------------------------------------------------- pages

;; -> doc and metas of `text`, run as if it were the contents of `source`
(define/contract (run text source)
  (-> string? complete-path? (values any/c hash?))
  (declare-document source (open-input-string text))
  (values (dynamic-require source pollen-main-export)
          (dynamic-require source pollen-meta-export)))

(define compiled-templates (make-hash))

;; The name of a module that has the compiled template of `source`; see page.rkt
(define/contract (template-module source)
  (-> complete-path? module-path?)
  (define output (->output-path source))
  (define template (or (get-template-for source output)
                       (raise-user-error (format "There is no template for ~a" output))))
  ;; A template can have a source of its own: template.html.p
  (define file (or (get-null-source template) template))
  (hash-ref! compiled-templates (list file (file-or-directory-modify-seconds file))
             (λ ()
               (define name (string->symbol (format "template-~a" (hash-count compiled-templates))))
               ;; Not from the project, so that nothing next to it is found and compiled
               (define copy (make-temporary-file "pollen-rock-~a.html"))
               (copy-file file copy #t)
               (parameterize ([current-namespace warm])
                 (eval `(module ,name (file ,(path->string (simplify-path page-language)))
                          ,(path->string source) ,(path->string copy) result)))
               (delete-file copy)
               `(quote ,name))))

(define marker 'data-pollen-rock-example)

;; Puts an example (see protocol/schema.json) in a document's text, in an element
;; that marks it
(define/contract (with-example text example command-char)
  (-> string? hash? char? string?)
  (define at (hash-ref example 'at))
  (define element
    ;; The expressions are written out because the project may define `div` its own way
    (format "~a`(~a ((~a \"\")) ,@~alist{~a})" command-char (if (hash-ref example 'inline) 'span 'div) marker
            command-char (hash-ref example 'source)))
  (cond
    [at
     (define place (min at (string-length text)))
     (string-append (substring text 0 place) element (substring text place))]
    [else (string-append text "\n\n" element)]))

;; What the example became. It is looked up in the finished document, because
;; `root` may have changed it. A single result comes without the list around it.
(define/contract (find-example doc)
  (-> any/c any/c)
  (define found
    (let search ([x doc])
      (cond
        [(not (pair? x)) #f]
        [(and (list? x) (pair? (cdr x)) (list? (cadr x)) (member (list marker "") (cadr x))) (cddr x)]
        [else (or (search (car x)) (search (cdr x)))])))
  (cond
    [(not found) (void)] ; `root` dropped it
    [(= (length found) 1) (car found)]
    [else found]))

(define/contract (render-page text source)
  (-> string? complete-path? (values any/c string?))
  (define template (template-module source))
  (parameterize ([current-namespace (fresh-namespace (cons template (project-code source)))])
    (define-values (doc metas) (run text source))
    (define page ((dynamic-require template 'result) doc metas))
    (values doc (if (bytes? page) (bytes->string/utf-8 page #\?) page))))

;; ---------------------------------------------------------------- requests

;; When it fails, either the page is broken or the example is. In a broken page
;; the example can still be shown, on an empty one.
(define/contract (preview text source example)
  (-> string? complete-path? hash? jsexpr?)
  (define (result html value error) (hasheq 'html html 'value value 'error error))
  ;; Calls `failed` with a message if the text does not work
  (define (attempt text failed)
    (define page
      (with-handlers ([(λ (e) (not (exn:break? e))) error-text])
        (define-values (doc html) (render-page text source))
        (result html (encode (find-example doc)) (json-null))))
    (if (string? page) (failed page) page))
  (define (add-example text [example example])
    (with-example text example (setup:command-char source)))
  (define (no-result message) (result (json-null) (json-null) message))
  (attempt
   (add-example text)
   (λ (message)
     (define page-problem (hash-ref (attempt text no-result) 'error))
     (if (string? page-problem)
         (hash-update (attempt (add-example "#lang pollen\n" (hash-set example 'at #f)) no-result)
                      'error (λ (example-problem) (if (string? example-problem) example-problem page-problem)))
         (no-result message)))))

;; Without the position, which is one in the text that we put together
(define/contract (error-text e)
  (-> any/c string?)
  (regexp-replace #px"^[^\\s:]+:\\d+:\\d+: " (raised-message e) ""))

(define/contract (respond request)
  (-> jsexpr? jsexpr?)
  (call-with-source
   (hash-ref request 'path)
   (λ (source) (preview (hash-ref request 'text) source (hash-ref request 'example)))))

(module+ main
  (answer-lines respond))
