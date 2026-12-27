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
         racket/list
         racket/match
         racket/path
         racket/runtime-path
         racket/string
         pollen/setup
         pollen/file
         (only-in pollen/core select-from-metas)
         (only-in pollen/private/file-utils find-upward-from)
         (only-in pollen/template ->html)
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

;; The name of a module that has the compiled template of `source`; see page.rkt
(define/contract (template-module source metas)
  (-> complete-path? hash? module-path?)
  (define template (template-for source metas))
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
(define/contract (with-example text example source)
  (-> string? hash? complete-path? string?)
  (define at (hash-ref example 'at))
  (define command (hash-ref example 'source))
  (define command-char (setup:command-char source))
  (define element
    (cond
      ;; The expressions are written out because the project may define `div` its own way
      [(not (markdown-source? source))
       (format "~a`(~a ((~a \"\")) ,@~alist{~a})" command-char (if (hash-ref example 'inline) 'span 'div) marker
               command-char command)]
      ;; Of what commands give, Pollen makes one text, and of that, read as Markdown,
      ;; the X-expression `doc`. So the element has to be text here
      [(hash-ref example 'inline) (format "<span ~a=\"\">~a</span>" marker command)]
      ;; In a block of HTML, Markdown is not read. `gather` puts these around the example.
      [else (format "\n\n<div ~a=\"\"></div>\n\n~a\n\n<div ~a=\"end\"></div>\n\n" marker command marker)]))
  (cond
    [at
     (define place (min at (string-length text)))
     (string-append (substring text 0 place) element (substring text place))]
    [else (string-append text "\n\n" element)]))

;; Whether `x` is an element that marks an example, or the end of one
(define/contract (marked? x [value ""])
  (->* (any/c) (string?) boolean?)
  (and (list? x) (pair? x) (pair? (cdr x)) (list? (cadr x)) (member (list marker value) (cadr x)) #t))

;; Moves what is between the two marks of a Markdown example into the first
(define/contract (gather x)
  (-> any/c any/c)
  (cond
    [(not (list? x)) x]
    [else
     (define-values (before rest) (splitf-at x (λ (item) (not (marked? item)))))
     (define-values (inside after) (splitf-at (if (pair? rest) (cdr rest) '()) (λ (item) (not (marked? item "end")))))
     (if (pair? after)
         (append before (list (append (car rest) inside)) (cdr after))
         (map gather x))]))

;; What the example became. It is looked up in the finished document, because
;; `root` may have changed it. A single result comes without the list around it.
(define/contract (find-example doc)
  (-> any/c any/c)
  (define found (find-marked doc))
  (cond
    [(not found) (void)] ; `root` dropped it
    [(= (length found) 3) (third found)]
    [else (cddr found)]))

(define/contract (find-marked x)
  (-> any/c (or/c list? #f))
  (cond
    [(not (pair? x)) #f]
    [(marked? x) x]
    [else (or (find-marked (car x)) (find-marked (cdr x)))]))

;; Not every template shows the document, or in a way that we can follow. The example
;; is then put at the end of the page, where at least its styles apply.
(define/contract (with-example-shown html doc)
  (-> string? any/c string?)
  (define example (find-marked doc))
  (cond
    [(or (not example) (string-contains? html (symbol->string marker))) html]
    [else
     (define end (regexp-match-positions #rx"(?i:</body *>)" html))
     (define at (if end (caar end) (string-length html)))
     (string-append (substring html 0 at) (->html example) (substring html at))]))

(define/contract (render-page text source)
  (-> string? complete-path? (values any/c string?))
  (define code (project-code source))
  (define-values (result metas)
    (parameterize ([current-namespace (fresh-namespace code)])
      (run text source)))
  ;; Which template it is, only the page can say. Pollen too hands it over as data, to
  ;; a template that does not see what the page did to variables of the project.
  (define template (template-module source metas))
  (parameterize ([current-namespace (fresh-namespace (cons template code))])
    (define doc (if (markdown-source? source) (gather result) result))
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
        (result (with-example-shown html doc) (encode (find-example doc)) (json-null))))
    (if (string? page) (failed page) page))
  (define (add-example text [example example])
    (with-example text example source))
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
   (λ (source)
     ;; The editor shows a page, whichever target it renders otherwise
     (parameterize ([current-poly-target (target-for source 'html)])
       (preview (hash-ref request 'text) source (hash-ref request 'example))))))

(module+ main
  (answer-lines respond))
