#lang racket/base

;; Renders pages from text that is not saved, without writing any file.
;;
;;   racket previewer.rkt MEGABYTES PROJECT
;;
;; For each line on stdin, a document.preview request, it writes one line, the
;; PreviewResult of protocol/schema.json. It stays in between, because loading Racket and
;; Pollen takes most of the time.

(require json
         racket/contract
         racket/list
         racket/path
         racket/string
         pollen/setup
         pollen/file
         (only-in pollen/template ->html)
         "render.rkt"
         "run.rkt"
         "values.rkt")

;; ---------------------------------------------------------------- examples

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
  (define-values (result metas) (run-document source (open-input-string text)))
  (define doc (if (markdown-source? source) (gather result) result))
  (define page (apply-template source doc metas))
  (values doc (if (bytes? page) (bytes->string/utf-8 page #\?) page)))

;; ---------------------------------------------------------------- requests

;; When it fails, either the page is broken or the example is. In a broken page
;; the example can still be shown, on an empty one.
(define/contract (preview text source example)
  (-> string? complete-path? hash? jsexpr?)
  (define (result html value error) (hasheq 'html html 'value value 'error error))
  ;; Calls `failed` with a message if the text does not work
  (define (attempt text failed)
    (define page
      (with-handlers ([(λ (e) (not (exn:break? e))) (λ (e) (error-text e source))])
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

;; Without a position in the page, which is one in the text that we put together. One in
;; another file, such as pollen.rkt, says where the mistake is.
(define/contract (error-text e source)
  (-> any/c complete-path? string?)
  (define message (raised-message e))
  (define position (regexp-match #px"^([^\\s:]+):\\d+:\\d+: " message))
  (if (and position (equal? (file-name-from-path (cadr position)) (file-name-from-path source)))
      (substring message (string-length (car position)))
      message))

(define/contract (respond request)
  (-> jsexpr? jsexpr?)
  (call-with-source
   (hash-ref request 'path)
   (λ (source)
     ;; The settings of the project are read here, and there can be a mistake in them
     (with-handlers ([(λ (e) (not (exn:break? e)))
                      (λ (e) (hasheq 'html (json-null) 'value (json-null) 'error (error-text e source)))])
       ;; The editor shows a page, whichever target it renders otherwise
       (parameterize ([current-poly-target (target-for source 'html)])
         (preview (hash-ref request 'text) source (hash-ref request 'example)))))))

(module+ main
  (answer-lines respond))
