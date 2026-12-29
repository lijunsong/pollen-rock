#lang racket/base

;; Renders pages to their files, in a process that stays warm

(require racket/contract
         racket/runtime-path
         "paths.rkt"
         "process.rkt"
         "../config.rkt"
         ;; run by path below; this makes raco compile it with the server
         (for-label "trace/renderer.rkt"))

(provide output?
         render-page
         stop-renderer)

(define-runtime-path renderer-script "trace/renderer.rkt")
(define renderer (make-keeper renderer-script))

;; Whether a file is made from a source next to it, going by their names. Pollen can tell too,
;; but runs the project's code for that. So every name counts as a target of a poly source; the
;; process knows better.
(define/contract (output? file)
  (-> complete-path? boolean?)
  (define-values (directory name _) (split-path file))
  (and (path? directory)
       (path? name)
       (directory-exists? directory)
       (not (directory-exists? file))
       (let ([target (cond [(regexp-match #rx"[^.]+$" (path->string name)) => values] [else '()])])
         (hash-has-key? (output-names (map path->string (directory-list directory)) target) (path->string name)))))

;; Renders a source, or the output that `path` names, if that is not up to date. Returns what
;; went wrong, or #f.
(define/contract (render-page path)
  (-> path-string? (or/c string? #f))
  (define reply (ask renderer (if (path? path) (path->string path) path) (build-seconds)))
  (cond
    [(failure? reply) (failure-message reply (build-seconds))]
    [else (and (string? reply) reply)]))

;; Ends what it does now. The next page gets a new process.
(define/contract (stop-renderer)
  (-> void?)
  (stop-keeper renderer))

(module+ test
  (require rackunit
           racket/file)

  (define root (simplify-path (make-temporary-directory)))
  (define (at name) (build-path root name))
  (define (put name text) (make-parent-directory* (at name)) (display-to-file text (at name) #:exists 'truncate))
  (define (render name) (parameterize ([current-directory root]) (render-page name)))
  (define (content name) (and (file-exists? (at name)) (file->string (at name))))

  (put "pollen.rkt" "#lang racket/base
(require pollen/setup)
(provide which)
(module setup racket/base (provide poly-targets omitted-path?)
  (define poly-targets '(txt html))
  (define (omitted-path? path) (regexp-match? #rx\"omitted\" path)))
(define (which) (symbol->string (current-poly-target)))")
  (put "template.html.p" "html ◊(->html doc)")
  (put "template.txt.p" "txt ◊(cadr doc)")
  (put "page.html.pm" "#lang pollen\n◊which[]")
  (put "sub/many.poly.pm" "#lang pollen\n◊which[]")
  (put "style.css.pp" "#lang pollen\n◊(+ 1 2)")
  (put "picture.png" "")

  (test-case
   "whether a file is made from a source"
   (define (check-names expected . names)
     (for ([name names]) (check-equal? (output? (at name)) expected name)))
   (check-names #t "page.html" "style.css" "sub/many.html" "sub/many.txt" "sub/many.other")
   (check-names #f "picture.png" "page.html.pm" "page" "page.txt" "missing.html" "missing/page.html" "sub")
   (check-false (output? root)))

  (test-case
   "renders a source, or an output by its name"
   (check-false (render "style.css.pp"))
   (check-equal? (content "style.css") "3")
   (check-false (render (at "page.html")))
   (check-equal? (content "page.html") "html <root>html</root>")
   (check-false (render "sub/many.html"))
   (check-equal? (content "sub/many.html") "html <root>html</root>")
   (check-false (content "sub/many.txt"))
   (check-false (render "sub/many.poly.pm"))
   (check-equal? (content "sub/many.txt") "txt txt")
   (check-false (render "sub/many.other"))
   (check-false (content "sub/many.other")))

  (test-case
   "a page that the project omits is only rendered for those who open it"
   (put "omitted.html.pm" "#lang pollen\nhi")
   (check-false (render "omitted.html.pm"))
   (check-false (content "omitted.html"))
   (check-false (render "omitted.html"))
   (check-equal? (content "omitted.html") "html <root>hi</root>"))

  (test-case
   "says what went wrong, and renders it when it is corrected"
   (put "bad.html.pm" "#lang pollen\n◊(error \"boom\")")
   (check-equal? (render "bad.html") "boom")
   (put "bad.html.pm" "#lang pollen\n◊(exit)")
   (check-equal? (render "bad.html") "the document called (exit)")
   (put "bad.html.pm" "#lang pollen\n◊(let loop () (loop))")
   (parameterize ([build-seconds 1]) (check-regexp-match "^Stopped after" (render "bad.html")))
   (put "bad.html.pm" "#lang pollen\nfine")
   (check-false (render "bad.html"))
   (check-equal? (content "bad.html") "html <root>fine</root>"))

  (stop-renderer)
  (delete-directory/files root))
