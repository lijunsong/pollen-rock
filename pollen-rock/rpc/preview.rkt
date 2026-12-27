#lang racket/base

;; document.preview: renders text that is not saved, in a process that stays warm

(require json
         racket/contract
         racket/file
         racket/runtime-path
         "errors.rkt"
         "files.rkt"
         "index.rkt"
         "process.rkt"
         "watch.rkt"
         "../config.rkt"
         "../guard.rkt"
         ;; run by path below; this makes raco compile them with the server
         (for-label "trace/previewer.rkt" "trace/page.rkt"))

(provide document-preview
         example?
         stop-previewer)

(define-runtime-path previewer-script "trace/previewer.rkt")

;; People wait for this while they type
(define preview-seconds 10)

;; Example in protocol/schema.json
(define/contract (example? v)
  (-> any/c boolean?)
  (and (hash? v)
       (= (hash-count v) 3)
       (string? (hash-ref v 'source #f))
       (or (not (hash-ref v 'at 'missing)) (exact-nonnegative-integer? (hash-ref v 'at)))
       (boolean? (hash-ref v 'inline 'missing))))

;; Shows an example in a page: `path`, or if that is not one, any that uses the same
;; code. The text is that of `edit`, as in file.write, or as it is on disk if that is #f.
(define/contract (document-preview path base-version edit example)
  (-> project-path/c (or/c string? #f) (or/c edit? #f) example? jsexpr?)
  (define page (page-like (project-index (look)) path))
  (unless page (fail 'not_buildable "There is no page yet that could use it."))
  (define text
    (cond [edit (text-after page base-version edit)]
          [(file-exists? page) (file->string page)]
          [else ""]))
  (define reply (make-channel))
  (thread-send (current-keeper) (cons reply (hasheq 'path page 'text text 'example example)))
  (define result (channel-get reply))
  (hash-set (if (symbol? result)
                (hasheq 'html (json-null) 'value (json-null) 'error (failure-message result (seconds-allowed)))
                result)
            'path page))

(define/contract (seconds-allowed)
  (-> real?)
  (min preview-seconds (build-seconds)))

;; ---------------------------------------------------------------- the process

;; One thread owns the process and gives it one page at a time. The web server
;; may kill the thread of a request at any moment, so requests cannot hold a lock.
(define keeper #f)
(define keeper-lock (make-semaphore 1))
(define/contract (current-keeper)
  (-> thread?)
  (call-with-semaphore
   keeper-lock
   (λ ()
     (unless (and keeper (not (thread-dead? keeper)))
       (set! keeper (parameterize ([current-custodian server-custodian]) (thread keep))))
     keeper)))

;; Each request has a custodian of its own, which ends with it. This one lasts.
(define server-custodian (current-custodian))

(define/contract (keep)
  (-> none/c)
  (let loop ([worker #f] [loaded #f])
    (define message (thread-receive))
    (cond
      [(eq? message 'stop)
       (when worker (worker-stop worker))
       (loop #f #f)]
      [else
       (define project (look))
       (define code (code-of project))
       (when (and worker (not (equal? code loaded))) (worker-stop worker))
       (unless (equal? code loaded) (sleep-past-changes project (hash-keys code)))
       (define current (if (and worker (equal? code loaded)) worker (start-worker previewer-script)))
       (worker-send current (cdr message))
       (define reply (worker-reply current (seconds-allowed)))
       (channel-put* (car message) reply)
       (cond
         [(symbol? reply) (worker-stop current) (loop #f #f)]
         [else (loop current code)])])))

;; Does not wait for a request that is gone
(define/contract (channel-put* channel value)
  (-> channel? any/c void?)
  (void (thread (λ () (sync/timeout 5 (channel-put-evt channel value))))))

;; The state of every Racket file: when one changes, all must be loaded again
(define/contract (code-of project)
  (-> project? hash?)
  (for/hash ([(path state) (project-stamps project)] #:when (regexp-match? #rx"[.]rkt$" path))
    (values path state)))

(define/contract (stop-previewer)
  (-> void?)
  (thread-send (current-keeper) 'stop)
  (void))

(module+ test
  (require rackunit
           racket/file)

  (define root (make-temporary-directory))
  (define (put name text) (display-to-file text (build-path root name) #:exists 'truncate))
  (define lang "#lang pollen\n")
  (define (preview text [source ""] #:at [at #f] #:inline [inline #f] #:path [path "p.html.pm"])
    (parameterize ([current-directory root])
      (document-preview path #f (hasheq 'from 0 'to 0 'insert text) (hasheq 'source source 'at at 'inline inline))))
  (define-check (check-preview result html error)
    (unless (and (if html (regexp-match? html (hash-ref result 'html)) (equal? (hash-ref result 'html) (json-null)))
                 (if error (regexp-match? error (hash-ref result 'error)) (equal? (hash-ref result 'error) (json-null))))
      (fail-check (format "~s" result))))

  (define (set-code greeting)
    (put "pollen.rkt" (format "#lang racket/base\n(provide (all-defined-out))\n(define n 0)\n(define (note) (set! n (add1 n)) `(sup ,(number->string n)))\n(define (hello) \"~a\")\n(define (boom) (error \"went wrong\"))\n(define (forever) (let loop () (loop)))" greeting)))
  (set-code "hi")
  (put "template.html.p" "<body>◊(->html doc)</body>")

  (test-case
   "shows text that is not saved, and writes nothing"
   (check-preview (preview (string-append lang "Text ◊note[]")) "<body><root>Text <sup>1</sup>" #f)
   (check-false (file-exists? (build-path root "p.html")))
   (check-false (file-exists? (build-path root "p.html.pm"))))

  (test-case
   "does not depend on what is saved, not even for the template"
   (for ([path '("p.html.pm" "p.html.pmd")])
     ;; In Markdown, a function without arguments is a mistake
     (put path (string-append lang "◊(define-meta template \"gone.html\")◊half ◊(error \"saved\")"))
     (check-preview (preview (string-append lang "Text") "◊i[]" #:path path) "<body><root>.*Text" #f)
     (put "other.html" "<other>◊(->html doc)</other>")
     (check-preview (preview (string-append lang "◊(define-meta template \"other.html\")Text") #:path path) "<other><root>.*Text" #f)
     (delete-file (build-path root path))))

  (test-case
   "a template that looks up the page by name gets the text that is not saved"
   (put "here.html.pm" (string-append lang "◊(define-meta title \"saved\")◊b{saved}"))
   (put "looks-up.html" "◊(select 'title here): ◊(map ->html (select* 'b here)) ◊(select-from-metas 'title here) ◊(map ->html (select-from-doc 'root here))")
   (define (text title) (string-append lang (format "◊(define-meta title \"~a\")◊(define-meta template \"looks-up.html\")◊b{~a}" title title)))
   (check-preview (preview (text "typed") "◊i{x}" #:path "here.html.pm") "^typed: typed typed <b>typed</b>.*<div data-pollen-rock-example=\"\"><i>x</i></div>" #f)
   (put "looks-elsewhere.html" "◊(select 'title 'here.html)")
   (check-preview (preview (string-append lang "◊(define-meta template \"looks-elsewhere.html\")")) "^saved" #f))

  (test-case
   "an example that the template does not show is put on the page anyway"
   (put "empty.html" "<body class=\"a\"><p>◊(select 'title metas)</p></body>")
   (check-preview (preview (string-append lang "◊(define-meta template \"empty.html\")") "◊i{x}")
                  "<div data-pollen-rock-example=\"\"><i>x</i></div></body>$" #f))

  (test-case
   "each preview starts from the same state"
   (check-preview (preview (string-append lang "◊note[]")) "<sup>1</sup>" #f))

  (test-case
   "an example: at the end, in the text, and with definitions of the page"
   (define text (string-append lang "◊(define (local) \"here\")a  b"))
   (check-preview (preview text "◊local[]") "<div data-pollen-rock-example=\"\">here</div>" #f)
   (check-preview (preview text "◊i{x}" #:at (- (string-length text) 2) #:inline #t)
                  "a <span data-pollen-rock-example=\"\"><i>x</i></span> b" #f))

  (test-case
   "an example in Markdown, where results are text"
   (define text (string-append lang "◊(define (bold x) (format \"**~a**\" x))a  b\n\n- c\n"))
   (define at (- (string-length text) (string-length " b\n\n- c\n")))
   (define (check source html #:at [at #f] #:inline [inline #f])
     (check-preview (preview text source #:at at #:inline inline #:path "p.html.pmd") html #f))
   (check "◊bold{x}" #:at at #:inline #t "a <span data-pollen-rock-example=\"\"><strong>x</strong></span> b")
   (check "◊bold{x}" #:at at "<div data-pollen-rock-example=\"\"><p><strong>x</strong></p></div><p> ?b</p>")
   (check "- ◊bold{x}\n\n# y" "<div data-pollen-rock-example=\"\"><ul><li><strong>x</strong></li></ul><h1[^>]*>y</h1></div></root>")
   ;; An element is not made into HTML, and the preview must not hide that
   (check "◊i{x}" "<div data-pollen-rock-example=\"\"><p>[^<]*[(]i [^<]*x[^<]*[)]</p></div>")
   (check-equal? (hash-ref (hash-ref (preview text "◊bold{x}" #:path "p.html.pmd") 'value) 'kind) "list"))

  (test-case
   "a poly source is shown as a page, whatever its first target is"
   (make-directory (build-path root "poly"))
   (put "poly/pollen.rkt" "#lang racket/base
(require pollen/setup)
(provide which)
(module setup racket/base (provide poly-targets) (define poly-targets '(txt html)))
(define (which) (symbol->string (current-poly-target)))")
   (put "poly/template.html.p" "<body>◊(->html doc)</body>")
   (put "poly/post.html.pm" lang)
   (for ([name '("poly/post.poly.pm" "poly/post.html.pm")])
     (check-preview (preview (string-append lang "◊which[]") #:path name) "<body><root>html" #f)))

  (test-case
   "tells a mistake in the example from one in the page"
   (check-preview (preview lang "◊boom[]") #f "^went wrong$")
   (check-preview (preview lang "◊i{open") #f "^missing closing `}`$")
   (define broken (string-append lang "◊i{open"))
   (check-preview (preview broken "◊i{fine}") "<i>fine</i>" "missing closing")
   (check-preview (preview broken "◊boom[]") #f "^went wrong$"))

  (test-case
   "recovers from code that does not end, and notices new code"
   (parameterize ([build-seconds 1])
     (check-preview (preview lang "◊forever[]") #f "Stopped after"))
   (set-code "hello again")
   (check-preview (preview lang "◊hello[]") "hello again" #f))

  (test-case
   "text that is saved, and changes to it"
   (put "saved.html.pm" (string-append lang "◊b{one}"))
   (define example (hasheq 'source "" 'at #f 'inline #f))
   (define (show version edit)
     (parameterize ([current-directory root]) (document-preview "saved.html.pm" version edit example)))
   (check-preview (show #f #f) "<b>one</b>" #f)
   (define version (parameterize ([current-directory root]) (hash-ref (file-read "saved.html.pm") 'version)))
   (define edit (hasheq 'from (+ (string-length lang) 3) 'to (+ (string-length lang) 6) 'insert "two"))
   (check-preview (show version edit) "<b>two</b>" #f)
   (put "saved.html.pm" "other")
   (check-equal? (with-handlers ([rpc-error? rpc-error-code]) (show version edit)) 'conflict))

  (test-case
   "a file that is not a page is shown in one"
   (put "poly/only.css.pp" "")
   (define shown
     (parameterize ([current-directory root])
       (document-preview "poly/only.css.pp" #f #f (hasheq 'source "◊which[]" 'at #f 'inline #f))))
   (check-equal? (hash-ref shown 'path) "poly/post.html.pm")
   (check-preview shown "html" #f))

  (stop-all-workers)
  (delete-directory/files root))
