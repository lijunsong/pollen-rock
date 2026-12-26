#lang racket/base

;; document.preview: renders text that is not saved, in a process that stays warm

(require json
         racket/contract
         racket/runtime-path
         (only-in pollen/file markup-source? markdown-source?)
         "errors.rkt"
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

(define/contract (document-preview path text example)
  (-> project-path/c string? example? jsexpr?)
  (unless (or (markup-source? path) (markdown-source? path))
    (fail 'not_buildable "not a page: ~a" path))
  (define reply (make-channel))
  (thread-send (current-keeper) (cons reply (hasheq 'path path 'text text 'example example)))
  (define result (channel-get reply))
  (if (symbol? result)
      (hasheq 'html (json-null) 'value (json-null) 'error (failure-message result (seconds-allowed)))
      result))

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
       (define code (project-code))
       (when (and worker (not (equal? code loaded))) (worker-stop worker))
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
(define/contract (project-code)
  (-> hash?)
  (for/hash ([(path state) (snapshot)] #:when (regexp-match? #rx"[.]rkt$" path))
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
  (define (preview text [source ""] #:at [at #f] #:inline [inline #f])
    (parameterize ([current-directory root])
      (document-preview "p.html.pm" text (hasheq 'source source 'at at 'inline inline))))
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
   "each preview starts from the same state"
   (check-preview (preview (string-append lang "◊note[]")) "<sup>1</sup>" #f))

  (test-case
   "an example: at the end, in the text, and with definitions of the page"
   (define text (string-append lang "◊(define (local) \"here\")a  b"))
   (check-preview (preview text "◊local[]") "<div data-pollen-rock-example=\"\">here</div>" #f)
   (check-preview (preview text "◊i{x}" #:at (- (string-length text) 2) #:inline #t)
                  "a <span data-pollen-rock-example=\"\"><i>x</i></span> b" #f))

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

  (check-equal? (with-handlers ([rpc-error? rpc-error-code])
                  (document-preview "a.css.pp" lang (hasheq 'source "" 'at #f 'inline #f)))
                'not_buildable)
  (stop-all-workers)
  (delete-directory/files root))
