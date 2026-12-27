#lang racket/base

;; Methods about the whole project, and about the server itself

(require compiler/find-exe
         json
         (rename-in ffi/unsafe [-> returns]) ; contracts have a -> too
         racket/contract
         racket/file
         racket/list
         racket/runtime-path
         (only-in pollen/cache reset-cache)
         "errors.rkt"
         "files.rkt"
         "preview.rkt"
         "process.rkt"
         "stream.rkt"
         "watch.rkt"
         "../config.rkt"
         "../guard.rkt"
         "../logger.rkt"
         (for-label "trace/renderer.rkt"))

(provide project-sources
         project-clean
         project-render
         server-status
         server-restart)

(define-runtime-path renderer-script "trace/renderer.rkt")
(define-runtime-path server-main "../main.rkt")

(define max-source-bytes (* 1024 1024))

;; Everything written in Pollen or Racket, for the editor's index of tags. The
;; editor analyses it, with the parser it has anyway for what is being typed.
(define/contract (project-sources)
  (-> jsexpr?)
  (hasheq 'files
          (for*/list ([path (paths-matching #px"[.](?:rkt|pmd?|pp|p)$")]
                      [content (in-value (source-text path))]
                      #:when content)
            (hasheq 'path path 'content content))))

(define/contract (paths-matching pattern)
  (-> regexp? (listof project-path/c))
  (sort (for/list ([(path state) (snapshot)]
                   #:when (and (not (eq? state 'directory)) (regexp-match? pattern path) (safe-relative-path? path)))
          path)
        string<?))

;; #f if it is gone, large or not text: then it has no tags to show
(define/contract (source-text path)
  (-> project-path/c (or/c string? #f))
  (with-handlers ([exn:fail? (λ (e) #f)])
    (and (<= (file-size path) max-source-bytes)
         (bytes->string/utf-8 (file->bytes path)))))

;; Forgets everything Pollen has saved, as `raco pollen reset` does
(define/contract (project-clean)
  (-> jsexpr?)
  (stop-previewer)
  (call-with-semaphore project-lock (λ () (reset-cache/patiently (deadline-after 5))))
  (hasheq))

;; A build can save or remove something in a directory while it is being deleted,
;; which makes that fail. It is soon done, so then this tries again.
(define/contract (reset-cache/patiently deadline)
  (-> real? void?)
  (with-handlers ([(λ (e) (and (exn:fail:filesystem? e) (< (current-inexact-milliseconds) deadline)))
                   (λ (_) (sleep 0.05) (reset-cache/patiently deadline))])
    (reset-cache (current-directory))))

;; ---------------------------------------------------------------- render all

;; Returns a procedure that writes the event stream. Pages are rendered one by
;; one; one that hangs or crashes costs its process, and the next gets a new one.
(define/contract (project-render)
  (-> (-> output-port? void?))
  (λ (out)
    (define send (event-sender out))
    ;; Templates have sources too, but are not pages
    (define pages (filter-not (λ (path) (regexp-match? #rx"(^|/)template[.]" path)) (paths-matching #px"[.](?:pmd?|pp)$")))
    (send (hasheq 'type "total" 'pages (length pages)))
    (define last-worker
      (for/fold ([worker #f]) ([path pages])
        (define current (or worker (start-worker/request renderer-script)))
        (worker-send current path)
        (define reply (worker-reply/heartbeat current out (deadline-after (build-seconds))))
        (define failed? (and (memq reply '(time_limit crashed)) #t))
        (send (hasheq 'type "rendered" 'path path
                      'error (if failed? (failure-message reply (build-seconds)) reply)))
        (cond
          [failed? (worker-stop current) #f]
          [else current])))
    (when last-worker (worker-stop last-worker))
    (send (hasheq 'type "done"))))

;; ---------------------------------------------------------------- the server

(define started-at (inexact->exact (floor (current-inexact-milliseconds))))

(define/contract (server-status)
  (-> jsexpr?)
  (define-values (_base name _dir?) (split-path (simplify-path (current-directory))))
  (hasheq 'startedAt started-at
          'project (if (path? name) (path->string name) "/")))

;; Replaces this process by a new one with the same number, terminal and
;; arguments, shortly after answering.
(define/contract (server-restart)
  (-> jsexpr?)
  (when (eq? (system-type) 'windows)
    (fail 'bad_request "Restarting from the browser does not work on Windows. Stop pollen-rock and start it again."))
  (define arguments
    (list* (path->string (find-exe))
           (path->string (simplify-path server-main))
           (vector->list (current-command-line-arguments))))
  (void (thread (λ ()
                  (sleep 0.2)
                  (log-rest-info "restarting")
                  (stop-all-workers)
                  (replace-process arguments))))
  (hasheq))

(define/contract (replace-process arguments)
  (-> (listof string?) void?)
  (define fcntl (get-ffi-obj "fcntl" #f (_fun #:varargs-after 2 _int _int _int returns _int)))
  (define execv (get-ffi-obj "execv" #f (_fun _path (_list i _bytes/nul-terminated) returns _int)))
  ;; Everything but the terminal closes, the port we listen on among it
  (define set-fd-flags 2)
  (define close-on-exec 1)
  (for ([fd (in-range 3 1024)]) (fcntl fd set-fd-flags close-on-exec))
  (execv (string->path (car arguments)) (append (map string->bytes/locale arguments) (list #f)))
  (log-rest-error "could not restart"))

(module+ test
  (require rackunit
           racket/list
           racket/port)

  (define root (make-temporary-directory))
  (define-syntax-rule (in-project body ...)
    (parameterize ([current-directory root]) body ...))
  (define (write-file path content)
    (in-project (display-to-file content path #:exists 'truncate)))

  (write-file "pollen.rkt" "#lang racket/base\n(provide em)\n(define (em . body) `(em ,@body))")
  (write-file "template.html.p" "<p>◊(->html doc)</p>")
  (write-file "good.html.pm" "#lang pollen\n◊em{hi}")
  (write-file "bad.html.pm" "#lang pollen\n◊(error \"boom\")")
  (write-file "notes.txt" "not a source")
  (in-project (call-with-output-file "latin.pm" (λ (out) (void (write-bytes #"\351" out)))))

  (test-case
   "all sources that are text"
   (define files (hash-ref (in-project (project-sources)) 'files))
   (check-equal? (map (λ (file) (hash-ref file 'path)) files)
                 '("bad.html.pm" "good.html.pm" "pollen.rkt" "template.html.p"))
   (check-equal? (hash-ref (second files) 'content) "#lang pollen\n◊em{hi}"))

  (define (render)
    (define out (open-output-string))
    (in-project ((project-render) out))
    (for/list ([line (port->lines (open-input-string (get-output-string out)))] #:unless (equal? line ""))
      (hash-remove (string->jsexpr line) 'seq)))

  (test-case
   "renders every page, and goes on after a failure"
   (delete-file (build-path root "latin.pm"))
   (check-equal? (render)
                 (list (hasheq 'type "total" 'pages 2)
                       (hasheq 'type "rendered" 'path "bad.html.pm" 'error "boom")
                       (hasheq 'type "rendered" 'path "good.html.pm" 'error (json-null))
                       (hasheq 'type "done")))
   (check-equal? (file->string (build-path root "good.html")) "<p><root><em>hi</em></root></p>"))

  (test-case
   "a page that never ends does not stop the others"
   (write-file "bad.html.pm" "#lang pollen\n◊(let loop () (loop))")
   (define events (parameterize ([build-seconds 2]) (render)))
   (check-regexp-match "Stopped" (hash-ref (second events) 'error))
   (check-equal? (hash-ref (third events) 'error) (json-null)))

  (test-case
   "forgets what Pollen saved"
   (define (cached) (directory-exists? (build-path root "compiled")))
   (check-true (cached))
   (in-project (project-clean))
   (check-false (cached)))

  (test-case
   "forgets it also while a build is saving something"
   (define cache (build-path root "compiled"))
   (define (toggle n)
     (define file (build-path cache (format "rkttmp~a" n)))
     (with-handlers ([exn:fail:filesystem? void]) ; as builds do
       (make-directory* cache)
       (if (file-exists? file) (delete-file file) (display-to-file n file))))
   (define files 2000) ; so that deleting them takes long enough to be interrupted
   (for-each toggle (range files))
   (define ends (+ (current-inexact-milliseconds) 400))
   (define build
     (thread (λ ()
               (for ([n (in-naturals)] #:break (> (current-inexact-milliseconds) ends))
                 (toggle (- files 1 (modulo n files)))))))
   (sleep 0.01)
   (check-not-exn (λ () (in-project (project-clean))))
   (thread-wait build))

  (delete-directory/files root))
