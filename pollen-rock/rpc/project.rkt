#lang racket/base

;; Methods about the whole project, and about the server itself

(require compiler/find-exe
         json
         (rename-in ffi/unsafe [-> returns]) ; contracts have a -> too
         racket/contract
         racket/list
         racket/runtime-path
         racket/sequence
         racket/string
         (only-in pollen/cache reset-cache)
         "build.rkt"
         "errors.rkt"
         (only-in "files.rkt" buildable?)
         "index.rkt"
         "lock.rkt"
         "paths.rkt"
         "picture.rkt"
         "preview.rkt"
         "process.rkt"
         "render.rkt"
         "../config.rkt"
         "../guard.rkt"
         "../logger.rkt")

(provide project-clean
         project-render
         project-find
         render-problems
         server-state
         server-restart)

(define-runtime-path server-main "../main.rkt")

;; Forgets everything Pollen has saved, as `raco pollen reset` does
(define/contract (project-clean)
  (-> jsexpr?)
  (stop-previewer)
  (stop-renderer)
  (exclusively (λ () (reset-cache/patiently (+ (current-inexact-milliseconds) 5000))))
  (forget-builds)
  (hasheq))

;; A build can save or remove something in a directory while it is being deleted,
;; which makes that fail. It is soon done, so then this tries again.
(define/contract (reset-cache/patiently deadline)
  (-> real? void?)
  (with-handlers ([(λ (e) (and (exn:fail:filesystem? e) (< (current-inexact-milliseconds) deadline)))
                   (λ (_) (sleep 0.05) (reset-cache/patiently deadline))])
    (reset-cache (current-directory))))

;; ---------------------------------------------------------------- render all

;; `problems`: path -> what went wrong. `state`: Rendering in protocol/schema.json, or #f
;; before the first time.
(struct/contract rendering ([state (or/c jsexpr? #f)] [problems hash?]))
(define latest-rendering (rendering #f (hash)))
(define rendering-thread #f)

;; Renders every page, or stops doing so. It goes on when the client is gone.
(define/contract (project-render start?)
  (-> boolean? jsexpr?)
  (when start? (semaphore-wait (look-at-all)))
  (exclusively
   (λ ()
     (define running? (and rendering-thread (not (thread-dead? rendering-thread))))
     (cond
       [(and start? (not running?))
        (define pages (pages-of (picture)))
        (stop-renderer) ; so that nothing is left of what ran before
        (publish-rendering! (rendering-of "running" 0 (length pages)) (hash))
        (set! rendering-thread (thread (λ () (render-all pages))))]
       [(and (not start?) running?)
        (kill-thread rendering-thread)
        (stop-renderer)
        (publish-rendering! (hash-set (rendering-state latest-rendering) 'status "stopped") (rendering-problems latest-rendering))])))
  (hasheq))

;; Templates have sources too, but are not pages
(define/contract (pages-of project)
  (-> project? (listof project-path/c))
  (sort (for/list ([(path state) (project-stamps project)]
                   #:when (and (string? state) (buildable? path)
                               (not (default-template? path)) (safe-relative-path? path)))
          path)
        string<?))

(define/contract (rendering-of status done total)
  (-> string? exact-nonnegative-integer? exact-nonnegative-integer? jsexpr?)
  (hasheq 'status status 'done done 'total total))

(define/contract (publish-rendering! state problems)
  (-> jsexpr? hash? void?)
  (set! latest-rendering (rendering state problems))
  (announce))

;; One by one. A page that hangs or crashes costs its process, and the next gets a new one.
(define/contract (render-all pages)
  (-> (listof project-path/c) void?)
  (define-values (problems _)
    (for/fold ([problems (hash)] [told (current-inexact-milliseconds)]) ([path pages] [done (in-naturals 1)])
      (define problem (render-page path))
      (define now-known (if problem (hash-set problems path problem) problems))
      ;; Clients need not hear of each of ten thousand pages
      (define now (current-inexact-milliseconds))
      (define tell? (> (- now told) 500))
      (when tell? (publish-rendering! (rendering-of "running" done (length pages)) now-known))
      (values now-known (if tell? now told))))
  (stop-renderer) ; it can have become large
  (publish-rendering! (rendering-of "done" (length pages) (length pages)) problems))

;; ---------------------------------------------------------------- finding

(define most-found (hasheq 'file 8 'directory 2000))

;; The paths of files or directories that have all the words of `query` in their name, the
;; best matches first, and then those that have them in their path. Outputs are left out: they
;; are edited through their source.
(define/contract (project-find query kind)
  (-> string? (or/c 'file 'directory) jsexpr?)
  (define words (map (compose regexp regexp-quote) (string-split (string-downcase query))))
  (define project (picture))
  (define output? (output-predicate (project-children project) (project-index project)))
  (define (eligible? pair)
    (define path (cdr pair))
    (and (safe-relative-path? path) (not (output? path))))
  ;; Stable sort keeps ties in path order. Only check for outputs until we have enough.
  (define stamps (project-stamps project))
  (define entries
    (hash-ref! searches stamps
               (λ ()
                 (sort (for/list ([(path state) (in-hash stamps)])
                         (define full (string-downcase path))
                         (list path (if (eq? state 'directory) 'directory 'file) full (name-of full)))
                       string<? #:key car))))
  (define found
    (for/list ([entry (in-list entries)]
               #:when (eq? (cadr entry) kind)
               #:when (for/and ([word words]) (regexp-match? word (caddr entry))))
      (cons (or (rank-of (cadddr entry) words) 0) (car entry))))
  (hasheq 'paths (for/list ([pair (sequence-filter eligible? (sort found > #:key car))]
                            [_ (hash-ref most-found kind)])
                   (cdr pair))))

;; Consecutive keystrokes search the same immutable file list.
(define searches (make-weak-hasheq)) ; stamps -> sorted (path kind lowercase-path lowercase-name)

;; #f if a word is missing. More if words are found at the start of a name, or of a part of it.
;; `rankOf` in core/find.ts does the same for what the browser knows.
(define/contract (rank-of name words)
  (-> string? (listof regexp?) (or/c exact-integer? #f))
  (for/fold ([rank 1]) ([word words])
    #:break (not rank)
    (define at (caar (or (regexp-match-positions word name) '((#f . #f)))))
    (and at (+ rank (cond [(zero? at) 3]
                          [(let ([before (string-ref name (sub1 at))]) (or (char-alphabetic? before) (char-numeric? before))) 1]
                          [else 2])))))

;; ---------------------------------------------------------------- the server

(define started-at (inexact->exact (floor (current-inexact-milliseconds))))
(define/contract (project-name)
  (-> string?)
  (define-values (_base name _dir?) (split-path (simplify-path (current-directory))))
  (if (path? name) (path->string name) "/"))

;; ServerState in protocol/schema.json
(define/contract (server-state project)
  (-> project? jsexpr?)
  (hasheq 'startedAt started-at
          'project (project-name)
          'indexing (project-indexing? project)
          'code (code-version (project-index project))
          'rendering (or (rendering-state latest-rendering) (json-null))))

(define/contract (render-problems)
  (-> hash?)
  (rendering-problems latest-rendering))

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
           racket/file)

  (define root (simplify-path (make-temporary-directory)))
  (define-syntax-rule (in-project body ...)
    (parameterize ([current-directory root]) body ...))
  (define (write-file path content)
    (in-project (display-to-file content path #:exists 'truncate)))

  (write-file "pollen.rkt" "#lang racket/base\n(provide em)\n(define (em . body) `(em ,@body))")
  (write-file "template.html.p" "<p>◊(->html doc)</p>")
  (write-file "good.html.pm" "#lang pollen\n◊em{hi}")
  (write-file "bad.html.pm" "#lang pollen\n◊(error \"boom\")")
  (write-file "notes.txt" "not a source")

  ;; Renders all, and returns how it ended
  (define (render)
    (in-project
     (project-render #t)
     (let loop ()
       (define next (news))
       (define state (hash-ref (server-state (picture)) 'rendering))
       (if (and (hash? state) (not (equal? (hash-ref state 'status) "running"))) state (begin (sync next) (loop))))))

  (test-case
   "renders every page, and goes on after a failure"
   (check-equal? (render) (hasheq 'status "done" 'done 2 'total 2))
   (check-equal? (render-problems) (hash "bad.html.pm" "boom"))
   (check-equal? (file->string (build-path root "good.html")) "<p><root><em>hi</em></root></p>"))

  (test-case
   "a poly source is rendered to the first target of the project"
   (define code (file->string (build-path root "pollen.rkt")))
   (write-file "pollen.rkt" (string-append code "\n(module setup racket/base (provide poly-targets) (define poly-targets '(txt html)))"))
   (write-file "template.txt.p" "text")
   (write-file "many.poly.pm" "#lang pollen\nhi")
   (render)
   (check-true (file-exists? (build-path root "many.txt")))
   (check-false (file-exists? (build-path root "many.html")))
   (for ([name '("many.poly.pm" "many.txt" "template.txt.p")]) (delete-file (build-path root name)))
   (write-file "pollen.rkt" code))

  (test-case
   "says what is wrong with pollen.rkt"
   (define code (file->string (build-path root "pollen.rkt")))
   (write-file "pollen.rkt" "#lang racket/base\n(define oops")
   (render)
   (write-file "pollen.rkt" code)
   (check-regexp-match #rx"^pollen.rkt:2:0: .*expected a `[)]`" (hash-ref (render-problems) "good.html.pm" "no problem")))

  (test-case
   "a page that never ends does not stop the others"
   (write-file "bad.html.pm" "#lang pollen\n◊(let loop () (loop))")
   (parameterize ([build-seconds 2])
     (check-equal? (hash-ref (render) 'done) 2))
   (check-regexp-match "Stopped" (hash-ref (render-problems) "bad.html.pm")))

  (test-case
   "stops when told to"
   (define (status) (in-project (hash-ref (hash-ref (server-state (picture)) 'rendering) 'status)))
   (in-project (project-render #t) (project-render #f))
   (check-equal? (status) "stopped")
   (in-project (project-render #f))
   (delete-file (build-path root "bad.html.pm"))
   (check-equal? (render) (hasheq 'status "done" 'done 1 'total 1)))

  (test-case
   "finds files and directories"
   (define (find query [kind 'file]) (in-project (semaphore-wait (look-at-all)) (hash-ref (project-find query kind) 'paths)))
   (in-project (make-directory* "deep/goodies"))
   (write-file "deep/a-good.txt" "")
   (check-equal? (find "good") '("good.html.pm" "deep/a-good.txt") "no output, and the start of a name first")
   (check-equal? (find "GOOD txt") '("deep/a-good.txt"))
   (check-equal? (find "good deep") '("deep/a-good.txt") "a directory counts too")
   (check-equal? (find "deep/a-g") '("deep/a-good.txt"))
   (check-equal? (find "nothing") '())
   (check-equal? (find "" 'directory) '("deep" "deep/goodies"))
   (for ([n 12]) (write-file (format "deep/[~a].txt" n) ""))
   (define expected '("deep/[0].txt" "deep/[10].txt" "deep/[11].txt" "deep/[1].txt"
                      "deep/[2].txt" "deep/[3].txt" "deep/[4].txt" "deep/[5].txt"))
   (check-equal? (find "[") expected "literal query, in path order, limited to eight")
   (in-project
    (check-equal? (hash-ref (project-find "]" 'file) 'paths) expected)
    (delete-file "deep/[0].txt")
    (semaphore-wait (look '("deep/[0].txt")))
    (check-equal? (hash-ref (project-find "[" 'file) 'paths) (append (cdr expected) '("deep/[6].txt")))))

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
