#lang racket/base

;; Builds of documents: trace/worker.rkt runs one and tells what happened.
;;
;; Nobody waits for a build. Clients say which documents they show, and see in the
;; state of the project (sync.rkt) what became of them. So a build goes on when the
;; client is gone for a moment, and its result is there when it comes back. It is kept
;; until something changes that the document is made of.

(require json
         racket/contract
         racket/file
         racket/list
         racket/runtime-path
         "files.rkt"
         "index.rkt"
         "lock.rkt"
         "paths.rkt"
         "process.rkt"
         "version.rkt"
         "watch.rkt"
         "../config.rkt"
         "../guard.rkt"
         ;; run by path below; this makes raco compile them with the server
         (for-label "trace/worker.rkt" "trace/traced-lang.rkt"))

(provide build-of
         document-build
         forget-builds
         target/c)

;; Target in protocol/schema.json: an extension, such as "html" or "ltx"
(define target/c (and/c string? #px"^[^./\\\\\\s]+$"))

(define-runtime-path build-script "trace/worker.rkt")

;; `made-of`: what the result depends on. Equal ones give the same result.
;; `worker`: #f before it starts. `result`: Build in protocol/schema.json
(struct/contract build ([made-of list?] [worker (or/c worker? #f)] [result jsexpr?] [asked real?]) #:mutable)

(define builds (make-hash)) ; (list directory path target) -> build
(define most-builds 30)

;; How often each document was to be built again although nothing changed. #f: all of them
(define again (make-hash))

;; What is known of the build of a document as it is in `project`. Starts it if there is
;; none. #f if there is nothing to build.
(define/contract (build-of project path target)
  (-> project? project-path/c (or/c target/c #f) (or/c jsexpr? #f))
  (define index (project-index project))
  (define key (list (current-directory) path target))
  (define used-files (files-used-by index path (templates-of project)))
  (define (current) ; its build, if that is still right
    (define found (hash-ref builds key #f))
    (and found (equal? (build-made-of found) made-of) found))
  (define made-of
    (list (index-version index path)
          (hash-ref again #f 0)
          (hash-ref again path 0)
          (for/list ([used used-files])
            (cons used (or (index-version index used) (hash-ref (project-stamps project) used #f))))))
  (cond
    [(not (and (buildable? path) (car made-of))) #f]
    [else
     (define found (or (current) (exclusively (λ () (or (current) (start-build key made-of (λ () (sleep-past-changes project (cons path used-files)))))))))
     (set-build-asked! found (current-inexact-milliseconds))
     (build-result found)]))

;; A template that is made from another file is not listed: it changes when that does, and
;; right after a build made it. That must not start the next build.
(define/contract (templates-of project)
  (-> project? (listof string?))
  (define stamps (project-stamps project))
  (for*/list ([(directory names) (in-hash (project-children project))]
              [name (in-list names)]
              #:when (default-template? name)
              [path (in-value (join-path directory name))]
              #:unless (hash-has-key? stamps (string-append path ".p"))
              #:unless (hash-has-key? stamps (string-append path ".pp")))
    path))

(define/contract (start-build key made-of wait)
  (-> list? list? (-> void?) build?)
  (define-values (path target) (apply values (cdr key)))
  (define before (hash-ref builds key #f))
  (define new (build made-of #f (hasheq 'status "running") (current-inexact-milliseconds)))
  (define (wanted?) (eq? (hash-ref builds key #f) new))
  (define run (format "~a.~a" (cadr made-of) (caddr made-of)))
  (define seconds (build-seconds))
  (hash-set! builds key new)
  (when (and before (build-worker before)) (worker-stop (build-worker before)))
  (thread
   (λ ()
     (wait)
     (when (wanted?)
       (define worker (apply start-worker build-script path (if target (list target) '())))
       (set-build-worker! new worker)
       (close-output-port (worker-input worker)) ; a document that reads input gets nothing
       (unless (wanted?) (worker-stop worker)) ; replaced in the meantime
       (define result (result-of worker seconds (car made-of) run))
       (worker-stop worker)
       (set-build-result! new result)
       (forget-old-builds)
       (announce))))
  new)

(define/contract (forget-old-builds)
  (-> void?)
  (define oldest-first (sort (hash->list builds) < #:key (λ (one) (build-asked (cdr one)))))
  (for ([one (drop-right oldest-first (min most-builds (length oldest-first)))])
    (hash-remove! builds (car one))))

;; Puts together what the worker says until it is done, fails or takes too long
(define/contract (result-of worker seconds version run)
  (-> worker? real? string? string? jsexpr?)
  (define deadline (+ (current-inexact-milliseconds) (* 1000 seconds)))
  (define calls (make-hasheqv)) ; id -> Call, in the order of the ids
  (define (finish! id outcome) (hash-update! calls id (λ (call) (hash-set call 'outcome outcome)) (hasheq)))
  (let loop ([result (hasheq 'status "done" 'version version 'commandChar "◊" 'targets '()
                             'truncated #f 'output (json-null) 'error (json-null))])
    (define reply (worker-reply worker (max 0 (/ (- deadline (current-inexact-milliseconds)) 1000))))
    (define (get key) (hash-ref reply key))
    (define (end error)
      (hash-set* result 'error error 'calls (for/list ([id (sort (hash-keys calls) <)]) (hash-ref calls id))))
    (cond
      [(symbol? reply)
       (end (hasheq 'reason (symbol->string reply) 'message (failure-message reply seconds) 'ranges '()))]
      [else
       (case (get 'type)
         [("started") (loop (hash-set result 'version (get 'version)))]
         [("config") (loop (hash-set* result 'commandChar (get 'commandChar) 'targets (get 'targets)))]
         [("call")
          (hash-set! calls (get 'id)
                     (hasheq 'name (get 'name) 'range (get 'range) 'args (get 'args) 'kwargs (get 'kwargs)
                             'outcome (hasheq 'kind "pending")))
          (loop result)]
         [("return") (finish! (get 'id) (hasheq 'kind "returned" 'values (get 'values))) (loop result)]
         [("raised") (finish! (get 'id) (hasheq 'kind "raised" 'message (get 'message))) (loop result)]
         [("truncated") (loop (hash-set result 'truncated #t))]
         [("preview") (loop (hash-set result 'output (output-at (get 'output) run)))]
         [("done") (end (json-null))]
         [("error") (end (hasheq 'reason "document" 'message (get 'message) 'ranges (get 'ranges)))])])))

;; A browser that has this version of the output need not load it again. `run` makes it do
;; so after all when someone wanted the document to be built again.
(define/contract (output-at path run)
  (-> string? string? jsexpr?)
  (define content (with-handlers ([exn:fail:filesystem? (λ (_) #"")]) (file->bytes path)))
  (hasheq 'path path 'version (string-append (substring (version-of content) 0 16) "." run)))

;; Builds it anew although nothing that we know of has changed: what it reads while it
;; runs can have
(define/contract (document-build path)
  (-> project-path/c jsexpr?)
  (hash-update! again path add1 0)
  (announce)
  (hasheq))

(define/contract (forget-builds)
  (-> void?)
  (hash-update! again #f add1 0)
  (announce))

(module+ test
  (require rackunit)

  (define root (simplify-path (make-temporary-directory)))
  (define-syntax-rule (in-project body ...)
    (parameterize ([current-directory root]) body ...))

  (define (put name text)
    (in-project (display-to-file text name #:exists 'truncate/replace)))

  ;; Waits for a build of the project as it is now
  (define (built name [target #f])
    (in-project
     (let loop ()
       (define next (news))
       (define result (build-of (look) name target))
       (cond
         [(equal? (hash-ref result 'status) "running") (sync next) (loop)]
         [else result]))))
  (define (build-text text [name "test.html.pm"] [target #f])
    (put name text)
    (built name target))
  (define (outcomes result)
    (map (λ (call) (hash-ref call 'outcome)) (hash-ref result 'calls)))
  (define (error-reason result)
    (define problem (hash-ref result 'error))
    (and (hash? problem) (hash-ref problem 'reason)))

  (test-case
   "arguments and results"
   ;; f is defined here because HTML cannot contain the number
   (define before "#lang pollen\n\n◊(define (f n #:k k . body) \"ok\")")
   (define result (build-text (string-append before "◊f[1 #:k 'v]{x}")))
   (check-false (error-reason result))
   (check-equal? (hash-ref (hash-ref result 'output) 'path) "test.html")
   (check-equal? (hash-ref result 'version) (version-of (file->bytes (build-path root "test.html.pm"))))
   (check-equal? (hash-ref result 'calls)
                 (list (hasheq 'name "f"
                               'range (list (string-length before) (+ (string-length before) 15))
                               'args (list (hasheq 'kind "number" 'value 1) (hasheq 'kind "string" 'text "x" 'truncated #f))
                               'kwargs (list (hasheq 'name "k" 'value (hasheq 'kind "symbol" 'text "v")))
                               'outcome (hasheq 'kind "returned" 'values (list (hasheq 'kind "string" 'text "ok" 'truncated #f)))))))

  (test-case
   "a poly source is rendered to the target asked for"
   (make-directory (build-path root "poly"))
   (put "poly/pollen.rkt" "#lang racket/base
(require pollen/setup)
(provide (all-defined-out))
(module setup racket/base (provide (all-defined-out)) (define poly-targets '(txt html)))
(define (which) (symbol->string (current-poly-target)))")
   (put "poly/template.txt.p" "in text: ◊(apply string-append (cdr doc))")
   (define (build target) (build-text "#lang pollen\n\n◊which[]" "poly/post.poly.pm" target))
   (define (returned text) (list (hasheq 'kind "returned" 'values (list (hasheq 'kind "string" 'text text 'truncated #f)))))
   (for ([target '(#f "txt" "html")] [output '("poly/post.txt" "poly/post.txt" "poly/post.html")])
     (define result (build target))
     (check-false (error-reason result))
     (check-equal? (hash-ref result 'targets) '("txt" "html"))
     (check-equal? (hash-ref (hash-ref result 'output) 'path) output)
     ;; what runs to be traced is told the same as what is rendered
     (define text (last (regexp-split #rx"[.]" output)))
     (check-equal? (outcomes result) (returned text))
     (check-regexp-match text (file->string (build-path root output))))
   (check-equal? (error-reason (build "pdf")) "document")
   ;; of others, the output tells the target
   (define one (build-text "#lang pollen\n\n◊which[]" "poly/one.html.pm"))
   (check-equal? (hash-ref one 'targets) '())
   (check-equal? (outcomes one) (returned "html")))

  (test-case
   "large values are cut short"
   (define result (build-text "#lang pollen\n\n◊(define big (make-vector 1000 0))◊(vector-length big)"))
   (define args (append-map (λ (call) (hash-ref call 'args)) (hash-ref result 'calls)))
   (define opaque (findf (λ (value) (equal? (hash-ref value 'kind) "opaque")) args))
   (check-regexp-match #rx"^#[(]0 0 .*[.][.][.]$" (hash-ref opaque 'printed)))

  (test-case
   "a build always ends"
   (check-equal? (error-reason (build-text "#lang pollen\n\n◊(exit)")) "document")
   (check-equal? (error-reason (build-text "#lang pollen\n\n◊f{unclosed")) "document")
   (parameterize ([build-seconds 2])
     (define result (build-text "#lang pollen\n\n◊(let loop () (loop))"))
     (check-equal? (error-reason result) "time_limit"))
   (parameterize ([build-megabytes 200])
     (check-equal? (error-reason (build-text "#lang pollen\n\n◊(let grow ([l null]) (grow (cons (make-bytes 1000000) l)))"))
                   "crashed")))

  (test-case
   "runs again when something changes that it is made of, and only then"
   (put "count.html.pm" "#lang pollen\n◊(define-meta template \"mine.html\")◊(call-with-output-file \"runs\" #:exists 'append (λ (o) (display \".\" o) \"\"))")
   (put "mine.html.p" "one")
   (define (runs) (file-size (build-path root "runs")))
   (define (new-runs)
     (define before (if (file-exists? (build-path root "runs")) (runs) 0))
     (built "count.html.pm")
     (built "count.html.pm") ; what it wrote starts no other build
     (- (runs) before))
   (define once (new-runs)) ; a build runs a document more than once
   (check-true (> once 0))
   (check-equal? (new-runs) 0)
   (put "unrelated.html.pm" "x")
   (check-equal? (new-runs) 0)
   (define-syntax-rule (check-again what change) (begin change (check-true (> (new-runs) 0) what)))
   (check-again "a template that it names" (put "mine.html.p" "two"))
   (check-again "new code" (put "pollen.rkt" "#lang racket/base\n"))
   (put "pollen.rkt" "#lang racket/base\n(require \"more.rkt\")")
   (check-not-false (error-reason (built "count.html.pm")))
   (check-again "code that did not exist" (put "more.rkt" "#lang racket/base\n"))
   (check-again "code that this requires" (put "more.rkt" "#lang racket/base\n1"))
   (check-again "a new template" (put "template.html.p" "x"))
   (check-again "no more code" (delete-file (build-path root "pollen.rkt")))
   (check-again "it was asked for" (document-build "count.html.pm"))
   (check-again "the cache was cleaned" (forget-builds)))

  (stop-all-workers)
  (delete-directory/files root))
