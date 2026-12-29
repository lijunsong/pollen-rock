#lang racket/base

;; Builds of documents: trace/worker.rkt runs one and tells what happened.
;;
;; Nobody waits for a build. Clients say which documents they show, and see in the
;; state of the project (sync.rkt) what became of them. So a build goes on when the
;; client is gone for a moment, and its result is there when it comes back. It is kept until
;; the picture of the project (picture.rkt) shows a change to any file that Pollen does not
;; make itself. Which files a document really uses is not known: its code can read any.

(require json
         racket/contract
         racket/list
         racket/runtime-path
         "files.rkt"
         "index.rkt"
         "lock.rkt"
         "picture.rkt"
         "process.rkt"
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
  (define key (list (current-directory) path target))
  (define version (index-version (project-index project) path))
  (define made-of (list version (project-changes project) (format "~a.~a" (hash-ref again #f 0) (hash-ref again path 0))))
  (define (current) ; its build, if that is still right
    (define found (hash-ref builds key #f))
    (and found (equal? (build-made-of found) made-of) found))
  (cond
    [(not (and (buildable? path) version)) #f]
    [else
     (define found (or (current) (exclusively (λ () (or (current) (start-build key made-of))))))
     (set-build-asked! found (current-inexact-milliseconds))
     (build-result found)]))

(define/contract (start-build key made-of)
  (-> list? list? build?)
  (define-values (path target) (apply values (cdr key)))
  (define-values (version _changes times) (apply values made-of))
  (define before (hash-ref builds key #f))
  (define new (build made-of #f (hasheq 'status "running") (current-inexact-milliseconds)))
  (define (wanted?) (eq? (hash-ref builds key #f) new))
  (define seconds (build-seconds))
  (define (run worker)
    (set-build-worker! new worker)
    (unless (wanted?) (worker-stop worker)) ; replaced in the meantime
    (worker-send worker (hasheq 'path path 'target (or target (json-null))))
    (result-of worker seconds version times))
  (hash-set! builds key new)
  (when (and before (build-worker before)) (worker-stop (build-worker before)))
  (thread
   (λ ()
     (when (wanted?)
       (define begun-after retirements)
       (define used (idle-worker))
       (define first-result (run (or used (start-worker build-script))))
       ;; It can have run out of memory because of the documents before
       (define result (if (and used (wanted?) (equal? (failure-of first-result) "crashed")) (run (start-worker build-script)) first-result))
       (define worker (build-worker new))
       (set-build-worker! new #f)
       (define usable? (and (wanted?) (= retirements begun-after) (not (member (failure-of result) '("crashed" "time_limit")))))
       (if usable? (keep-idle! worker) (worker-stop worker))
       (set-build-result! new result)
       (forget-old-builds)
       ;; What it made is new, and the page itself can be: then it is built again, as it is now
       (define output (hash-ref result 'output))
       (define changed? (not (equal? (hash-ref result 'version) version)))
       (look (append (if (hash? output) (list (hash-ref output 'path)) '()) (if changed? (list path) '())))
       (announce))))
  new)

(define/contract (forget-old-builds)
  (-> void?)
  (define oldest-first (sort (hash->list builds) < #:key (λ (one) (build-asked (cdr one)))))
  (for ([one (drop-right oldest-first (min most-builds (length oldest-first)))])
    (hash-remove! builds (car one))))

;; ---------------------------------------------------------------- processes

;; The one that waits for the next document, by directory, since there are several in
;; tests. Only one, because each takes some 200 MB.
(define idle (make-hash))

(define/contract (idle-worker)
  (-> (or/c worker? #f))
  ;; No other build may take the same one
  (exclusively (λ () (begin0 (hash-ref idle (current-directory) #f) (hash-remove! idle (current-directory))))))

(define/contract (keep-idle! worker)
  (-> worker? void?)
  (define before (exclusively (λ () (begin0 (hash-ref idle (current-directory) #f) (hash-set! idle (current-directory) worker)))))
  (when before (worker-stop before)))

;; From now on, builds use new processes: neither one that waits, nor one that is busy now
(define retirements 0)
(define/contract (retire-workers)
  (-> void?)
  (set! retirements (add1 retirements))
  (define waiting (idle-worker))
  (when waiting (worker-stop waiting)))

;; ---------------------------------------------------------------- results

;; The reason of the failure in a Build, or #f
(define/contract (failure-of result)
  (-> jsexpr? (or/c string? #f))
  (define problem (hash-ref result 'error))
  (and (hash? problem) (hash-ref problem 'reason)))

;; Puts together what the worker says until it is done, fails or takes too long
(define/contract (result-of worker seconds version times)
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
         [("preview") 
          ;; A browser that has this version of the output need not load it again. `times` makes it
          ;; do so after all when someone wanted the document to be built again.
          (define version (string-append (substring (get 'version) 0 16) "." times))
          (loop (hash-set result 'output (hasheq 'path (get 'path) 'version version)))]
         [("done") (end (json-null))]
         [("error") (end (hasheq 'reason "document" 'message (get 'message) 'ranges (get 'ranges)))])])))

;; Builds it anew although nothing that we know of has changed: what we do not know of can
;; have. In a new process, so that nothing is left of what ran before. Looks at the page
;; first, so that it need not run twice if another program changed it.
(define/contract (document-build path)
  (-> project-path/c jsexpr?)
  (hash-update! again path add1 0)
  (retire-workers)
  (semaphore-wait (look (list path)))
  (announce)
  (hasheq))

(define/contract (forget-builds)
  (-> void?)
  (hash-update! again #f add1 0)
  (retire-workers)
  (announce))

(module+ test
  (require rackunit
           racket/file
           racket/string
           "version.rkt")

  (define root (simplify-path (make-temporary-directory)))
  (define-syntax-rule (in-project body ...)
    (parameterize ([current-directory root]) body ...))

  (define (put name text)
    (in-project (display-to-file text name #:exists 'truncate/replace)))

  ;; Waits for a build of the project as it is now
  (define (built name [target #f])
    (in-project (semaphore-wait (look-at-all)))
    (built/unseen name target))
  ;; As it was at the last look
  (define (built/unseen name [target #f])
    (in-project
     (let loop ()
       (define next (news))
       (define result (build-of (settled-picture) name target))
       (cond
         [(equal? (hash-ref result 'status) "running") (sync next) (loop)]
         [else result]))))
  (define (build-text text [name "test.html.pm"] [target #f])
    (put name text)
    (built name target))
  (define (outcomes result)
    (map (λ (call) (hash-ref call 'outcome)) (hash-ref result 'calls)))

  (test-case
   "arguments and results"
   ;; f is defined here because HTML cannot contain the number
   (define before "#lang pollen\n\n◊(define (f n #:k k . body) \"ok\")")
   (define result (build-text (string-append before "◊f[1 #:k 'v]{x}")))
   (check-false (failure-of result))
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
     (check-false (failure-of result))
     (check-equal? (hash-ref result 'targets) '("txt" "html"))
     (check-equal? (hash-ref (hash-ref result 'output) 'path) output)
     ;; what runs to be traced is told the same as what is rendered
     (define text (last (regexp-split #rx"[.]" output)))
     (check-equal? (outcomes result) (returned text))
     (check-regexp-match text (file->string (build-path root output))))
   (check-equal? (failure-of (build "pdf")) "document")
   ;; of others, the output tells the target
   (define one (build-text "#lang pollen\n\n◊which[]" "poly/one.html.pm"))
   (check-equal? (hash-ref one 'targets) '())
   (check-equal? (outcomes one) (returned "html")))

  (test-case
   "a mistake in pollen.rkt is shown, and gone when it is corrected"
   (make-directory (build-path root "mistake"))
   (put "mistake/pollen.rkt" "#lang racket/base\n(define oops")
   (define result (build-text "#lang pollen\n\nhi" "mistake/a.html.pm"))
   (check-equal? (failure-of result) "document")
   (check-regexp-match #rx"^mistake/pollen.rkt:2:0: .*expected a `[)]`" (hash-ref (hash-ref result 'error) 'message))
   (put "mistake/pollen.rkt" "#lang racket/base")
   (check-false (failure-of (built "mistake/a.html.pm"))))

  (test-case
   "a mistake in the pollen.rkt of the whole project is shown too"
   (put "pollen.rkt" "#lang racket/base\n(define oops")
   (in-project (retire-workers)) ; so that one starts with the mistake there
   (define result (build-text "#lang pollen\n\nhi"))
   (delete-file (build-path root "pollen.rkt"))
   (check-equal? (failure-of result) "document")
   (check-regexp-match #rx"^pollen.rkt:2:0: .*expected a `[)]`" (hash-ref (hash-ref result 'error) 'message)))

  (test-case
   "large values are cut short"
   (define result (build-text "#lang pollen\n\n◊(define big (make-vector 1000 0))◊(vector-length big)"))
   (define args (append-map (λ (call) (hash-ref call 'args)) (hash-ref result 'calls)))
   (define opaque (findf (λ (value) (equal? (hash-ref value 'kind) "opaque")) args))
   (check-regexp-match #rx"^#[(]0 0 .*[.][.][.]$" (hash-ref opaque 'printed)))

  (test-case
   "an error is located where it was raised"
   (define (located text)
     (define result (build-text (string-append "#lang pollen\n\n" text)))
     (check-equal? (failure-of result) "document")
     (for/list ([range (hash-ref (hash-ref result 'error) 'ranges)])
       (substring (string-append "#lang pollen\n\n" text) (first range) (second range))))
   (define boom "◊(define (boom . x) (error 'boom \"no\"))")
   (check-equal? (located (string-append boom "fine ◊(car 5)")) '("(car 5)"))
   (check-equal? (located "◊list{a ◊list{◊car{x}}}") '("◊car{x}") "the innermost")
   (check-equal? (located (string-append boom "◊boom{x}")) '("(error 'boom \"no\")") "in a function of the document")
   (check-equal? (located (string-append boom "◊(with-handlers ([void void]) (boom 1))◊(raise 'other)")) '("(raise 'other)")
                 "not one that was caught")
   (check-equal? (located "◊f{unclosed") '("◊f{unclosed") "a mistake in the syntax"))

  (test-case
   "a build always ends"
   (check-equal? (failure-of (build-text "#lang pollen\n\n◊(exit)")) "document")
   (check-equal? (failure-of (build-text "#lang pollen\n\n◊f{unclosed")) "document")
   (parameterize ([build-seconds 2])
     (define result (build-text "#lang pollen\n\n◊(let loop () (loop))"))
     (check-equal? (failure-of result) "time_limit"))
   (forget-builds) ; and with them the process, which has other limits
   (parameterize ([build-megabytes 200])
     (check-equal? (failure-of (build-text "#lang pollen\n\n◊(let grow ([l null]) (grow (cons (make-bytes 1000000) l)))"))
                   "crashed")))

  (test-case
   "runs again when something changes in the project, and only then"
   (put "count.html.pm" "#lang pollen\n◊(define-meta template \"mine.html\")◊(call-with-output-file \"runs\" #:exists 'append (λ (o) (display \".\" o) \"\"))")
   (put "mine.html.p" "one")
   (put "runs" "")
   (define (new-runs)
     (define before (file-size (build-path root "runs")))
     (built "count.html.pm")
     (built/unseen "count.html.pm")
     (- (file-size (build-path root "runs")) before))
   (check-equal? (new-runs) 1)
   (define-syntax-rule (check-again what change) (begin change (check-equal? (new-runs) 1 what)))
   (check-again "the first run changed a file of the project" (void))
   (in-project (delete-file "runs") (make-directory* "compiled"))
   (put "count.html.pm" (string-replace (file->string (build-path root "count.html.pm")) "\"runs\"" "\"compiled/runs\"")) ; where nobody looks
   (define (hidden-runs)
     (define runs (build-path root "compiled" "runs"))
     (define before (if (file-exists? runs) (file-size runs) 0))
     (built "count.html.pm")
     (built/unseen "count.html.pm")
     (- (if (file-exists? runs) (file-size runs) 0) before))
   (define-syntax-rule (check-runs count what change) (begin change (check-equal? (hidden-runs) count what)))
   (check-runs 1 "a change to the page" (void))
   (check-runs 0 "nothing" (void))
   (check-runs 1 "a template" (put "mine.html.p" "two"))
   (check-equal? (file->string (build-path root "count.html")) "two")
   (check-runs 0 "what Pollen makes" (put "test.html" "x"))
   (check-runs 1 "another file, since the page could read it" (put "data.txt" "x"))
   (check-runs 1 "new code" (put "pollen.rkt" "#lang racket/base\n"))
   (check-runs 0 "code that requires what does not exist" (put "pollen.rkt" "#lang racket/base\n(require \"more.rkt\")"))
   (check-equal? (failure-of (built "count.html.pm")) "document")
   (check-runs 1 "that exists now" (put "more.rkt" "#lang racket/base\n"))
   (check-runs 1 "it was asked for" (document-build "count.html.pm"))
   (check-runs 1 "all were forgotten" (forget-builds)))

  (test-case
   "a page that changed on disk is built from what is there, and the picture follows"
   (define old (hash-ref (build-text "#lang pollen\n\none") 'version))
   (put "test.html.pm" "#lang pollen\n\ntwo")
   (check-equal? (hash-ref (built/unseen "test.html.pm") 'version) old "known already")
   (in-project (document-build "test.html.pm"))
   (define seen (built/unseen "test.html.pm"))
   (define new (version-of (file->bytes (build-path root "test.html.pm"))))
   (check-equal? (hash-ref seen 'version) new)
   (check-equal? (in-project (index-version (project-index (settled-picture)) "test.html.pm")) new)
   (check-regexp-match "two" (file->string (build-path root "test.html"))))

  (test-case
   "runs in one process do not see each other"
   (define (setup command-char) (format "#lang racket/base
(provide (all-defined-out))
(module setup racket/base (provide command-char) (define command-char #\\~a))
(define n 0) (define (count) (set! n (add1 n)) (number->string n))
(define spoiled (make-parameter \"clean\"))
(define (spoil) (begin0 (string-append (spoiled) (or (getenv \"SPOILED\") \"\")) (spoiled \"dirty\") (putenv \"SPOILED\" \"dirty\")
  (current-directory \"/\") (current-output-port (open-output-nowhere)) (thread (λ () (let loop () (loop))))))
(define (open-output-nowhere) (open-output-bytes))" command-char))
   (define (returned result) (map (λ (outcome) (hash-ref (car (hash-ref outcome 'values)) 'text)) (outcomes result)))
   (put "pollen.rkt" (setup "◊"))
   (for ([_ 3]) (check-equal? (returned (build-text "#lang pollen\n\n◊count[]◊spoil[]" (if (even? (random 2)) "test.html.pm" "other.html.pm"))) '("1" "clean")))
   (put "pollen.rkt" (setup "@"))
   (define changed (build-text "#lang pollen\n\n@count[]@spoil[]"))
   (check-equal? (hash-ref changed 'commandChar) "@")
   (check-equal? (returned changed) '("1" "clean")))

  (test-case
   "a page that changed before it was read is built again, and the picture follows"
   (build-text "#lang pollen\n\none" "changing.html.pm")
   (put "changing.html.pm" "#lang pollen\n\ntwo")
   (forget-builds) ; which looks at nothing
   (built/unseen "changing.html.pm")
   (check-equal? (hash-ref (built/unseen "changing.html.pm") 'version) (version-of #"#lang pollen\n\ntwo"))
   (check-equal? (in-project (index-version (project-index (settled-picture)) "changing.html.pm")) (version-of #"#lang pollen\n\ntwo")))

  (test-case
   "a project can have a renderer of its own"
   (make-directory (build-path root "own"))
   (put "own/renderer.rkt" "#lang racket/base\n(provide render)\n(define (render source template output) \"by the project\")")
   (put "own/pollen.rkt" "#lang racket/base
(module setup racket/base (provide external-renderer) (define external-renderer '(\"renderer.rkt\" render)))")
   (check-false (failure-of (build-text "#lang pollen\n\nx" "own/page.html.pm")))
   (check-equal? (file->string (build-path root "own" "page.html")) "by the project"))

  (stop-all-workers)
  (delete-directory/files root))
