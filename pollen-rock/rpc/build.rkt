#lang racket/base

;; document.build: runs trace/worker.rkt and forwards its events

(require json
         racket/contract
         racket/runtime-path
         "errors.rkt"
         "files.rkt"
         "process.rkt"
         "stream.rkt"
         "../config.rkt"
         "../guard.rkt"
         ;; run by path below; this makes raco compile them with the server
         (for-label "trace/worker.rkt" "trace/traced-lang.rkt"))

(provide document-build
         target/c)

;; Target in protocol/schema.json: an extension, such as "html" or "ltx"
(define target/c (and/c string? #px"^[^./\\\\\\s]+$"))

(define-runtime-path build-script "trace/worker.rkt")

;; Checks the request, then returns a procedure that writes the event stream.
(define/contract (document-build path target)
  (-> project-path/c (or/c target/c #f) (-> output-port? void?))
  (unless (file-exists? path)
    (fail 'not_found "no such file: ~a" path))
  (unless (buildable? path)
    (fail 'not_buildable "not a Pollen document: ~a" path))
  (λ (out) (stream-build path target out)))

(define/contract (stream-build path target out)
  (-> project-path/c (or/c target/c #f) output-port? void?)
  (define send (event-sender out))
  (define worker (apply start-worker/request build-script path (if target (list target) '())))
  (close-output-port (worker-input worker)) ; a document that reads input gets nothing
  (define deadline (deadline-after (build-seconds)))
  (let loop ()
    (define reply (worker-reply/heartbeat worker out deadline))
    (cond
      [(symbol? reply)
       (send (hasheq 'type "error" 'reason (symbol->string reply)
                     'message (failure-message reply (build-seconds)) 'ranges '()))]
      [else
       (send reply)
       (unless (member (hash-ref reply 'type) '("done" "error")) (loop))]))
  (worker-stop worker))

(module+ test
  (require rackunit
           racket/file
           racket/list)

  (define root (make-temporary-directory))

  ;; Builds a document and returns the events
  (define (events text [name "test.html.pm"] [target #f])
    (define out (open-output-string))
    (parameterize ([current-directory root])
      (display-to-file text name #:exists 'truncate)
      ((document-build name target) out))
    (for/list ([line (in-lines (open-input-string (get-output-string out)))]
               #:unless (equal? line ""))
      (string->jsexpr line)))
  (define (types events)
    (map (λ (event) (hash-ref event 'type)) events))

  (test-case
   "arguments and results"
   ;; f is defined here because HTML cannot contain the number
   (define before "#lang pollen\n\n◊(define (f n #:k k . body) \"ok\")")
   (define all (events (string-append before "◊f[1 #:k 'v]{x}")))
   (check-equal? (types all) '("started" "config" "call" "return" "preview" "done"))
   (check-equal? (map (λ (event) (hash-ref event 'seq)) all) '(1 2 3 4 5 6))
   (define call (list-ref all 2))
   (check-equal? (hash-ref call 'range)
                 (list (string-length before) (+ (string-length before) 15)))
   (check-equal? (hash-ref call 'args)
                 (list (hasheq 'kind "number" 'value 1)
                       (hasheq 'kind "string" 'text "x" 'truncated #f)))
   (check-equal? (hash-ref call 'kwargs)
                 (list (hasheq 'name "k" 'value (hasheq 'kind "symbol" 'text "v")))))

  (test-case
   "a poly source is rendered to the target asked for"
   (make-directory (build-path root "poly"))
   (define (write-file name text) (display-to-file text (build-path root "poly" name) #:exists 'truncate))
   (write-file "pollen.rkt" "#lang racket/base
(require pollen/setup)
(provide (all-defined-out))
(module setup racket/base (provide (all-defined-out)) (define poly-targets '(txt html)))
(define (which) (symbol->string (current-poly-target)))")
   (write-file "template.txt.p" "in text: ◊(apply string-append (cdr doc))")
   (define (field type name events)
     (for/first ([event events] #:when (equal? (hash-ref event 'type) type)) (hash-ref event name)))
   (define (build target) (events "#lang pollen\n\n◊which[]" "poly/post.poly.pm" target))
   (for ([target '(#f "txt" "html")] [output '("poly/post.txt" "poly/post.txt" "poly/post.html")])
     (define all (build target))
     (check-equal? (last (types all)) "done")
     (check-equal? (field "config" 'targets all) '("txt" "html"))
     (check-equal? (field "preview" 'output all) output)
     ;; what runs to be traced is told the same as what is rendered
     (define text (last (regexp-split #rx"[.]" output)))
     (check-equal? (field "return" 'values all) (list (hasheq 'kind "string" 'text text 'truncated #f)))
     (check-regexp-match text (file->string (build-path root output))))
   (check-equal? (field "error" 'reason (build "pdf")) "document")
   ;; of others, the output tells the target
   (define one (events "#lang pollen\n\n◊which[]" "poly/one.html.pm"))
   (check-equal? (field "config" 'targets one) '())
   (check-equal? (field "return" 'values one) (list (hasheq 'kind "string" 'text "html" 'truncated #f))))

  (test-case
   "large values are cut short"
   (define all (events "#lang pollen\n\n◊(define big (make-vector 1000 0))◊(vector-length big)"))
   (define args (append* (for/list ([event all]) (hash-ref event 'args '()))))
   (define opaque (findf (λ (value) (equal? (hash-ref value 'kind) "opaque")) args))
   (check-regexp-match #rx"^#[(]0 0 .*[.][.][.]$" (hash-ref opaque 'printed)))

  (test-case
   "a stream always ends with done or error"
   (define (ending text)
     (define final (car (reverse (events text))))
     (hash-ref final 'reason (hash-ref final 'type)))
   (check-equal? (ending "#lang pollen\n\n◊(exit)") "document")
   (check-equal? (ending "#lang pollen\n\n◊f{unclosed") "document")
   (parameterize ([build-seconds 2])
     (check-equal? (ending "#lang pollen\n\n◊(let loop () (loop))") "time_limit"))
   (parameterize ([build-megabytes 200])
     (check-equal? (ending "#lang pollen\n\n◊(let grow ([l null]) (grow (cons (make-bytes 1000000) l)))")
                   "crashed")))

  (delete-directory/files root))
