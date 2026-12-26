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

(provide document-build)

(define-runtime-path build-script "trace/worker.rkt")

;; Checks the request, then returns a procedure that writes the event stream.
(define/contract (document-build path)
  (-> project-path/c (-> output-port? void?))
  (unless (file-exists? path)
    (fail 'not_found "no such file: ~a" path))
  (unless (buildable? path)
    (fail 'not_buildable "not a Pollen document: ~a" path))
  (λ (out) (stream-build path out)))

(define/contract (stream-build path out)
  (-> project-path/c output-port? void?)
  (define send (event-sender out))
  (define worker (start-worker/request build-script path))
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
  (define (events text)
    (define out (open-output-string))
    (parameterize ([current-directory root])
      (display-to-file text "test.html.pm" #:exists 'truncate)
      ((document-build "test.html.pm") out))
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
