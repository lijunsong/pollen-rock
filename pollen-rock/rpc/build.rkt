#lang racket/base

;; document.build: runs trace/worker.rkt and forwards its events

(require json
         compiler/find-exe
         racket/contract
         racket/port
         racket/runtime-path
         "errors.rkt"
         "files.rkt"
         "../config.rkt"
         "../guard.rkt"
         "../logger.rkt"
         ;; run by path below; this makes raco compile them with the server
         (for-label "trace/worker.rkt" "trace/traced-lang.rkt"))

(provide document-build)

(define-runtime-path worker "trace/worker.rkt")

(define heartbeat-seconds 1)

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
  (define seq 0)
  (define (send event)
    (set! seq (add1 seq))
    (write-json (hash-set event 'seq seq) out)
    (newline out)
    (flush-output out))
  (define (send-error reason message)
    (send (hasheq 'type "error" 'reason reason 'message message 'ranges '())))

  (define-values (process from-worker) (start-worker path))
  (define deadline (alarm-evt (+ (current-inexact-milliseconds) (* 1000 (build-seconds)))))
  (define line-evt (read-line-evt from-worker))
  (let loop ()
    (define line (sync/timeout heartbeat-seconds deadline line-evt))
    (cond
      [(string? line)
       (define event (string->jsexpr line))
       (send event)
       (unless (member (hash-ref event 'type) '("done" "error")) (loop))]
      [(eof-object? line)
       (send-error "crashed"
                   (format "The document's process ended unexpectedly. It may have used more than ~a MB of memory."
                           (build-megabytes)))]
      [(eq? line deadline)
       (send-error "time_limit" (format "Stopped after running for ~a seconds." (build-seconds)))]
      [else
       ;; Writing is how we notice that the client has gone, and it keeps the
       ;; web server from closing a quiet connection.
       (newline out)
       (flush-output out)
       (loop)]))
  (subprocess-kill process #t)
  (close-input-port from-worker))

(define/contract (start-worker path)
  (-> project-path/c (values subprocess? input-port?))
  (define err (current-error-port))
  (define log-port (if (file-stream-port? err) err (open-output-file null-device #:exists 'append)))
  (define-values (process from-worker to-worker _)
    ;; 'kill: the worker dies with the connection if the server drops it
    (parameterize ([current-subprocess-custodian-mode 'kill])
      (subprocess #f #f log-port (find-exe) worker path (number->string (build-megabytes)))))
  (close-output-port to-worker)
  ;; When the client leaves, the web server kills this thread outright, which
  ;; skips dynamic-wind and exception handlers. Only another thread can clean up.
  (define streaming-thread (current-thread))
  (void (thread (λ ()
                  (sync (thread-dead-evt streaming-thread))
                  (subprocess-kill process #t)
                  (log-rest-debug "build of ~a is over" path))))
  (values process from-worker))

(define null-device
  (if (eq? (system-type) 'windows) "NUL" "/dev/null"))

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
