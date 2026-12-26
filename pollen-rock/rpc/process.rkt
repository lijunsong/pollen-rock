#lang racket/base

;; Runs the project's code in processes of their own, because it can loop
;; forever, exhaust memory or call (exit). They answer in lines of JSON.

(require compiler/find-exe
         json
         racket/contract
         racket/port
         "stream.rkt"
         "../config.rkt")

(provide start-worker
         start-worker/request
         worker?
         worker-input
         worker-send
         worker-reply
         worker-reply/heartbeat
         deadline-after
         failure-message
         worker-stop
         stop-all-workers)

(struct/contract worker ([process subprocess?]
                         [input output-port?]
                         [output input-port?]))

(define running (make-weak-hasheq))

;; Starts `racket script megabytes argument ...` in the current directory
(define/contract (start-worker script . arguments)
  (->* (path?) #:rest (listof string?) worker?)
  (define err (current-error-port))
  (define log-port (if (file-stream-port? err) err (open-output-file null-device #:exists 'append)))
  (define-values (process output input _)
    ;; 'kill: the worker dies with the connection if the server drops it
    (parameterize ([current-subprocess-custodian-mode 'kill])
      (apply subprocess #f #f log-port (find-exe) script (number->string (build-megabytes)) arguments)))
  (define started (worker process input output))
  (hash-set! running started #t)
  started)

;; The same, for a request that writes a stream: the worker ends with the current
;; thread. When the client leaves, the web server kills that thread outright, which
;; skips dynamic-wind and exception handlers. Only another thread can clean up.
(define/contract (start-worker/request script . arguments)
  (->* (path?) #:rest (listof string?) worker?)
  (define worker (apply start-worker script arguments))
  (define request-thread (current-thread))
  (void (thread (λ ()
                  (sync (thread-dead-evt request-thread))
                  (worker-stop worker))))
  worker)

(define/contract (worker-send to message)
  (-> worker? jsexpr? void?)
  (with-handlers ([exn:fail? void]) ; it is gone, which reading its reply will tell
    (write-json message (worker-input to))
    (newline (worker-input to))
    (flush-output (worker-input to))))

;; Its next line, or why there is none
(define failure/c (or/c 'time_limit 'crashed))
(define/contract (worker-reply from seconds)
  (-> worker? (and/c real? (>=/c 0)) (or/c jsexpr? failure/c))
  (define line (sync/timeout seconds (read-line-evt (worker-output from))))
  (cond
    [(string? line) (string->jsexpr line)]
    [(eof-object? line) 'crashed]
    [else 'time_limit]))

;; The same, for a request that writes a stream. Heartbeats are how a client that
;; left is noticed.
(define/contract (worker-reply/heartbeat from out deadline)
  (-> worker? output-port? real? (or/c jsexpr? failure/c))
  (let loop ()
    (define seconds-left (max 0 (/ (- deadline (current-inexact-milliseconds)) 1000)))
    (define reply (worker-reply from (min heartbeat-seconds seconds-left)))
    (cond
      [(and (eq? reply 'time_limit) (> seconds-left heartbeat-seconds)) (heartbeat out) (loop)]
      [else reply])))

(define/contract (deadline-after seconds)
  (-> real? real?)
  (+ (current-inexact-milliseconds) (* 1000 seconds)))

(define/contract (failure-message failure seconds)
  (-> failure/c real? string?)
  (case failure
    [(time_limit) (format "Stopped after running for ~a seconds." seconds)]
    [(crashed) (format "Its process ended unexpectedly. It may have used more than ~a MB of memory." (build-megabytes))]))

(define/contract (worker-stop stopped)
  (-> worker? void?)
  (hash-remove! running stopped)
  (subprocess-kill (worker-process stopped) #t)
  (close-output-port (worker-input stopped))
  (close-input-port (worker-output stopped)))

(define/contract (stop-all-workers)
  (-> void?)
  (for ([one (hash-keys running)]) (worker-stop one)))

(define null-device
  (if (eq? (system-type) 'windows) "NUL" "/dev/null"))
