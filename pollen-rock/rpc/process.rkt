#lang racket/base

;; Runs the project's code in processes of their own, because it can loop
;; forever, exhaust memory or call (exit). They answer in lines of JSON.

(require compiler/find-exe
         json
         racket/contract
         racket/port
         "../config.rkt")

(provide start-worker
         worker?
         worker-input
         worker-send
         worker-reply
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
    ;; 'kill: the worker dies with the custodian that started it
    (parameterize ([current-subprocess-custodian-mode 'kill])
      (apply subprocess #f #f log-port (find-exe) script (number->string (build-megabytes)) arguments)))
  (define started (worker process input output))
  (hash-set! running started #t)
  started)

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
  (define line
    (with-handlers ([exn:fail? (λ (_) eof)]) ; it was stopped meanwhile
      (sync/timeout seconds (read-line-evt (worker-output from)))))
  (cond
    [(string? line) (string->jsexpr line)]
    [(eof-object? line) 'crashed]
    [else 'time_limit]))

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
