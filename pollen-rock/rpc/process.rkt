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
         worker-send
         worker-reply
         failure-message
         worker-stop
         stop-all-workers
         failure?
         keeper?
         make-keeper
         ask
         stop-keeper)

(struct/contract worker ([process subprocess?]
                         [input output-port?]
                         [output input-port?]))

(define running (make-weak-hasheq))

;; Starts `racket script megabytes project`, where the project is the current directory. It
;; starts outside of it, because Pollen reads the pollen.rkt of where it is loaded, and a
;; mistake in that would end the process before it can say so.
(define/contract (start-worker script)
  (-> path? worker?)
  (define err (current-error-port))
  (define log-port (if (file-stream-port? err) err (open-output-file null-device #:exists 'append)))
  (define racket (path->complete-path (find-exe)))
  (define project (current-directory))
  (define-values (process output input _)
    ;; 'kill: the worker dies with the custodian that started it
    (parameterize ([current-subprocess-custodian-mode 'kill]
                   [current-directory (find-system-path 'sys-dir)])
      (subprocess #f #f log-port racket script (number->string (build-megabytes)) project)))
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
(define/contract (failure? reply)
  (-> any/c boolean?)
  (and (memq reply '(time_limit crashed)) #t))
(define/contract (worker-reply from seconds)
  (-> worker? (and/c real? (>=/c 0)) (or/c jsexpr? failure/c))
  (define line
    (with-handlers ([exn:fail? (λ (_) eof)]) ; it was stopped meanwhile
      (sync/timeout seconds
                    (read-line-evt (worker-output from))
                    (wrap-evt (port-closed-evt (worker-output from)) (λ (_) eof)))))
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

;; ---------------------------------------------------------------- one that stays

;; Keeps a process for one message after another, because loading Racket and Pollen takes most
;; of the time. It starts with the first one.
;;
;; One thread owns the process and gives it one message at a time. The web server may kill the
;; thread of a request at any moment, so requests cannot hold a lock.
(struct/contract keeper ([script path?] [thread (or/c thread? #f)] [worker (or/c worker? #f)]) #:mutable)

(define/contract (make-keeper script)
  (-> path? keeper?)
  (define new (keeper script #f #f))
  (set-keeper-thread! new (thread (λ () (keep new))))
  new)

(struct/contract question ([message jsexpr?] [seconds real?] [asker thread?] [directory path?] [reply channel?]))

;; The answer to a message, or why there is none. The current directory is the project.
(define/contract (ask whom message seconds)
  (-> keeper? jsexpr? real? (or/c jsexpr? failure/c))
  (define reply (make-channel))
  (thread-send (keeper-thread whom) (question message seconds (current-thread) (current-directory) reply))
  (channel-get reply))

(define/contract (keep one)
  (-> keeper? none/c)
  (define next (thread-receive))
  (define asker (question-asker next))
  (unless (thread-dead? asker) ; nobody waits for it any more
    (define reply (parameterize ([current-directory (question-directory next)]) (answer one next)))
    (sync (channel-put-evt (question-reply next) reply) (thread-dead-evt asker)))
  (keep one))

(define/contract (answer one next)
  (-> keeper? question? (or/c jsexpr? failure/c))
  (define used (keeper-worker one))
  (define worker (or used (with-handlers ([exn:fail? (λ (_) #f)]) (start-worker (keeper-script one)))))
  (set-keeper-worker! one worker)
  (define reply
    (with-handlers ([exn:fail? (λ (_) 'crashed)]) ; it ended within a line
      (cond [worker (worker-send worker (question-message next))
                    (worker-reply worker (question-seconds next))]
            [else 'crashed])))
  (define stopped? (not (eq? worker (keeper-worker one)))) ; by `stop-keeper`
  (when (failure? reply) (stop-keeper one))
  ;; It can also have run out of memory because of the messages before
  (if (and (eq? reply 'crashed) (or used stopped?) (not (thread-dead? (question-asker next))))
      (answer one next)
      reply))

;; Ends its process, whatever that does now. The next message starts a new one.
(define/contract (stop-keeper one)
  (-> keeper? void?)
  (define current (keeper-worker one))
  (set-keeper-worker! one #f)
  (when current (worker-stop current)))

(define null-device
  (if (eq? (system-type) 'windows) "NUL" "/dev/null"))

(module+ test
  (require rackunit
           racket/file)

  (define directory (make-temporary-directory))
  (define script (build-path directory "script.rkt"))
  (define allowed (build-path directory "allowed"))
  ;; Answers with how many messages it had, unless one makes it end or wait for the file `allowed`
  (display-to-file
   (format "#lang racket/base
(for ([line (in-lines)] [n (in-naturals 1)])
  (when (or (equal? line \"\\\"end\\\"\") (and (equal? line \"\\\"end if used\\\"\") (> n 1))) (exit))
  (when (equal? line \"\\\"end within a line\\\"\") (write-string \"[1,\") (flush-output) (exit))
  (when (equal? line \"\\\"wait\\\"\") (let loop () (unless (file-exists? ~s) (sleep 0.02) (loop))))
  (write n) (newline) (flush-output))" (path->string allowed))
   script)
  (define one (make-keeper script))
  (define (say message [seconds 30]) (ask one message seconds))

  (test-case
   "one process answers all"
   (check-equal? (list (say "a") (say "b")) '(1 2)))

  (test-case
   "when that has ended, a new one gets the message, but only once"
   (check-equal? (say "end if used") 1)
   (check-equal? (say "end") 'crashed)
   (check-equal? (say "end within a line") 'crashed)
   (check-equal? (say "a") 1))

  (test-case
   "stops one that takes too long"
   (check-equal? (say "wait" 0.5) 'time_limit)
   (check-equal? (say "a") 1))

  (test-case
   "when it is stopped, those who still wait get their answer from a new one"
   (define gone (thread (λ () (say "wait"))))
   (sleep 0.2)
   (kill-thread gone)
   (define answer #f)
   (define waiting (thread (λ () (set! answer (say "a")))))
   (stop-keeper one)
   (thread-wait waiting)
   (check-equal? answer 1)
   (define interrupted (thread (λ () (set! answer (say "wait")))))
   (sleep 0.2)
   (display-to-file "" allowed)
   (stop-keeper one)
   (thread-wait interrupted)
   (check-equal? answer 1))

  (stop-keeper one)
  (delete-directory/files directory))
