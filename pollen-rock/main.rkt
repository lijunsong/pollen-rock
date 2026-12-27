#lang racket

(require web-server/servlet
         web-server/servlet-env)
(require web-server/templates)
(require web-server/dispatchers/dispatch)
(require web-server/dispatch)

(require setup/getinfo)
(require pollen/file)
(require pollen/render)
(require "config.rkt")
(require "http-util.rkt")
(require "guard.rkt")
(require web-server/http)
(require web-server/safety-limits)
(require net/url-structs)
(require "logger.rkt")
(require racket/cmdline)
(require racket/logging)

(require (prefix-in restful: "restful.rkt"))
(require "rpc/main.rkt")
(require "rpc/version.rkt")
(require "rpc/picture.rkt")
(require "static.rkt")

(provide start-servlet)

(define/contract (static-file-handler req url-parts)
  (-> request? (listof string?) response?)
  (log-web-request-debug "accessing ~s" url-parts)
  (let ((nonempty-urls (filter non-empty-string? url-parts)))
    (define filepath
      (apply build-path (cons (current-directory) nonempty-urls)))
    ;; "?built=<version>" asks for the output as it is on disk. The new editor uses
    ;; it after a build, which already rendered the file in a process that can be
    ;; stopped; rendering here again could hang the server.
    (define built (assq 'built (url-query (request-uri req))))
    (unless (and built (file-exists? filepath))
      (render-alone filepath))
    (or (file-response req filepath
                       ;; Only if it is still that version. See `output-at` in rpc/build.rkt
                       (λ (content) (and built (string-prefix? (or (cdr built) "") (substring (version-of content) 0 16)))))
        (next-dispatcher))))

;; A page asks for all its files at once. Rendering them at the same time fails
;; while the project's code is not loaded yet, such as right after a restart.
;;
;; The server kills the thread of a request when the client leaves, even if it
;; holds a lock. So the lock belongs to a thread that is not part of the request.
(define render-lock (make-semaphore 1))
(define server-custodian (current-custodian))
(define/contract (render-alone path)
  (-> path? void?)
  (define problem #f)
  (define rendering
    (parameterize ([current-custodian server-custodian])
      (thread
       (λ ()
         (with-handlers ([(λ (e) #t) (λ (e) (set! problem e))])
           (call-with-semaphore/enable-break
            render-lock
            (λ () (render-from-source-or-output-path path))))))))
  (parameterize ([current-custodian server-custodian])
    (thread (λ () (unless (sync/timeout (build-seconds) rendering) (break-thread rendering)))))
  (thread-wait rendering)
  (when problem (raise problem)))

(define/contract (editor-handler req url-parts)
  (-> request? (listof string?) response?)
  (log-web-request-debug "editor on url-parts")
  (response/text
   (file->string
    (build-path editor-root "index.html"))))

;; The new editor is a single page; its assets sit next to index.html
(define/contract (next-editor-handler req url-parts)
  (-> request? (listof string?) response?)
  (define parts (filter non-empty-string? url-parts))
  (define file (apply build-path next-editor-root
                      (if (empty? parts) '("index.html") parts)))
  (cond
    ;; The names of assets have a hash of what is in them
    [(file-response req file #:keep? #t (λ (_) (and (pair? parts) (string=? (first parts) "assets")))) => values]
    [else
     (response/plain
      404 "Not found. If the new editor has not been built yet, run `npm run build` in web/.\n")]))

(define/contract (guarded-dispatch req)
  (-> request? response?)
  (define problem (request-problem req #:local-only? (and (listen-ip) #t)))
  (cond
    [problem
     (log-web-request-warning "rejected ~a: ~a" (url->string (request-uri req)) problem)
     (response/plain 403 (format "Forbidden: ~a\n" problem))]
    [else (server-dispatch req)]))

(define-values (server-dispatch url)
  (dispatch-rules
   [("rest" (string-arg) (string-arg) ...) #:method "post"
    restful:main-post-handler]
   [("rest" (string-arg) (string-arg) ...)
    restful:main-get-handler]
   [("rpc" (string-arg)) #:method "post" rpc-handler]
   [("next" (string-arg) ...) next-editor-handler]
   [("editor" (string-arg) ...)
    editor-handler]
   [((string-arg) ...) static-file-handler]))


(define/contract (start-servlet ip port)
  (-> (or/c string? #f) (integer-in 1 65535) any)
  (serve/servlet guarded-dispatch
                 #:command-line? #t
                 #:banner? #f
                 #:port port
                 #:listen-ip ip
                 #:launch-browser? #f
                 #:servlet-regexp #rx""
                 #:safety-limits
                 (make-safety-limits #:max-request-body-length max-request-bytes)
                 #:extra-files-paths (list (current-directory) editor-root)
                 #:servlet-current-directory (current-directory)))

;; add runtimeroot to serve pollen-rock's static files when indexing.
;; add webroot to serve users' own static files
(define/contract (start-server)
  (-> any)
  (parse-command-line
   "pollen-rock"
   (current-command-line-arguments)
   `((once-each
      [("-p" "--port")
       ,(lambda (flag port)
          (server-port (string->number port)))
       (,(format "Set server's port (default ~a)" (server-port))
        "port")]
      [("--local")
       ,(lambda (flag)
          (listen-ip "127.0.0.1"))
       ("Accept connections from only this machine (the default)")]
      [("--public")
       ,(lambda (flag)
          (listen-ip #f))
       ("Accept connections from any machine. There is no login: anyone on your network can change files and run code")]
      [("--start-dir")
       ,(lambda (flag start-dir)
          (current-directory start-dir))
       ("Set server's working dir (default is current dir)" "start-dir")]
      [("--build-seconds")
       ,(lambda (flag n)
          (build-seconds (string->number n)))
       (,(format "Stop a document in the new editor after this long (default ~a)" (build-seconds))
        "seconds")]
      [("--build-megabytes")
       ,(lambda (flag n)
          (build-megabytes (string->number n)))
       (,(format "Memory limit for a document in the new editor (default ~a)" (build-megabytes))
        "megabytes")]
      [("--log-level")
       ,(lambda (flag level)
          (let [(level-sym (string->symbol level))]
            (unless (member level-sym all-levels)
              (raise-user-error (format "Unknown log-level ~a" level-sym)))
            (log-level level-sym)))
       (,(format "set log level (default ~a). Choices are ~a"
                 (log-level) (string-join (map symbol->string all-levels) ", "))
        "level")]))
   (lambda (f) (void))
   '())

  (printf "Welcome to Pollen Rock ~a (Racket ~a)\n"
          ((get-info/full runtimeroot) 'version)
          (version))
  (printf "Project root is ~a\n" (current-directory))
  (printf "Pollen Editor is running at http://localhost:~a/editor (accessible by ~a)\n"
          (server-port)
          (if (listen-ip)
              "only this machine"
              "all machines on your network"))
  (displayln "Ctrl-C at any time to terminate Pollen Rock.")

  (start-logging-threads)
  (void (look-at-all)) ; so that the first client need not wait
  (start-servlet (listen-ip) (server-port)))

(module+ main
  (start-server))

(module+ raco
  (start-server))
