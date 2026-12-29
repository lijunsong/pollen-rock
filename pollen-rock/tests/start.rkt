#lang racket/base

;; Tests of the server as a process: that it is the same wherever it is started, and stays
;; whatever the pages do that are opened in it

(module+ test
  (require compiler/find-exe
           net/url
           racket/file
           racket/path
           racket/port
           racket/runtime-path
           racket/string
           racket/tcp
           rackunit)

  (define-runtime-path server-main "../main.rkt")

  (define root (normalize-path (make-temporary-directory))) ; without links, as the system tells it
  (define (put name text) (display-to-file text (build-path root name) #:exists 'truncate))

  (define (free-port)
    (define listener (tcp-listen 0 1 #f "127.0.0.1"))
    (define-values (_ip port _other-ip _other-port) (tcp-addresses listener #t))
    (tcp-close listener)
    port)

  ;; What the server sends for each of `paths`, or #f if it does not start
  (define (answers directory arguments paths)
    (define port (free-port))
    (define nowhere (open-output-nowhere))
    (define-values (process out in err)
      (parameterize ([current-directory directory] [current-subprocess-custodian-mode 'kill])
        (apply subprocess #f #f #f (find-exe) server-main "-p" (number->string port) arguments)))
    (define readers (for/list ([from (list out err)]) (thread (λ () (copy-port from nowhere)))))
    (define (get path)
      (call/input-url (string->url (format "http://127.0.0.1:~a/~a" port path)) get-pure-port port->string))
    (define started?
      (let loop ()
        (cond [(not (eq? (subprocess-status process) 'running)) #f]
              [(with-handlers ([exn:fail:network? (λ (_) #f)]) (get "editor")) #t]
              [else (sleep 0.1) (loop)])))
    (begin0 (and started? (map get paths))
            (subprocess-kill process #t)
            (for-each thread-wait readers)
            (close-output-port in)
            (close-input-port out)
            (close-input-port err)))

  (define ways
    (list (list "in the project" root '())
          (list "elsewhere" (find-system-path 'temp-dir) (list "--start-dir" (path->string root)))))

  (make-directory (build-path root "sub"))
  (put "template.html.p" "◊(require pollen/setup)◊(path->string (current-project-root)) ◊(symbol->string here)")
  (for ([way ways] [name '("a" "b")])
    (test-case
     (format "started ~a, pages that are opened directly know the project" (car way))
     (put "pollen.rkt" "#lang racket/base")
     (put (format "sub/~a.html.pm" name) "#lang pollen\nhi")
     (define page (format "sub/~a.html" name))
     (check-equal? (map string-trim (or (answers (cadr way) (caddr way) (list page)) '()))
                   (list (format "~a ~a" (path->directory-path root) page)))))

  (for ([way ways])
    (test-case
     (format "started ~a, a mistake in pollen.rkt can be corrected in the editor" (car way))
     (put "pollen.rkt" "#lang racket/base\n(define oops")
     (put "plain.txt" "text")
     (define shown (or (answers (cadr way) (caddr way) '("sub/a.html" "plain.txt")) '("" "")))
     (check-regexp-match "^pollen.rkt:2:0: .*expected a `[)]`" (car shown))
     (check-equal? (cadr shown) "text" "what needs no code is served")))

  (test-case
   "a page that ends its process does not end the server"
   (put "pollen.rkt" "#lang racket/base")
   (put "exit.html.pm" "#lang pollen\n◊(exit)")
   (put "fine.html.pm" "#lang pollen\nhi")
   (define shown (or (answers root '() '("exit.html" "fine.html")) '("" "")))
   (check-equal? (car shown) "the document called (exit)\n")
   (check-regexp-match "fine.html$" (cadr shown)))

  (delete-directory/files root))
