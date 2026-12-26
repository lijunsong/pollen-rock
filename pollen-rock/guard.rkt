#lang racket/base

;; Every request passes through here before it reaches a handler.
;;
;; The server can edit files and run code, so a web page the user happens to
;; visit must not be able to drive it. Two checks do that:
;;
;;  - Host: when we only listen on this machine, the Host header must name this
;;    machine. This stops DNS rebinding (evil.example resolving to 127.0.0.1).
;;  - Origin / Sec-Fetch-Site: browsers attach these to requests made by pages.
;;    API calls must come from a page we served. Tools such as curl and Emacs
;;    send neither header and are let through.
;;
;; URL segments that could climb out of the project are rejected as well.

(require web-server/http
         net/url-structs
         racket/contract
         racket/list
         racket/string)

(provide request-problem
         header-ref
         safe-segment?
         safe-relative-path?
         project-path/c)

;; -> #f when the request is fine, otherwise a string saying why not
(define/contract (request-problem req #:local-only? local-only?)
  (-> request? #:local-only? boolean? (or/c string? #f))
  (define host (header-ref req #"Host"))
  (define segments (map path/param-path (url-path (request-uri req))))
  (cond
    [(not (andmap safe-url-segment? segments))
     "path leaves the project"]
    [(and local-only? (not (and host (local-host? host))))
     "unexpected Host header"]
    [(and (pair? segments) (member (first segments) '("rest" "rpc")))
     (api-problem req host)]
    [else #f]))

(define/contract (api-problem req host)
  (-> request? (or/c string? #f) (or/c string? #f))
  (define origin (header-ref req #"Origin"))
  (define site (header-ref req #"Sec-Fetch-Site"))
  (cond
    [(and origin (not (and host (equal? (string-downcase origin)
                                        (string-append "http://" (string-downcase host))))))
     "request comes from another site"]
    ;; "same-site" is not enough: every port on localhost is the same site
    [(and site (not (member site '("same-origin" "none"))))
     "request comes from another site"]
    [else #f]))

(define/contract (header-ref req name)
  (-> request? bytes? (or/c string? #f))
  (define h (headers-assq* name (request-headers/raw req)))
  (and h (bytes->string/latin-1 (header-value h))))

(define/contract (local-host? host)
  (-> string? boolean?)
  (and (member (string-downcase (regexp-replace #rx":[0-9]+$" host ""))
               '("localhost" "127.0.0.1" "[::1]"))
       #t))

;; Empty segments are allowed here since "/rest/fs/" ends in one.
(define/contract (safe-url-segment? s)
  (-> (or/c string? symbol?) boolean?)
  (and (string? s) ; net/url gives 'up and 'same for ".." and "."
       (or (string=? s "") (safe-segment? s))))

;; A single file or directory name
(define/contract (safe-segment? s)
  (-> string? boolean?)
  (and (not (member s '("" "." "..")))
       (not (regexp-match? #rx"[/\\\\\0]" s))))

;; "dir/file.html.pm": relative, with "/" as separator on every platform
(define/contract (safe-relative-path? s)
  (-> string? boolean?)
  (andmap safe-segment? (regexp-split #rx"/" s))) ; unlike string-split, keeps ""

;; For functions that only accept paths that were checked already
(define project-path/c (and/c string? safe-relative-path?))

(module+ test
  (require rackunit racket/promise net/url-string)

  (define (req path . headers)
    (make-request #"GET" (string->url (string-append "http://x" path))
                  (for/list ([h headers]) (header (car h) (cdr h)))
                  (delay '()) #f "127.0.0.1" 8000 "127.0.0.1"))
  (define host '(#"Host" . #"localhost:8000"))
  (define (ok? #:local [local? #t] . args)
    (not (request-problem (apply req args) #:local-only? local?)))

  (check-true (ok? "/rest/fs/a.html.pm" host) "tools without Origin")
  (check-true (ok? "/rpc/file.read" host '(#"Origin" . #"http://localhost:8000")
                   '(#"Sec-Fetch-Site" . #"same-origin")))
  (check-false (ok? "/rpc/file.read" host '(#"Origin" . #"http://evil.example")))
  (check-false (ok? "/rpc/file.read" host '(#"Origin" . #"null")))
  (check-false (ok? "/rpc/file.read" host '(#"Origin" . #"http://localhost:3000")))
  (check-false (ok? "/rest/fs/" host '(#"Sec-Fetch-Site" . #"cross-site")))
  (check-false (ok? "/rest/fs/" host '(#"Sec-Fetch-Site" . #"same-site")))
  (check-false (ok? "/a.html" '(#"Host" . #"evil.example:8000")) "DNS rebinding")
  (check-true (ok? #:local #f "/a.html" '(#"Host" . #"192.168.0.7:8000")))
  (check-false (ok? "/rest/fs/%2e%2e/x" host))
  (check-false (ok? "/rest/fs/..%2Fx" host))
  (check-false (ok? "/../x" host))

  (check-true (safe-relative-path? "dir/a file.html.pm"))
  (for ([bad '("" "/etc/passwd" "../x" "a/../../x" "a//b" "./a" "a/" "a\\b" "a\0b")])
    (check-false (safe-relative-path? bad) bad)))
