#lang racket/base

;; Sends files so that a browser does not load again what it has. The web server's own
;; handler of files neither compresses them nor asks whether they are known already.

(require racket/contract
         racket/file
         racket/list
         racket/path
         web-server/http
         web-server/private/mime-types
         "guard.rkt"
         "rpc/compress.rkt"
         "rpc/version.rkt")

(provide file-response)

(define max-bytes (* 16 1024 1024)) ; read into memory at once

(define usual-type (make-path->mime-type (collection-file-path "mime.types" "web-server" "default-web-root")))
(define/contract (mime-type path)
  (-> path? bytes?)
  (case (path-get-extension path)
    [(#".html") #"text/html; charset=utf-8"]
    [(#".css") #"text/css; charset=utf-8"]
    [(#".js" #".mjs") #"text/javascript; charset=utf-8"]
    [(#".svg") #"image/svg+xml"]
    [(#".woff2") #"font/woff2"]
    [else (or (usual-type path) #"application/octet-stream")]))

(define/contract (text? type)
  (-> bytes? boolean?)
  (regexp-match? #rx#"^text/|json|xml" type))

;; Compressing the editor takes longer than sending it. path -> (list etag headers content)
(define compressed (make-hash))

;; A file, or #f if the web server has to send it: because it is large, or only a part of
;; it is wanted. `forever?`: whether the browser never has to ask again, because another
;; version would have another address. It gets the contents, to compare them with that.
(define/contract (file-response req path [forever? (λ (_) #f)] #:keep? [keep? #f])
  (->* (request? path?) ((-> bytes? boolean?) #:keep? boolean?) (or/c response? #f))
  (cond
    [(or (not (file-exists? path)) (header-ref req #"Range") (> (file-size path) max-bytes)) #f]
    [else
     (define content (file->bytes path))
     (define etag (string->bytes/utf-8 (format "W/\"~a\"" (substring (version-of content) 0 20))))
     (define type (mime-type path))
     (define caching
       (list (header #"ETag" etag)
             (header #"Vary" #"Accept-Encoding")
             (header #"Cache-Control" (if (forever? content) #"public, max-age=31536000, immutable" #"no-cache"))))
     (define known (header-ref req #"If-None-Match"))
     (cond
       [(and known (regexp-match? (regexp-quote (subbytes etag 2)) known))
        (response/full 304 #f (current-seconds) type caching '())]
       [else
        (define-values (encoding body)
          (cond
            [(not (text? type)) (values '() content)]
            [keep?
             (define key (cons path (accepts-gzip? req)))
             (define kept (hash-ref compressed key #f))
             (define now
               (if (and kept (equal? (first kept) etag))
                   kept
                   (call-with-values (λ () (compressed-for req content)) (λ (encoding body) (list etag encoding body)))))
             (hash-set! compressed key now)
             (values (second now) (third now))]
            [else (compressed-for req content)]))
        (response/full 200 #f (file-or-directory-modify-seconds path) type (append encoding caching) (list body))])]))

(module+ test
  (require rackunit
           file/gunzip
           net/url-string
           racket/promise)

  (define root (make-temporary-directory))
  (define page (build-path root "a.html"))
  (define text (make-bytes 5000 65))
  (display-to-file text page)
  (define (ask path #:headers [headers '()] [forever? (λ (_) #f)])
    (file-response (make-request #"GET" (string->url "http://localhost/") headers (delay '()) #f "0.0.0.0" 80 "0.0.0.0") path forever?))
  (define (header-of response name)
    (for/first ([one (response-headers response)] #:when (equal? (header-field one) name)) (header-value one)))
  (define (body-of response)
    (define out (open-output-bytes))
    ((response-output response) out)
    (get-output-bytes out))

  (define plain (ask page))
  (check-equal? (body-of plain) text)
  (check-false (header-of plain #"Content-Encoding"))
  (check-equal? (header-of plain #"Cache-Control") #"no-cache")

  (define small (ask page #:headers (list (header #"Accept-Encoding" #"br, gzip"))))
  (check-equal? (header-of small #"Content-Encoding") #"gzip")
  (check-true (< (bytes-length (body-of small)) 100))
  (define unzipped (open-output-bytes))
  (gunzip-through-ports (open-input-bytes (body-of small)) unzipped)
  (check-equal? (get-output-bytes unzipped) text)

  (define (code headers) (response-code (ask page #:headers headers)))
  (define known (list (header #"If-None-Match" (header-of plain #"ETag"))))
  (check-equal? (code known) 304)
  (display-to-file "other" page #:exists 'truncate)
  (check-equal? (code known) 200)

  ;; Not `check-regexp-match`, which takes only strings in some versions of Racket
  (check-true (regexp-match? #rx#"immutable" (header-of (ask page (λ (content) (equal? content #"other"))) #"Cache-Control")))
  (check-false (ask page #:headers (list (header #"Range" #"bytes=0-1"))))
  (check-false (ask (build-path root "none.html")))
  (check-false (ask root))
  (delete-directory/files root))
