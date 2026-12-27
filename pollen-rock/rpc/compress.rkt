#lang racket/base

;; Makes what goes to the browser smaller, which is most of the wait on a slow network

(require (rename-in ffi/unsafe [-> returns]) ; contracts have a -> too
         ffi/unsafe/alloc
         file/gzip
         racket/contract
         web-server/http
         "../guard.rkt")

(provide accepts-gzip?
         gzip-encoding
         compressed-for
         gzip-port
         can-stream?)

(define/contract (accepts-gzip? req)
  (-> request? boolean?)
  (regexp-match? #rx"gzip" (or (header-ref req #"Accept-Encoding") "")))

(define gzip-encoding (header #"Content-Encoding" #"gzip"))
(define worthwhile 300) ; bytes. Fewer fit in one packet anyway.

;; -> the headers that say how a body is sent, and that body
(define/contract (compressed-for req content)
  (-> request? bytes? (values (listof header?) bytes?))
  (if (and (accepts-gzip? req) (> (bytes-length content) worthwhile))
      (values (list gzip-encoding) (gzipped content))
      (values '() content)))

(define/contract (gzipped content)
  (-> bytes? bytes?)
  (define out (open-output-bytes))
  (gzip-through-ports (open-input-bytes content) out #f 0)
  (get-output-bytes out))

;; Racket's own compression cannot send what it has so far, which a stream has to. zlib,
;; which every Mac and nearly every Linux has, can. It also remembers the last 32 KB, so
;; what is sent again, such as the calls of a document after a small change, costs little.
(define zlib (ffi-lib "libz" '("1" #f) #:fail (λ () #f)))

(define-cstruct _z ([next-in _pointer] [avail-in _uint] [total-in _ulong]
                    [next-out _pointer] [avail-out _uint] [total-out _ulong]
                    [msg _pointer] [state _pointer] [zalloc _pointer] [zfree _pointer] [opaque _pointer]
                    [data-type _int] [adler _ulong] [reserved _ulong]))

(define-syntax-rule (zlib-function name type)
  (and zlib (get-ffi-obj name zlib type (λ () #f))))
(define zlib-version (zlib-function "zlibVersion" (_fun returns _bytes)))
(define deflate-init (zlib-function "deflateInit2_" (_fun _z-pointer _int _int _int _int _int _bytes _int returns _int)))
(define deflate (zlib-function "deflate" (_fun _z-pointer _int returns _int)))
(define deflate-end (zlib-function "deflateEnd" (_fun _z-pointer returns _int)))

(define can-stream? (and deflate deflate-init deflate-end #t))

(define chunk 16384)
(define buffer-size (* 2 chunk)) ; first what goes in, then what comes out

;; Freed when nobody uses it any more: the thread of a request can end without notice
(define make-stream
  ((allocator (λ (stream)
                (deflate-end stream)
                (free (z-next-in stream))
                (free stream)))
   (λ ()
     (define stream (cast (malloc 'raw (ctype-sizeof _z)) _pointer _z-pointer))
     (memset stream 0 (ctype-sizeof _z))
     (set-z-next-in! stream (malloc 'raw buffer-size))
     (define-values (best deflated gzip-format most-memory usual) (values 9 8 31 9 0))
     (deflate-init stream best deflated gzip-format most-memory usual (zlib-version) (ctype-sizeof _z))
     stream)))

;; An output port that compresses into `out`. Flushing it sends all there is; closing it
;; ends the compressed data, and leaves `out` open. #f if this system has no zlib.
(define/contract (gzip-port out)
  (-> output-port? (or/c output-port? #f))
  (cond
    [can-stream?
     (define stream (make-stream))
     (define in-buffer (z-next-in stream))
     (define out-buffer (ptr-add in-buffer chunk))
     (define sent (make-bytes chunk))
     (define-values (no-flush sync-flush finish) (values 0 2 4))
     (define (run! size mode)
       (set-z-avail-in! stream size)
       (set-z-next-in! stream in-buffer)
       (let loop ()
         (set-z-next-out! stream out-buffer)
         (set-z-avail-out! stream chunk)
         (deflate stream mode)
         (define made (- chunk (z-avail-out stream)))
         (memcpy sent out-buffer made)
         (write-bytes sent out 0 made)
         (when (= made chunk) (loop)))
       (set-z-next-in! stream in-buffer))
     (make-output-port
      'gzip
      always-evt
      (λ (from start end _non-block? _breakable?)
        (define size (min chunk (- end start)))
        (cond
          [(zero? size) (run! 0 sync-flush) (flush-output out)]
          [else
           (memcpy in-buffer 0 from start size)
           (run! size no-flush)])
        size)
      (λ ()
        (run! 0 finish)
        (flush-output out)))]
    [else #f]))

(module+ test
  (require rackunit
           file/gunzip
           racket/port)

  (define (unzipped content)
    (call-with-output-bytes (λ (out) (gunzip-through-ports (open-input-bytes content) out))))
  (define noise (apply bytes (for/list ([_ 100000]) (random 256))))

  (check-equal? (unzipped (gzipped #"hello")) #"hello")

  (when can-stream?
    (test-case
     "a stream"
     (define out (open-output-bytes))
     (define port (gzip-port out))
     (write-bytes #"first" port)
     (flush-output port)
     (define after-first (file-position out))
     (check-true (> after-first 10) "sent before the end")
     (write-bytes noise port)
     (flush-output port)
     (define after-noise (file-position out))
     (write-bytes (subbytes noise 80000) port)
     (close-output-port port)
     (check-true (< (- (file-position out) after-noise) 1000) "said before")
     (check-equal? (unzipped (get-output-bytes out)) (bytes-append #"first" noise (subbytes noise 80000))))
    (test-case
     "streams that nobody ended"
     (for ([_ 100])
       (define port (gzip-port (open-output-nowhere)))
       (write-bytes noise port))
     (collect-garbage))))
