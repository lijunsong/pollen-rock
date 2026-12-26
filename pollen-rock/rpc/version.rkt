#lang racket/base

;; Separate from files.rkt so that the worker can use it without loading the
;; web server.

(require file/sha1
         racket/contract)

(provide version-of
         version/c)

;; Version in protocol/schema.json
(define version/c (and/c string? #px"^[0-9a-f]{64}$"))

(define/contract (version-of bytes)
  (-> bytes? version/c)
  (bytes->hex-string (sha256-bytes bytes)))
