#lang racket

(require racket/runtime-path)

(provide (all-defined-out))

;;; Command Line options

;; server's port
(define server-port (make-parameter 8000))
;; #f means every network interface (--public)
(define listen-ip (make-parameter "127.0.0.1"))
(define log-level (make-parameter 'info))

;;; Runtime root for the whole project
(define-runtime-path runtimeroot "..")
(define editor-root (build-path runtimeroot "editor" "build"))
;; the TypeScript editor that will replace the one above
(define next-editor-root (build-path runtimeroot "web" "dist"))

;; limits for running one document (see rpc/build.rkt)
(define build-seconds (make-parameter 60))
(define build-megabytes (make-parameter 1024))

(define max-request-bytes (* 16 1024 1024))
