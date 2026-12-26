#lang racket/base
(module setup racket/base
  (provide (all-defined-out))
  (define command-char #\@))
(provide em)
(define (em . xs) `(em ,@xs))
