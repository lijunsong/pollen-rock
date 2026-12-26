#lang racket/base

;; A small project for the tests. Each function stands for something real
;; projects do.

(require pollen/tag)
(provide (all-defined-out))

(define (em . xs) `(em ,@xs))

(define (link url #:class [class "plain"] . xs)
  `(a ((href ,url) (class ,class)) ,@xs))

;; keeps state between calls
(define notes 0)
(define (note . xs)
  (set! notes (add1 notes))
  `(sup ,(number->string notes)))

;; a macro, not a function
(define-syntax-rule (twice x) (list 'span x x))

(define (boom . xs) (error 'boom "went wrong"))

;; changes the page after all calls have returned
(define (root . xs) `(article ,@xs))
