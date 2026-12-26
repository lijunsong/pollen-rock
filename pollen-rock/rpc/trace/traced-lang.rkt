#lang racket/base

;; Pollen's document language with one change: function application, #%app,
;; reports each call. worker.rkt swaps it in for the original.
;;
;; Racket expands macros before it gets to #%app, so macros keep working and are
;; never mistaken for functions. Hygiene keeps this #%app out of pollen.rkt and
;; of code that macros produce, so only calls written in the document count.

(require pollen/private/main-base
         "recorder.rkt"
         (for-syntax racket/base))

(provide (except-out (all-from-out pollen/private/main-base) #%app)
         (rename-out [traced-app #%app]))

(define-syntax (traced-app stx)
  (syntax-case stx ()
    [(_ f . args)
     (and (syntax-position stx) (syntax-span stx))
     (let ([name (syntax->datum #'f)])
       (with-syntax ([name (if (symbol? name) (symbol->string name) "expression")]
                     [position (syntax-position stx)]
                     [span (syntax-span stx)])
         ;; The test is here and not in trace-proc because a document that
         ;; loops makes millions of calls after recording has stopped.
         (syntax/loc stx
           (#%app (let ([proc f])
                    (if recording? (#%app trace-proc proc 'name 'position 'span) proc))
                  . args))))]
    [(_ . rest) (syntax/loc stx (#%app . rest))]))
