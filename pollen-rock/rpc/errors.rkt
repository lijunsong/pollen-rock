#lang racket/base

(require racket/contract)

(provide (struct-out rpc-error)
         error-code/c
         fail)

;; ErrorCode in protocol/schema.json
(define error-code/c
  (or/c 'bad_request 'not_found 'conflict 'not_text 'not_buildable 'internal))

(struct/contract rpc-error ([code error-code/c] [message string?]))

(define/contract (fail code fmt . args)
  (->* (error-code/c string?) #:rest list? none/c) ; never returns
  (raise (rpc-error code (apply format fmt args))))
