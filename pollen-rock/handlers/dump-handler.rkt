#lang racket

(require "../http-util.rkt")
(require "../logger.rkt")
(require json)
(require web-server/http)

(provide (all-defined-out))

(define/contract (dump-handler req url-parts)
  (-> request? (listof string?) jsexpr?)
  (print-request req)
  (log-rest-debug "url: ~s" url-parts)
  "from dump-handler")
