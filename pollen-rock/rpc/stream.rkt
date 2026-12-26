#lang racket/base

;; Streams of events, one JSON object per line. Blank lines are heartbeats.

(require json
         racket/contract)

(provide event-sender
         heartbeat
         heartbeat-seconds)

;; How often to write something. The web server closes connections that are quiet
;; for a minute, and writing is the only way to notice that a client has gone.
(define heartbeat-seconds 1)

;; Returns a procedure that writes one event, numbered from 1 in "seq"
(define/contract (event-sender out)
  (-> output-port? (-> hash? void?))
  (define seq 0)
  (λ (event)
    (set! seq (add1 seq))
    (write-json (hash-set event 'seq seq) out)
    (newline out)
    (flush-output out)))

(define/contract (heartbeat out)
  (-> output-port? void?)
  (newline out)
  (flush-output out))
