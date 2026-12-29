#lang racket

(require json)
(require net/url-string)
(require (prefix-in pollen: pollen/file))
(require web-server/http/request-structs)
(require racket/exn)

(require "../logger.rkt")
(require "../http-util.rkt")
(require (only-in "../rpc/render.rkt" render-page))

(provide render-handler do-render)

;;;; POST /render/$path

;; errno 1 means render failed, 0 means render succeeded.
;; In either case, the output location will be returned
(define/contract (render-answer errno location)
  (-> integer? string? jsexpr?)
  (hasheq 'errno errno
          'location location))

;; take a matched url parts, render the file on disk.
;; renderer must return bool to indicate the success of rendering.
(define/contract (render-handler req url-parts renderer)
  (-> request? (listof string?) (-> path? boolean?) jsexpr?)
  (define source-path (apply build-path url-parts))
  (define output-path (pollen:->output-path source-path))
  (define output-url (relative-path->relative-url-string output-path))
  (with-handlers
      ([exn:fail? (lambda (e)
                    (log-rest-debug
                     "exception occurred when rendering ~a: ~a"
                     source-path (exn->string e))
                    (render-answer 1 output-url))])
    (cond [(equal? source-path output-path)
           (log-rest-debug "No need to render file ~a" output-path)
           (render-answer 0 output-url)]
          [(renderer (build-path (current-directory) source-path))
           (log-rest-debug "rendered file ~a -> ~a"
                           source-path output-url)
           (render-answer 0 output-url)]
          [else
           (log-rest-debug "Failed to render file ~a" source-path)
           (render-answer 1 output-url)])))

(define/contract (do-render source-path)
  (-> path? boolean?)
  (define problem (render-page source-path))
  (when problem (log-rest-debug "~a: ~a" source-path problem))
  (not problem))


(module+ test
  (require rackunit)

  ;; test render-handler
  (define render-pm-url-parts (list "blog" "1.html.pm"))
  (define render-pm-request
    (make-test-request "render" render-pm-url-parts
                       (hash)))

  ;; test render-handler passes the correct source-path
  (let [(source-path (make-parameter "unknown"))]
    (check-equal?
     (render-answer 0 "blog/1.html")
     (render-handler render-pm-request
                     render-pm-url-parts
                     (lambda (src-path)
                       (source-path src-path)
                       true)))
    (check-equal? (source-path) (build-path (current-directory) "blog/1.html.pm")))

  ;; render-handler returns source path directory because
  ;; the rendering target is not a pollen source
  (define render-html-url-parts (list "blog" "2.html"))
  (define render-html-request
    (make-test-request "render" render-html-url-parts (hash)))

  (check-equal?
   (render-answer 0 "blog/2.html")
   (render-handler render-html-request
                   render-html-url-parts
                   (lambda (src-path)
                     (raise (make-exn:fail "s"
                                           (current-continuation-marks))))))

  ;; TODO: test render-handler handles correct path format in Windows

  ;; test render-handler returns jsexp when renderer throws exceptions
  (check-equal?
   (render-answer 1 "blog/1.html")
   (render-handler
    render-pm-request
    render-pm-url-parts
    (lambda (source-path)
      (raise (make-exn:fail:filesystem:exists "s"
                                              (current-continuation-marks))))))


  )
