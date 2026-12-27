#lang racket/base

;; POST /rpc/<method>. The messages are defined in protocol/schema.json, and
;; web/tests/integration checks this server against that file.

(require json
         racket/contract
         racket/dict
         racket/set
         web-server/http
         "build.rkt"
         "errors.rkt"
         "files.rkt"
         "preview.rkt"
         "project.rkt"
         "watch.rkt"
         "../guard.rkt"
         "../logger.rkt")

(provide rpc-handler)

;; Checks of parameters: each returns the value, or fails.

(define/contract (check-path v)
  (-> any/c project-path/c)
  (unless (and (string? v) (safe-relative-path? v))
    (fail 'bad_request "not a path inside the project: ~s" v))
  v)

(define/contract (check-directory v)
  (-> any/c (or/c "" project-path/c))
  (if (equal? v "") v (check-path v)))

(define/contract (check-string v)
  (-> any/c string?)
  (if (string? v) v (fail 'bad_request "expected a string: ~s" v)))

(define/contract (check-boolean v)
  (-> any/c boolean?)
  (if (boolean? v) v (fail 'bad_request "expected true or false: ~s" v)))

(define/contract (check-string-or-null v)
  (-> any/c (or/c string? #f))
  (and v (check-string v))) ; JSON null arrives as #f

(define/contract (check-example v)
  (-> any/c example?)
  (if (example? v) v (fail 'bad_request "expected an example: ~s" v)))

(define/contract (check-target v)
  (-> any/c (or/c target/c #f))
  (if (or (not v) (target/c v)) v (fail 'bad_request "expected a target such as \"html\", or null: ~s" v)))

;; Each method's function, and the names and checks of its arguments in order
(define methods
  (hash "project.list" `(,project-list (path . ,check-directory))
        "project.watch" `(,project-watch)
        "project.sources" `(,project-sources)
        "project.clean" `(,project-clean)
        "project.render" `(,project-render)
        "server.status" `(,server-status)
        "server.restart" `(,server-restart)
        "file.read" `(,file-read (path . ,check-path))
        "file.write" `(,file-write (path . ,check-path)
                                   (content . ,check-string)
                                   (baseVersion . ,check-string-or-null))
        "directory.create" `(,directory-create (path . ,check-path))
        "entry.move" `(,entry-move (from . ,check-path) (to . ,check-path) (deleteOutput . ,check-boolean))
        "entry.delete" `(,entry-delete (path . ,check-path) (deleteOutput . ,check-boolean))
        "document.build" `(,document-build (path . ,check-path) (target . ,check-target))
        "document.preview" `(,document-preview (path . ,check-path)
                                               (text . ,check-string)
                                               (example . ,check-example))))

;; -> a JSON object, or a procedure that writes a stream of them
(define/contract (call method params)
  (-> string? jsexpr? (or/c jsexpr? procedure?))
  (define found (hash-ref methods method (λ () (fail 'not_found "no such method: ~a" method))))
  (define-values (run expected) (values (car found) (cdr found)))
  (unless (and (hash? params) (equal? (list->set (hash-keys params)) (list->set (map car expected))))
    (fail 'bad_request "~a takes exactly: ~a" method (map car expected)))
  (apply run (for/list ([(name check) (in-dict expected)])
               (check (hash-ref params name)))))

(define/contract (rpc-handler req method)
  (-> request? string? response?)
  (with-handlers ([rpc-error? (λ (e) (error-response (rpc-error-code e) (rpc-error-message e)))]
                  [exn:fail? (λ (e)
                               (log-rest-error "~a: ~a" method (exn-message e))
                               (error-response 'internal (exn-message e)))])
    (define result (call method (request-json req)))
    (if (procedure? result)
        (response/output #:mime-type #"application/x-ndjson" #:headers no-store result)
        (response/jsexpr result #:headers no-store))))

;; Requiring this content type means a page on another site cannot send the
;; request at all without the browser asking us first.
(define/contract (request-json req)
  (-> request? jsexpr?)
  (define type (header-ref req #"Content-Type"))
  (unless (and type (regexp-match? #rx"^application/json *(;|$)" type))
    (fail 'bad_request "Content-Type must be application/json"))
  (with-handlers ([exn:fail? (λ (e) (fail 'bad_request "the body is not valid JSON"))])
    (define body (bytes->jsexpr (or (request-post-data/raw req) #"") #:null #f))
    (if (eof-object? body) (error "empty") body)))

(define no-store (list (header #"Cache-Control" #"no-store")))

(define/contract (error-response code message)
  (-> error-code/c string? response?)
  (response/jsexpr
   #:code (case code
            [(bad_request not_text not_buildable) 400]
            [(not_found) 404]
            [(conflict) 409]
            [else 500])
   #:headers no-store
   (hasheq 'error (hasheq 'code (symbol->string code) 'message message))))

(module+ test
  (require rackunit)

  (define (failure method params)
    (with-handlers ([rpc-error? rpc-error-code]) (call method params) #f))

  (check-equal? (failure "no.such" (hasheq)) 'not_found)
  (check-false (failure "project.list" (hasheq 'path "")))
  (for ([params (list (hasheq) (hasheq 'path "" 'extra 1) (hasheq 'path 1) (hasheq 'path #f) '() "x")])
    (check-equal? (failure "project.list" params) 'bad_request (format "~s" params)))
  (for ([path '("" "../x" "/etc/hosts" "dir/../../x" "dir//x" "a\\b")])
    (for ([method '("file.read" "directory.create")])
      (check-equal? (failure method (hasheq 'path path)) 'bad_request path))
    (check-equal? (failure "document.build" (hasheq 'path path 'target #f)) 'bad_request path))
  (for ([target '("" 1 "../x" "a b" "x.y")])
    (check-equal? (failure "document.build" (hasheq 'path "a.poly.pm" 'target target)) 'bad_request))
  (check-equal? (failure "entry.move" (hasheq 'from "a" 'to "../a" 'deleteOutput #t)) 'bad_request)
  (check-equal? (failure "entry.move" (hasheq 'from "../a" 'to "a" 'deleteOutput #t)) 'bad_request)
  (check-equal? (failure "entry.delete" (hasheq 'path "../a" 'deleteOutput #t)) 'bad_request)
  (check-equal? (failure "entry.delete" (hasheq 'path "a" 'deleteOutput "yes")) 'bad_request)
  (for ([example (list "x" (hasheq 'source "x") (hasheq 'source "x" 'at -1 'inline #t) (hasheq 'source "x" 'at #f 'inline #f 'more 1))])
    (check-equal? (failure "document.preview" (hasheq 'path "a.html.pm" 'text "" 'example example)) 'bad_request))
  (check-equal? (failure "file.write" (hasheq 'path "a" 'content #f 'baseVersion #f)) 'bad_request))
