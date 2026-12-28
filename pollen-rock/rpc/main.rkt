#lang racket/base

;; POST /rpc/<method>. The messages are defined in protocol/schema.json, and
;; web/tests/integration checks this server against that file.

(require json
         racket/contract
         racket/dict
         racket/set
         web-server/http
         "build.rkt"
         "compress.rkt"
         "errors.rkt"
         "files.rkt"
         "index.rkt"
         "picture.rkt"
         "preview.rkt"
         "project.rkt"
         "sync.rkt"
         "../guard.rkt"
         "../logger.rkt")

(provide rpc-handler)

;; Whether it is an object with these fields and no others
(define/contract (has-exactly? v fields)
  (-> any/c (listof symbol?) boolean?)
  (and (hash? v) (equal? (list->set (hash-keys v)) (list->set fields))))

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

(define/contract (check-natural v)
  (-> any/c exact-nonnegative-integer?)
  (if (exact-nonnegative-integer? v) v (fail 'bad_request "expected a number from 0: ~s" v)))

(define/contract (check-take v)
  (-> any/c take/c)
  (if (take/c v) v (fail 'bad_request "expected a number that is not too large: ~s" v)))

;; OfForm or OfValue in protocol/schema.json
(define/contract (check-only v)
  (-> any/c only/c)
  (cond [(not v) #f]
        [(has-exactly? v '(form)) (list 'form (check-string (hash-ref v 'form)))]
        [(has-exactly? v '(argument value)) (list 'value (check-string (hash-ref v 'argument)) (check-string (hash-ref v 'value)))]
        [else (fail 'bad_request "expected a form, a value or null: ~s" v)]))

(define/contract (check-string-or-null v)
  (-> any/c (or/c string? #f))
  (and v (check-string v))) ; JSON null arrives as #f

(define/contract (check-example v)
  (-> any/c example?)
  (if (example? v) v (fail 'bad_request "expected an example: ~s" v)))

(define/contract (check-target v)
  (-> any/c (or/c target/c #f))
  (if (or (not v) (target/c v)) v (fail 'bad_request "expected a target such as \"html\", or null: ~s" v)))

(define/contract (check-edit v)
  (-> any/c edit?)
  (if (edit? v) v (fail 'bad_request "expected an edit: ~s" v)))

(define/contract (check-edit-or-null v)
  (-> any/c (or/c edit? #f))
  (and v (check-edit v)))

(define/contract ((check-list check) v)
  (-> (-> any/c any/c) (-> any/c list?))
  (if (list? v) (map check v) (fail 'bad_request "expected a list: ~s" v)))

(define/contract (check-kind v)
  (-> any/c (or/c 'file 'directory))
  (cond [(assoc v '(("file" . file) ("directory" . directory))) => cdr]
        [else (fail 'bad_request "expected \"file\" or \"directory\": ~s" v)]))

;; OpenDocument in protocol/schema.json
(define/contract (check-document v)
  (-> any/c (list/c project-path/c (or/c target/c #f) boolean?))
  (unless (has-exactly? v '(path target build))
    (fail 'bad_request "expected a document: ~s" v))
  (list (check-path (hash-ref v 'path)) (check-target (hash-ref v 'target)) (check-boolean (hash-ref v 'build))))

;; Methods that take things apart before they call the function behind them

(define/contract (sync client have directories opened documents)
  (-> string? (or/c string? #f) list? list? list? (-> output-port? void?))
  (project-sync client have (list directories documents) opened))

;; Tags that are gone meanwhile are left out
(define/contract (tags-read ids)
  (-> (listof string?) jsexpr?)
  (define index (project-index (picture)))
  (hasheq 'tags (for*/hasheq ([id ids] [details (in-value (tag-details index id))] #:when details)
                  (values (string->symbol id) details))))

(define/contract (uses-read id only skip take)
  (-> string? only/c exact-nonnegative-integer? take/c jsexpr?)
  (hasheq 'uses (tag-uses (project-index (picture)) id only skip take)))

(define/contract (given-read id argument skip take)
  (-> string? string? exact-nonnegative-integer? take/c jsexpr?)
  (hasheq 'values (tag-given (project-index (picture)) id argument skip take)))

(define/contract (values-read id argument typed)
  (-> string? string? string? jsexpr?)
  (hasheq 'values (tag-values (project-index (picture)) id argument typed)))

;; Each method's function, and the names and checks of its arguments in order
(define methods
  (hash "project.sync" `(,sync (client . ,check-string)
                               (have . ,check-string-or-null)
                               (directories . ,(check-list check-directory))
                               (opened . ,(check-list check-directory))
                               (documents . ,(check-list check-document)))
        "project.find" `(,project-find (query . ,check-string) (kind . ,check-kind))
        "project.clean" `(,project-clean)
        "project.render" `(,project-render (start . ,check-boolean))
        "server.restart" `(,server-restart)
        "tags.read" `(,tags-read (ids . ,(check-list check-string)))
        "tags.uses" `(,uses-read (id . ,check-string) (only . ,check-only) (skip . ,check-natural) (take . ,check-take))
        "tags.given" `(,given-read (id . ,check-string) (argument . ,check-string) (skip . ,check-natural) (take . ,check-take))
        "tags.values" `(,values-read (id . ,check-string) (argument . ,check-string) (typed . ,check-string))
        "file.read" `(,file-read (path . ,check-path) (known . ,check-string-or-null))
        "file.write" `(,file-write (path . ,check-path)
                                   (baseVersion . ,check-string-or-null)
                                   (edit . ,check-edit))
        "directory.beginnings" `(,directory-beginnings (directory . ,check-directory))
        "directory.create" `(,directory-create (path . ,check-path))
        "entry.move" `(,entry-move (from . ,check-path) (to . ,check-path) (deleteOutput . ,check-boolean))
        "entry.delete" `(,entry-delete (path . ,check-path) (deleteOutput . ,check-boolean))
        "document.build" `(,document-build (path . ,check-path))
        "document.preview" `(,document-preview (path . ,check-path)
                                               (baseVersion . ,check-string-or-null)
                                               (edit . ,check-edit-or-null)
                                               (example . ,check-example))))

;; -> a JSON object, or a procedure that writes a stream of them
(define/contract (call method params)
  (-> string? jsexpr? (or/c jsexpr? procedure?))
  (define found (hash-ref methods method (λ () (fail 'not_found "no such method: ~a" method))))
  (define-values (run expected) (values (car found) (cdr found)))
  (unless (has-exactly? params (map car expected))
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
    (if (procedure? result) (stream-response req result) (json-response req result))))

(define/contract (json-response req result)
  (-> request? jsexpr? response?)
  (define-values (headers content) (compressed-for req (jsexpr->bytes result)))
  (response/full 200 #f (current-seconds) #"application/json; charset=utf-8" (append headers no-store) (list content)))

(define/contract (stream-response req write-events)
  (-> request? (-> output-port? void?) response?)
  (response/output
   #:mime-type #"application/x-ndjson"
   #:headers (if (and (accepts-gzip? req) can-stream?) (cons gzip-encoding no-store) no-store)
   (λ (out)
     (define compressed (and (accepts-gzip? req) (gzip-port out)))
     (write-events (or compressed out))
     (when compressed (close-output-port compressed)))))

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

  (define (bad? method params) (equal? (failure method params) 'bad_request))

  (check-equal? (failure "no.such" (hasheq)) 'not_found)
  (check-false (failure "project.find" (hasheq 'query "" 'kind "file")))
  (for ([params (list (hasheq) (hasheq 'query "") (hasheq 'query "" 'kind "file" 'extra 1) (hasheq 'query 1 'kind "file") (hasheq 'query "" 'kind #f) '() "x")])
    (check-true (bad? "project.find" params) (format "~s" params)))
  (define uses (hasheq 'id "#em" 'only (hasheq 'form "body") 'skip 0 'take 20))
  (define given (hasheq 'id "#em" 'argument "text" 'skip 0 'take 20))
  (for ([(key bad) (hash 'skip '(-1 1.5 "1" #f) 'take '(0 101 1.5 "1" #f))])
    (for ([value bad])
      (check-true (bad? "tags.uses" (hash-set uses key value)) (format "~s ~s" key value))
      (check-true (bad? "tags.given" (hash-set given key value)) (format "~s ~s" key value))))
  (for ([only (list "body" (hasheq) (hasheq 'form 1) (hasheq 'form "body" 'more 1) (hasheq 'argument "text"))])
    (check-true (bad? "tags.uses" (hash-set uses 'only only)) (format "~s" only)))
  (for ([path '("" "../x" "/etc/hosts" "dir/../../x" "dir//x" "a\\b")])
    (check-true (bad? "file.read" (hasheq 'path path 'known #f)) path)
    (check-true (bad? "directory.create" (hasheq 'path path)) path)
    (check-true (bad? "document.build" (hasheq 'path path)) path)
    (check-true (bad? "project.sync" (hasheq 'client "" 'have #f 'directories '() 'opened '() 'documents (list (hasheq 'path path 'target #f 'build #t)))))
    (unless (equal? path "")
      (check-true (bad? "project.sync" (hasheq 'client "" 'have #f 'directories (list path) 'opened '() 'documents '())))
      (check-true (bad? "project.sync" (hasheq 'client "" 'have #f 'directories '() 'opened (list path) 'documents '())))))
  (for ([target '("" 1 "../x" "a b" "x.y")])
    (check-true (bad? "project.sync" (hasheq 'client "" 'have #f 'directories '() 'opened '() 'documents (list (hasheq 'path "a" 'target target 'build #t))))))
  (check-true (bad? "entry.move" (hasheq 'from "a" 'to "../a" 'deleteOutput #t)))
  (check-true (bad? "entry.move" (hasheq 'from "../a" 'to "a" 'deleteOutput #t)))
  (check-true (bad? "entry.delete" (hasheq 'path "../a" 'deleteOutput #t)))
  (check-true (bad? "entry.delete" (hasheq 'path "a" 'deleteOutput "yes")))
  (define edit (hasheq 'from 0 'to 0 'insert ""))
  (for ([example (list "x" (hasheq 'source "x") (hasheq 'source "x" 'at -1 'inline #t) (hasheq 'source "x" 'at #f 'inline #f 'more 1))])
    (check-true (bad? "document.preview" (hasheq 'path "a.html.pm" 'baseVersion #f 'edit #f 'example example))))
  (for ([edit (list #f "x" (hash-set edit 'from -1) (hash-set edit 'from 1) (hash-remove edit 'insert) (hash-set edit 'more 1))])
    (check-true (bad? "file.write" (hasheq 'path "a" 'baseVersion #f 'edit edit)) (format "~s" edit))))
