#lang racket

;;; API: run filesystem operations


(require "../http-util.rkt")
(require "../logger.rkt")
(require "../guard.rkt")
(require json)
(require web-server/http/request-structs)

(provide fs-handler
         get-op-hash
         fs-answer)


;; return spec for file operation
(define/contract (fs-answer errno [message ""])
  (->* (integer?) (jsexpr?) jsexpr?)
  (hasheq 'errno errno
          'message message))

(define CUSTOMIZED-ERRNO -1)

;; select matched handler from `handler-map` to respond to the `req`.
;; the value of handler-map must be taking one or two positional
;; arguments. If it takes one argument, url-parts will be converted to
;; a path and passed into the function. If two arguments, `req`
;; binding `data` will be passed as bytes to the second argument.
(define/contract (fs-handler req url-parts op-hash)
  (-> request? (listof string?) (hash/c bytes? procedure?) jsexpr?)
  (define url-path (if (empty? url-parts)
                       (build-path ".")
                       (apply build-path url-parts)))
  (define bindings (request-bindings/raw req))
  (define fs-keys (list #"op" #"data" #"mtime"))
  (define binding-assoc (map (lambda (k)
                              (cons k
                                    (get-binding-value k bindings)))
                             fs-keys))
  (define binding-hash (make-hash binding-assoc))
  (log-rest-debug "binding-hash is ~s" binding-hash)
  (handle-filesystem-op url-path binding-hash op-hash))


(define/contract (handle-filesystem-op url-path binding-hash op-hash)
  (-> (and/c path? relative-path?) (hash/c bytes? (or/c false? bytes?))
      (hash/c bytes? procedure?) jsexpr?)
  (define opname (hash-ref binding-hash #"op" false))
  (define op (hash-ref op-hash opname false))
  (define data (hash-ref binding-hash #"data" false))
  (define mtime (hash-ref binding-hash #"mtime" false))
  (cond [(not op)
         (fs-answer CUSTOMIZED-ERRNO (format "unknown op ~a" opname))]
        [(and (= (procedure-arity op) 2) (not data))
         (fs-answer CUSTOMIZED-ERRNO (format "~a: data parameter not found" opname))]
        [(= (procedure-arity op) 3)
         ((op-sanity-checker op) url-path data mtime)]
        [(= (procedure-arity op) 2)
         ;; data sometimes is a path, sometimes is real data.
         ;; let ops decide whether to convert bytes to path
         ((op-sanity-checker op) url-path data)]
        [(= (procedure-arity op) 1)
         ((op-sanity-checker op) url-path)]
        [else
          (fs-answer CUSTOMIZED-ERRNO "internal error. arity isn't 1, 2 or 3")]))


;; Sanity check all arguments passed to the given function
;;
;; TOOD: define our own exn here and let func throws exception (fs
;; exception, our own exception, and catch those exceptions here)
(define/contract (op-sanity-checker func)
  (-> procedure? procedure?)
  (define (fs-op-with-handlers op)
    (lambda args
      (with-handlers
          ([exn:fail:filesystem:errno?
            (lambda (e)
              (let [(errno-pair (exn:fail:filesystem:errno-errno e))]
                (fs-answer (car errno-pair) (exn-message e))))]
           [exn:fail:filesystem:exists?
            (lambda (e)
              (fs-answer 17 (exn-message e)))]
           [exn:fail:filesystem?
            (lambda (e)
              (fs-answer CUSTOMIZED-ERRNO (exn-message e)))])
        (let [(ret (apply op args))]
          (if (void? ret)
              (fs-answer 0)
              (fs-answer 0 ret))))))
  (lambda (src-path . data-mtime)
    (cond [(not (relative-path? src-path))
           (fs-answer CUSTOMIZED-ERRNO
                      (format "src must be relative path: ~s" src-path))]
          [else
           (apply (fs-op-with-handlers func) (cons src-path data-mtime))])))


(define/contract (mkdir-op src)
  (-> relative-path? void?)
  (log-rest-debug "mkdir-op ~a" src)
  (make-directory src))


(define/contract (rm-op src)
  (-> relative-path? void?)
  (log-rest-debug "rm-op ~a" src)
  (delete-directory/files src))


(define/contract (mv-op src data)
  (-> relative-path? bytes? void?)
  (define dst (bytes->path data))
  (unless (safe-relative-path? (bytes->string/utf-8 data #\?))
    (raise (make-exn:fail:filesystem
            (format "destination must be inside the project: ~a" dst)
            (current-continuation-marks))))
  (log-rest-debug "mv-op ~a ~a" src dst)
  (rename-file-or-directory src dst))


(define/contract (consistency-check mtime filepath)
  (-> integer? (or/c path? string?) boolean?)
  (cond [(= mtime 0)
         ;; mtime is 0, meaning no need to check
         true]
        [(not (file-exists? filepath))
         ;; mtime exist, so filepath must exist
         false]
        [else
         ;; compare mtime of the file
         (= mtime (file-or-directory-modify-seconds filepath))]))


(define/contract (write-op src data mtime-bytes)
  (-> relative-path? bytes? (or/c bytes? false?) integer?)
  (log-rest-debug
   "write-op ~a [text of length ~s]. mtime is ~a"
   src (bytes-length data) mtime-bytes)
  (define mtime-string  (if mtime-bytes
                            (bytes->string/utf-8 mtime-bytes)
                            "0"))
  (define mtime (string->number mtime-string))
  ;; consistency check; check mtime
  (when (not (consistency-check mtime src))
    (raise (exn:fail:filesystem:errno "Stale file"
                                      (current-continuation-marks)
                                      '(116 . posix))))
  ;; otherwise write the file
  (call-with-atomic-output-file src
    (lambda (out path)
      (display data out)))
  ;; return mtime
  (file-or-directory-modify-seconds src))

(define/contract (ls-op src)
  (-> relative-path? jsexpr?)
  (log-rest-debug "ls-op ~a" src)
  (define names (map path->string (directory-list src)))
  (map (lambda (n)
         (if (directory-exists? (build-path src n))
             (string-append n "/")
             n))
       names))


;;;; POST /fs/$path
(define/contract (get-op-hash)
  (-> (hash/c bytes? procedure?))
  (hash #"mv" mv-op
        #"mkdir" mkdir-op
        #"rm" rm-op
        #"write" write-op
        #"ls" ls-op))

(module+ test
  (require rackunit)

  ;; helper check functions
  (define (check-fs-answer-errno-equal? a b)
    (check-equal? (hash-ref a 'errno) (hash-ref b 'errno)))


  ;; test handle-fileystem-op

  ;; test it will return fs-answer when bindings are missing
  (check-fs-answer-errno-equal?
   (fs-answer CUSTOMIZED-ERRNO "")
   (handle-filesystem-op
    (string->path "hello/go")
    (hash #"op" #"mv")
    (hash #"mv" (lambda (src dst)
                  (void)))))

  (check-fs-answer-errno-equal?
   (fs-answer CUSTOMIZED-ERRNO "")
   (handle-filesystem-op
    (string->path "hello/go")
    (hash #"unknown" #"unknown")
    (hash #"mv" (lambda (src dst)
                  (void)))))

  ;; test it will pass the correct parameter inside
  (check-fs-answer-errno-equal?
   (fs-answer 0)
   (handle-filesystem-op
    (string->path "src")
    (hash #"op" #"myop" #"data" #"second-arg")
    (hash #"myop" (lambda (src)
                    (check-equal? src
                                  (string->path "src"))))))

  (check-fs-answer-errno-equal?
   (fs-answer 0)
   (handle-filesystem-op
    (string->path "src")
    (hash #"op" #"myop" #"data" #"second-arg\1")
    (hash #"myop" (lambda (src dst)
                    (check-equal? src (string->path "src"))
                    (check-equal? dst #"second-arg\1")))))

  ;; test whether handle-filesystem-op would return what the actual op
  ;; returns
  (check-equal?
   (fs-answer 0 (list "1" "2"))
   (handle-filesystem-op
    (string->path "src")
    (hash #"op" #"ls")
    (hash #"ls" (lambda (src)
                  (list "1" "2")))))

  ;; test whether handle-filesystem-op would return fs-answer when
  ;; the actual op throws exceptions
  (check-equal?
   (fs-answer CUSTOMIZED-ERRNO "s")
   (handle-filesystem-op
    (string->path "src")
    (hash #"op" #"ls")
    (hash #"ls" (lambda (src)
                  (raise (make-exn:fail:filesystem
                          "s"
                          (current-continuation-marks)))))))

  ;; test consistency-check logic
  (check-equal? (consistency-check 0 "file-not-found") #t)

  (check-equal? (consistency-check 155028 "file-being-removed") #f)

  (let [(tmp (make-temporary-file))]
    (let [(f-mtime (file-or-directory-modify-seconds tmp))]
      (check-equal? (consistency-check f-mtime tmp) #t)
      ;; mtime is smaller, the tmp is updated
      (check-equal? (consistency-check (- f-mtime 1) tmp) #f)
      ;; time fast forward
      (check-equal? (consistency-check (+ f-mtime 1) tmp) #f)
      ;; now remove the file and check again
      (check-equal? (consistency-check f-mtime tmp) #t)
      (delete-file tmp)
      (check-equal? (consistency-check f-mtime tmp) #f)))

  ;; test handle-filesystem-op return errno
  (check-equal?
   (fs-answer 129 "s")
   (handle-filesystem-op
    (string->path "src")
    (hash #"op" #"ls")
    (hash #"ls" (lambda (src)
                  (raise (make-exn:fail:filesystem:errno
                          "s"
                          (current-continuation-marks)
                          (cons 129 'windows)))))))

  ;; test fs-handler
  ;; exercise the full path from accepting request to handle request
  (define mv-request-url-parts (list "src" "path1"))
  (define mv-request
    (make-test-request "fs" mv-request-url-parts
                       (hash #"op" #"mv"
                             #"data" #"/dst/path2")))

  (check-equal?
   (fs-handler mv-request mv-request-url-parts
               (hash #"mv" (lambda (src dst)
                             (check-equal? src (build-path "src" "path1"))
                             ;; dst here is bytes!
                             (check-equal? dst #"/dst/path2"))))
   (fs-answer 0))


  )
