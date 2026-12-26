#lang racket/base

;; project.list, file.read and file.write

(require json
         racket/contract
         racket/file
         racket/path
         (only-in pollen/file
                  markup-source? markdown-source? preproc-source? pagetree-source?)
         "errors.rkt"
         "version.rkt"
         "../guard.rkt")

(provide project-list
         file-read
         file-write
         buildable?)

(define/contract (buildable? path)
  (-> path-string? boolean?)
  (or (markup-source? path) (markdown-source? path) (preproc-source? path) (pagetree-source? path)))

;; "" is the project itself
(define/contract (project-list path)
  (-> (or/c "" project-path/c) jsexpr?)
  (define dir
    (if (string=? path "") (current-directory) (build-path (current-directory) path)))
  (unless (directory-exists? dir)
    (fail 'not_found "no such directory: ~a" path))
  (hasheq 'entries
          (for/list ([name (directory-list dir)])
            (hasheq 'name (path->string name)
                    'kind (if (directory-exists? (build-path dir name)) "directory" "file")))))

(define/contract (file-read path)
  (-> project-path/c jsexpr?)
  (unless (file-exists? path)
    (fail 'not_found "no such file: ~a" path))
  (define bytes (file->bytes path))
  (define content
    (with-handlers ([exn:fail:contract? (λ (e) (fail 'not_text "not a UTF-8 text file: ~a" path))])
      (bytes->string/utf-8 bytes)))
  (hasheq 'content content
          'version (version-of bytes)
          'buildable (buildable? path)))

;; One write at a time, so that two editors cannot both pass the version check
(define write-lock (make-semaphore 1))

(define/contract (file-write path content base-version)
  (-> project-path/c string? (or/c string? #f) jsexpr?)
  (define bytes (string->bytes/utf-8 content))
  (call-with-semaphore
   write-lock
   (λ ()
     (cond
       [(directory-exists? path) (fail 'conflict "~a is a directory" path)]
       [(file-exists? path)
        (define current (version-of (file->bytes path)))
        (cond
          [(not base-version) (fail 'conflict "~a already exists" path)]
          [(not (equal? base-version current)) (fail 'conflict "~a was changed by another program" path)])]
       [base-version (fail 'conflict "~a was deleted or moved" path)]
       [(not (directory-exists? (or (path-only path) (current-directory))))
        (fail 'not_found "no such directory: ~a" (path-only path))])
     ;; Writes a temporary file and renames it, so a crash cannot truncate the
     ;; original. The original's permissions are kept.
     (define mode (and (file-exists? path) (file-or-directory-permissions path 'bits)))
     (define old-seconds (file-or-directory-modify-seconds path #f (λ () 0)))
     (call-with-atomic-output-file path (λ (out temporary) (write-bytes bytes out)))
     (when mode (file-or-directory-permissions path mode))
     ;; Pollen's render cache compares modification times in whole seconds. Move
     ;; the time forward, or a second save within a second would go unnoticed.
     (when (<= (file-or-directory-modify-seconds path) old-seconds)
       (file-or-directory-modify-seconds path (add1 old-seconds)))))
  (hasheq 'version (version-of bytes)))

(module+ test
  (require rackunit)

  (define root (make-temporary-directory))
  (define (failure thunk)
    (with-handlers ([rpc-error? rpc-error-code]) (thunk) #f))

  (parameterize ([current-directory root])
    (test-case
     "write, read and list"
     (make-directory "dir")
     (define version (hash-ref (file-write "dir/a.html.pm" "one ◊" #f) 'version))
     (check-equal? (file-read "dir/a.html.pm")
                   (hasheq 'content "one ◊" 'version version 'buildable #t))
     (check-equal? (hash-ref (project-list "") 'entries)
                   (list (hasheq 'name "dir" 'kind "directory"))))

    (test-case
     "a write must know what it replaces"
     (define version (hash-ref (file-write "b.txt" "one" #f) 'version))
     (check-equal? (failure (λ () (file-write "b.txt" "two" #f))) 'conflict)
     (file-write "b.txt" "two" version)
     (check-equal? (failure (λ () (file-write "b.txt" "three" version))) 'conflict)
     (check-equal? (failure (λ () (file-write "gone.txt" "x" version))) 'conflict)
     (check-equal? (file->string "b.txt") "two"))

    (test-case
     "every write is a second newer, for Pollen's cache"
     (define (seconds) (file-or-directory-modify-seconds "c.txt"))
     (define version (hash-ref (file-write "c.txt" "one" #f) 'version))
     (define before (seconds))
     (file-write "c.txt" "two" version)
     (check-true (> (seconds) before)))

    (test-case
     "files that cannot be read"
     (check-equal? (failure (λ () (file-read "missing"))) 'not_found)
     (call-with-output-file "binary" (λ (out) (write-bytes (bytes 137 255 0) out)))
     (check-equal? (failure (λ () (file-read "binary"))) 'not_text)))

  (delete-directory/files root))
