#lang racket/base

;; Everything that reads or changes the project's files and directories

(require json
         racket/contract
         racket/file
         racket/format
         racket/path
         racket/string
         (only-in pollen/file
                  markup-source? markdown-source? preproc-source? pagetree-source?)
         "errors.rkt"
         "version.rkt"
         "../guard.rkt")

(provide project-list
         file-read
         file-write
         directory-create
         entry-move
         entry-trash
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

;; One change at a time. Otherwise two editors could both pass the version check,
;; or a file could be saved to its old path while it is being moved.
(define project-lock (make-semaphore 1))

;; Pollen's render cache knows a file by its path and its modification time in
;; whole seconds. Without a time that was not used before, it would show the old
;; page after a second save within a second, or after another file took the path.
(define latest-seconds 0)
(define/contract (touch path [old-seconds 0])
  (->* (project-path/c) (exact-integer?) void?)
  (set! latest-seconds (max (current-seconds) (add1 latest-seconds) (add1 old-seconds)))
  (file-or-directory-modify-seconds path latest-seconds))

(define/contract (exists? path)
  (-> project-path/c boolean?)
  (or (file-exists? path) (directory-exists? path) (link-exists? path))) ; a link may be broken

(define/contract (check-exists path)
  (-> project-path/c void?)
  (unless (exists? path) (fail 'not_found "no such file or directory: ~a" path)))

(define/contract (check-new path)
  (-> project-path/c void?)
  (when (exists? path) (fail 'conflict "~a already exists" path))
  (unless (directory-exists? (or (path-only path) (current-directory)))
    (fail 'not_found "no such directory: ~a" (path-only path))))

(define/contract (file-write path content base-version)
  (-> project-path/c string? (or/c string? #f) jsexpr?)
  (define bytes (string->bytes/utf-8 content))
  (call-with-semaphore
   project-lock
   (λ ()
     (cond
       [(not base-version) (check-new path)]
       [(not (file-exists? path)) (fail 'conflict "~a was deleted or moved" path)]
       [(not (equal? base-version (version-of (file->bytes path))))
        (fail 'conflict "~a was changed by another program" path)])
     ;; Writes a temporary file and renames it, so a crash cannot truncate the
     ;; original. The original's permissions are kept.
     (define mode (and (file-exists? path) (file-or-directory-permissions path 'bits)))
     (define old-seconds (file-or-directory-modify-seconds path #f (λ () 0)))
     (call-with-atomic-output-file path (λ (out temporary) (write-bytes bytes out)))
     (when mode (file-or-directory-permissions path mode))
     (touch path old-seconds)))
  (hasheq 'version (version-of bytes)))

;; ---------------------------------------------------------------- entries

(define/contract (directory-create path)
  (-> project-path/c jsexpr?)
  (call-with-semaphore
   project-lock
   (λ ()
     (check-new path)
     (make-directory path)))
  (hasheq))

(define/contract (entry-move from to)
  (-> project-path/c project-path/c jsexpr?)
  (call-with-semaphore
   project-lock
   (λ ()
     (check-exists from)
     (when (string-prefix? to (string-append from "/"))
       (fail 'bad_request "~a cannot be moved into itself" from))
     (define new-case? (same-entry? from to))
     (unless new-case? (check-new to))
     (rename-file-or-directory from to new-case?)
     (when (file-exists? to) (touch to))))
  (hasheq))

;; Whether these are two spellings of one name, as "a.txt" and "A.txt" are on
;; most Macs and on Windows
(define/contract (same-entry? a b)
  (-> project-path/c project-path/c boolean?)
  (and (string=? (string-foldcase a) (string-foldcase b))
       (exists? b)
       (= (file-or-directory-identity a #t) (file-or-directory-identity b #t))))

;; Pollen renders and publishes hidden directories, which would put deleted
;; drafts on the web. It does skip any directory called "CVS". (It also skips
;; "compiled", but `raco pollen reset` and many people delete those.)
(define trash-root ".pollen-rock-trash")
(define trash (string-append trash-root "/CVS"))

(define/contract (entry-trash path)
  (-> project-path/c jsexpr?)
  (define trash-path
    (call-with-semaphore
     project-lock
     (λ ()
       (check-exists path)
       (when (string-prefix? (string-append path "/") (string-append trash-root "/"))
         (fail 'bad_request "~a is the trash" path))
       (define trash-path (string-append (new-trash-directory) "/" path))
       (make-parent-directory* trash-path)
       (rename-file-or-directory path trash-path)
       trash-path)))
  (hasheq 'trashPath trash-path))

;; One for each deletion, so that things with the same name do not collide. The
;; path inside it is the original one, so that people can find things.
(define/contract (new-trash-directory)
  (-> project-path/c)
  (make-directory* trash)
  (define ignore (build-path trash-root ".gitignore"))
  (unless (file-exists? ignore) (display-to-file "*\n" ignore))
  (define now (seconds->date (current-seconds)))
  (define (digits n) (~r n #:min-width 2 #:pad-string "0"))
  (define name
    (string-append* (number->string (date-year now)) "-" (digits (date-month now)) "-" (digits (date-day now))
                    "T" (map digits (list (date-hour now) (date-minute now) (date-second now)))))
  (let loop ([n 1])
    (define directory (format "~a/~a~a" trash name (if (= n 1) "" (format "-~a" n))))
    (cond
      [(directory-exists? directory) (loop (add1 n))]
      [else (make-directory directory) directory])))

(module+ test
  (require rackunit
           (only-in pollen/private/file-utils special-path?))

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
     "directories"
     (directory-create "new")
     (directory-create "new/inner")
     (check-true (directory-exists? "new/inner"))
     (check-equal? (failure (λ () (directory-create "new"))) 'conflict)
     (check-equal? (failure (λ () (directory-create "b.txt"))) 'conflict)
     (check-equal? (failure (λ () (directory-create "missing/inner"))) 'not_found))

    (test-case
     "move"
     (make-directory "from")
     (display-to-file "x" "from/x")
     (display-to-file "y" "y")
     (entry-move "from/x" "from/z")
     (entry-move "from" "to")
     (check-equal? (file->string "to/z") "x")
     (check-false (directory-exists? "from"))
     (check-equal? (failure (λ () (entry-move "to/z" "y"))) 'conflict)
     (check-equal? (failure (λ () (entry-move "y" "to"))) 'conflict)
     (check-equal? (file->string "y") "y")
     (check-equal? (failure (λ () (entry-move "gone" "g"))) 'not_found)
     (check-equal? (failure (λ () (entry-move "y" "missing/y"))) 'not_found)
     (check-equal? (failure (λ () (entry-move "to" "to/inside"))) 'bad_request)
     (entry-move "y" "Y")
     (check-not-false (member (string->path "Y") (directory-list)))
     (check-false (member (string->path "y") (directory-list))))

    (test-case
     "a moved file does not keep the time of the one it replaces"
     (for ([name '("p" "q")])
       (display-to-file name name)
       (file-or-directory-modify-seconds name 1000000000))
     (entry-move "p" "old")
     (entry-move "q" "p")
     (check-false (= (file-or-directory-modify-seconds "p") (file-or-directory-modify-seconds "old")))
     (check-true (> (file-or-directory-modify-seconds "p") 1000000000)))

    (test-case
     "trash"
     (make-directory* "t/deep")
     (display-to-file "one" "t/deep/f")
     (define first-path (hash-ref (entry-trash "t/deep/f") 'trashPath))
     (display-to-file "two" "t/deep/f")
     (define second-path (hash-ref (entry-trash "t/deep/f") 'trashPath))
     (check-false (file-exists? "t/deep/f"))
     (check-equal? (map file->string (list first-path second-path)) '("one" "two"))
     (check-regexp-match #rx"^[.]pollen-rock-trash/CVS/[-T0-9]+/t/deep/f$" first-path)
     (entry-move first-path "t/deep/f")
     (check-equal? (file->string "t/deep/f") "one")
     (define directory-path (hash-ref (entry-trash "t") 'trashPath))
     (check-equal? (file->string (string-append directory-path "/deep/f")) "one")
     (check-equal? (failure (λ () (entry-trash "t"))) 'not_found)
     (for ([path (list trash-root trash second-path)])
       (check-equal? (failure (λ () (entry-trash path))) 'bad_request)))

    (test-case
     "Pollen neither renders nor publishes the trash"
     (check-true (special-path? trash)))

    (test-case
     "a link is moved, not what it points to"
     (make-directory "real")
     (display-to-file "kept" "real/f")
     (make-file-or-directory-link "real" "link")
     (make-file-or-directory-link "nowhere" "broken")
     (entry-trash "link")
     (entry-trash "broken")
     (check-false (or (link-exists? "link") (link-exists? "broken")))
     (check-equal? (file->string "real/f") "kept"))

    (test-case
     "files that cannot be read"
     (check-equal? (failure (λ () (file-read "missing"))) 'not_found)
     (call-with-output-file "binary" (λ (out) (write-bytes (bytes 137 255 0) out)))
     (check-equal? (failure (λ () (file-read "binary"))) 'not_text)))

  (delete-directory/files root))
