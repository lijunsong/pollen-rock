#lang racket/base

;; Everything that reads or changes the project's files and directories

(require json
         racket/contract
         racket/file
         racket/path
         racket/string
         (only-in pollen/file
                  markup-source? markdown-source? preproc-source? null-source? scribble-source?
                  ->output-path)
         "errors.rkt"
         "version.rkt"
         "../guard.rkt")

(provide project-list
         file-read
         file-write
         directory-create
         entry-move
         entry-delete
         buildable?
         project-lock)

;; A pagetree is a source too, but Pollen does not render it. A null source is
;; copied as it is, so there is nothing to run.
(define/contract (buildable? path)
  (-> path-string? boolean?)
  (or (markup-source? path) (markdown-source? path) (preproc-source? path)))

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

(define/contract (entry-move from to delete-output?)
  (-> project-path/c project-path/c boolean? jsexpr?)
  (call-with-semaphore
   project-lock
   (λ ()
     (check-exists from)
     (when (string-prefix? to (string-append from "/"))
       (fail 'bad_request "~a cannot be moved into itself" from))
     (define new-case? (same-entry? from to))
     (unless new-case? (check-new to))
     ;; Before the move, because `to` may be the path of the output
     (when delete-output? (delete-output-of from))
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

;; Permanent. A link is deleted, not what it points to.
(define/contract (entry-delete path delete-output?)
  (-> project-path/c boolean? jsexpr?)
  (call-with-semaphore
   project-lock
   (λ ()
     (check-exists path)
     (when delete-output? (delete-output-of path))
     (delete-directory/files path)))
  (hasheq))

(define/contract (delete-output-of path)
  (-> project-path/c void?)
  (define output (and (file-exists? path) (output-of path)))
  (when (and output (file-exists? output) (not (other-source? output path)))
    (delete-file output)))

;; Whether a source next to `path` has the same output, as "a_html.pm" and
;; "a.html.pmd" do
(define/contract (other-source? output path)
  (-> project-path/c project-path/c boolean?)
  (define directory (path-only path))
  (for*/or ([entry (directory-list (or directory (current-directory)))]
            [name (in-value (path->string entry))]
            #:when (safe-segment? name))
    (define other (if directory (string-append (path->string directory) name) name))
    (and (not (string=? other path)) (file-exists? other) (equal? (output-of other) output))))

;; What a source is rendered to, or #f if that is nothing or several files.
;; "x.poly.pm" has one output for each of the project's targets; finding those
;; would run the project's code in this process.
(define/contract (output-of path)
  (-> project-path/c (or/c project-path/c #f))
  (and (or (buildable? path) (null-source? path) (scribble-source? path))
       (not (regexp-match? #rx"[._]poly[.][^.]+$" path))
       (path->string (->output-path path))))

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
     (entry-move "from/x" "from/z" #t)
     (entry-move "from" "to" #t)
     (check-equal? (file->string "to/z") "x")
     (check-false (directory-exists? "from"))
     (check-equal? (failure (λ () (entry-move "to/z" "y" #t))) 'conflict)
     (check-equal? (failure (λ () (entry-move "y" "to" #t))) 'conflict)
     (check-equal? (file->string "y") "y")
     (check-equal? (failure (λ () (entry-move "gone" "g" #t))) 'not_found)
     (check-equal? (failure (λ () (entry-move "y" "missing/y" #t))) 'not_found)
     (check-equal? (failure (λ () (entry-move "to" "to/inside" #t))) 'bad_request)
     (entry-move "y" "Y" #t)
     (check-not-false (member (string->path "Y") (directory-list)))
     (check-false (member (string->path "y") (directory-list))))

    (test-case
     "a moved file does not keep the time of the one it replaces"
     (for ([name '("p" "q")])
       (display-to-file name name)
       (file-or-directory-modify-seconds name 1000000000))
     (entry-move "p" "old" #t)
     (entry-move "q" "p" #t)
     (check-false (= (file-or-directory-modify-seconds "p") (file-or-directory-modify-seconds "old")))
     (check-true (> (file-or-directory-modify-seconds "p") 1000000000)))

    (test-case
     "delete"
     (make-directory* "t/deep")
     (display-to-file "one" "t/deep/f")
     (display-to-file "two" "t/g")
     (entry-delete "t/g" #t)
     (check-false (file-exists? "t/g"))
     (check-true (file-exists? "t/deep/f"))
     (entry-delete "t" #t)
     (check-false (directory-exists? "t"))
     (check-equal? (failure (λ () (entry-delete "t" #t))) 'not_found))

    (test-case
     "the output of a source"
     (check-equal? (map output-of '("a.html.pm" "d/s.css.pp" "a_html.pmd" "i.ptree" "x.poly.pm" "x_poly.pp" "a.html" "pollen.rkt" "a.js.p" "m.scrbl"))
                   '("a.html" "d/s.css" "a.html" #f #f #f #f #f "a.js" "m.html")))

    (test-case
     "deleting outputs"
     (make-directory "out")
     (define (create . names)
       (for ([name names]) (display-to-file name (build-path "out" name) #:exists 'truncate)))
     (define (left) (sort (map path->string (directory-list "out")) string<?))
     (define (clear) (delete-directory/files "out") (make-directory "out"))

     (create "a.html.pm" "a.html")
     (entry-delete "out/a.html.pm" #f)
     (check-equal? (left) '("a.html"))
     (create "a.html.pm")
     (entry-delete "out/a.html.pm" #t)
     (check-equal? (left) '())

     (create "a.html.pm" "a.html")
     (entry-move "out/a.html.pm" "out/b.html.pm" #f)
     (check-equal? (left) '("a.html" "b.html.pm"))
     (create "b.html")
     (entry-move "out/b.html.pm" "out/c.html.pm" #t)
     (check-equal? (left) '("a.html" "c.html.pm"))

     (clear) ; not while another source has it
     (create "a.html.pm" "a.html.pmd" "a.html")
     (entry-delete "out/a.html.pm" #t)
     (check-equal? (left) '("a.html" "a.html.pmd"))
     (create "a_html.pm")
     (entry-delete "out/a.html.pmd" #t)
     (check-equal? (left) '("a.html" "a_html.pm"))
     (entry-delete "out/a_html.pm" #t)
     (check-equal? (left) '())

     (clear) ; the source takes the name of its output
     (create "a.html.pm")
     (entry-move "out/a.html.pm" "out/a.html" #t)
     (check-equal? (left) '("a.html"))

     (clear) ; a move that fails deletes nothing
     (create "a.html.pm" "a.html" "b.html.pm")
     (check-equal? (failure (λ () (entry-move "out/a.html.pm" "out/b.html.pm" #t))) 'conflict)
     (check-equal? (left) '("a.html" "a.html.pm" "b.html.pm"))

     (clear) ; a directory named like the output, and files that are not sources, are left alone
     (make-directory "out/d.html")
     (create "d.html.pm" "plain.txt")
     (entry-delete "out/d.html.pm" #t)
     (entry-delete "out/plain.txt" #t)
     (check-equal? (left) '("d.html")))

    (test-case
     "a link is deleted, not what it points to"
     (make-directory "real")
     (display-to-file "kept" "real/f")
     (make-directory "holder")
     (make-file-or-directory-link (path->complete-path "real") "holder/link")
     (make-file-or-directory-link "real" "link")
     (make-file-or-directory-link "nowhere" "broken")
     (for ([path '("link" "broken" "holder")])
       (entry-delete path #t)
       (check-false (or (link-exists? path) (directory-exists? path)) path))
     (check-equal? (file->string "real/f") "kept"))

    (test-case
     "files that cannot be read"
     (check-equal? (failure (λ () (file-read "missing"))) 'not_found)
     (call-with-output-file "binary" (λ (out) (write-bytes (bytes 137 255 0) out)))
     (check-equal? (failure (λ () (file-read "binary"))) 'not_text)))

  (delete-directory/files root))
