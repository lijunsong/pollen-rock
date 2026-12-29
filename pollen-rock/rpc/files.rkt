#lang racket/base

;; Everything that reads or changes the project's files and directories

(require json
         racket/contract
         racket/file
         racket/list
         racket/path
         racket/string
         (only-in pollen/file markup-source? markdown-source? preproc-source?)
         "errors.rkt"
         "index.rkt"
         "lock.rkt"
         (only-in "paths.rkt" join-path name-of output-of outputs-of page?)
         "picture.rkt"
         (only-in "source.rkt" with-newlines)
         "version.rkt"
         "../guard.rkt")

(provide file-read
         file-write
         edit?
         text-after
         directory-beginnings
         directory-create
         entry-move
         entry-delete
         buildable?)

;; A pagetree is a source too, but Pollen does not render it. A null source is
;; copied as it is, so there is nothing to run.
(define/contract (buildable? path)
  (-> path-string? boolean?)
  (or (markup-source? path) (markdown-source? path) (preproc-source? path)))

;; `known`: the version that the client has. If that is still right, it gets no content.
(define/contract (file-read path [known #f])
  (->* (project-path/c) ((or/c string? #f)) jsexpr?)
  (define bytes (and (file-exists? path) (file->bytes path)))
  (define version (and bytes (version-of bytes)))
  ;; Another program was here. The picture must not contradict what this client gets.
  (unless (equal? version (index-version (project-index (picture)) path)) (look (list path) #:files (list path)))
  (unless bytes (fail 'not_found "no such file: ~a" path))
  (hasheq 'content (if (equal? version known) (json-null) (text-of path bytes))
          'version version
          'buildable (buildable? path)))

(define/contract (text-of path bytes)
  (-> project-path/c bytes? string?)
  (with-handlers ([exn:fail:contract? (λ (e) (fail 'not_text "not a UTF-8 text file: ~a" path))])
    (bytes->string/utf-8 bytes)))

;; How the newest pages in a directory begin. A date that is written in the name, or at the
;; beginning, says more about their age than the disk does, where cloning a project makes all
;; files new, and correcting a word an old one. Those without a date are last. Looks at the
;; directory again, since a new file is named after what is in it now, and nobody asks twice.
(define/contract (directory-beginnings directory)
  (-> (or/c "" project-path/c) jsexpr?)
  (semaphore-wait (look (list directory)))
  (define paths
    (for/list ([name (hash-ref (project-children (picture)) directory '())] #:when (page? name))
      (join-path directory name)))
  (define dated
    (for*/list ([path (at-most most-read (sort paths > #:key modified #:cache-keys? #t))]
                [text (in-value (unless-gone (λ () (beginning-of path))))]
                #:when text)
      (cons (or (date-in (name-of path)) (date-in text) "") (hasheq 'name (name-of path) 'text text))))
  (hasheq 'files (map cdr (at-most most-sent (sort dated string>? #:key car)))
          'names (map name-of paths)))

(define most-read 500)
(define most-sent 20)
(define beginning-length 1000)

(define/contract (at-most most items)
  (-> exact-nonnegative-integer? list? list?)
  (take items (min most (length items))))

(define/contract (modified path)
  (-> project-path/c exact-integer?)
  (file-or-directory-modify-seconds path #f (λ () 0)))

(define/contract (beginning-of path)
  (-> project-path/c string?)
  (define text (call-with-input-file path (λ (in) (read-string beginning-length in))))
  (if (eof-object? text) "" (with-newlines text)))

(define/contract (date-in text)
  (-> string? (or/c string? #f))
  (cond [(regexp-match #px"(?<!\\d)(?:19|20)\\d\\d-\\d\\d-\\d\\d(?!\\d)" text) => car] [else #f]))

;; Every change to the project goes through here. Clients hear of it at once. `paths`: the
;; files and directories that can be other ones afterwards; nothing else is looked at.
;; `change` returns what it wrote, as `look` expects it. If it fails, another program may
;; have been there, so the client hears of that. This is part of what happens exclusively,
;; and so also done if the client leaves.
(define/contract (changing paths change)
  (-> (listof project-path/c) (-> hash?) hash?)
  (exclusively
   (λ ()
     (define written (hash))
     (dynamic-wind void
                   (λ () (set! written (change)) written)
                   (λ () (look paths #:written written))))))

;; Pollen's render cache knows a file by its path and its modification time in
;; whole seconds. Without a time that was not used before, it would show the old
;; page after a second save within a second, or after another file took the path.
(define latest-seconds 0)
(define/contract (touch path [old-seconds 0])
  (->* (project-path/c) (exact-integer?) void?)
  (set! latest-seconds (max (current-seconds) (add1 latest-seconds) (add1 old-seconds)))
  (void (file-or-directory-modify-seconds path latest-seconds))) ; it gives #t in some versions of Racket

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

;; Edit in protocol/schema.json: some of a text, and what to put in its place
(define/contract (edit? v)
  (-> any/c boolean?)
  (and (hash? v)
       (= (hash-count v) 3)
       (exact-nonnegative-integer? (hash-ref v 'from #f))
       (exact-nonnegative-integer? (hash-ref v 'to #f))
       (<= (hash-ref v 'from) (hash-ref v 'to))
       (string? (hash-ref v 'insert #f))))

(define/contract (edited text edit)
  (-> string? edit? string?)
  (unless (<= (hash-ref edit 'to) (string-length text))
    (fail 'bad_request "the edit is of a longer text"))
  (string-append (substring text 0 (hash-ref edit 'from)) (hash-ref edit 'insert) (substring text (hash-ref edit 'to))))

;; The text that an edit of a version gives, or of nothing if that is #f. If the file has
;; another version by now, the edit would be to the wrong place.
(define/contract (text-after path base-version edit)
  (-> project-path/c (or/c string? #f) edit? string?)
  (define bytes
    (cond
      [(not base-version) #""]
      [(file-exists? path) (file->bytes path)]
      [else (fail 'conflict "~a was deleted or moved" path)]))
  (when (and base-version (not (equal? base-version (version-of bytes))))
    (fail 'conflict "~a was changed by another program" path))
  (edited (text-of path bytes) edit))

(define/contract (file-write path base-version edit)
  (-> project-path/c (or/c string? #f) edit? jsexpr?)
  (define written
    (changing
     (list path)
     (λ ()
       (unless base-version (check-new path))
       (define bytes (string->bytes/utf-8 (text-after path base-version edit)))
       ;; Writes a temporary file and renames it, so a crash cannot truncate the
       ;; original. The original's permissions are kept.
       (define mode (and (file-exists? path) (file-or-directory-permissions path 'bits)))
       (define old-seconds (file-or-directory-modify-seconds path #f (λ () 0)))
       (call-with-atomic-output-file path (λ (out temporary) (write-bytes bytes out)))
       (when mode (file-or-directory-permissions path mode))
       (touch path old-seconds)
       (hash path (cons (stamp-of path) bytes)))))
  (hasheq 'version (version-of (cdr (hash-ref written path)))))

;; ---------------------------------------------------------------- entries

(define/contract (directory-create path)
  (-> project-path/c jsexpr?)
  (changing
   (list path)
   (λ ()
     (check-new path)
     (make-directory path)
     (hash)))
  (hasheq))

(define/contract (entry-move from to delete-output?)
  (-> project-path/c project-path/c boolean? jsexpr?)
  (changing
   (list* from to (if delete-output? (outputs-of from '()) '()))
   (λ ()
     (check-exists from)
     (when (string-prefix? to (string-append from "/"))
       (fail 'bad_request "~a cannot be moved into itself" from))
     (define new-case? (same-entry? from to))
     (unless new-case? (check-new to))
     ;; Before the move, because `to` may be the path of the output
     (when delete-output? (delete-output-of from))
     (rename-file-or-directory from to new-case?)
     (when (file-exists? to) (touch to))
     (hash)))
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
  (changing
   (cons path (if delete-output? (outputs-of path '()) '()))
   (λ ()
     (check-exists path)
     (when delete-output? (delete-output-of path))
     (delete-directory/files path)
     (hash)))
  (hasheq))

;; The one output of a source. Finding those of a poly source would run the project's code
;; in this process, so they stay.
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

(module+ test
  (require rackunit)

  (define root (make-temporary-directory))
  (define (failure thunk)
    (with-handlers ([rpc-error? rpc-error-code]) (thunk) #f))

  ;; Writes all of a text, as a client does that has the version `base`
  (define (write path text [base #f])
    (define length (if base (string-length (file->string path)) 0))
    (hash-ref (file-write path base (hasheq 'from 0 'to length 'insert text)) 'version))

  (parameterize ([current-directory root])
    (test-case
     "write and read"
     (make-directory "dir")
     (define version (write "dir/a.html.pm" "one ◊"))
     (check-equal? (file-read "dir/a.html.pm")
                   (hasheq 'content "one ◊" 'version version 'buildable #t))
     (check-equal? (hash-ref (file-read "dir/a.html.pm" version) 'content) (json-null) "known already"))

    (test-case
     "how the newest pages of a directory begin"
     (define (beginnings directory) (hash-ref (directory-beginnings directory) 'files))
     (define (names directory) (map (λ (file) (hash-ref file 'name)) (beginnings directory)))
     (define (post name text seconds)
       (define path (string-append "posts/" name))
       (display-to-file text path #:exists 'truncate/replace)
       (file-or-directory-modify-seconds path seconds))
     (make-directory* "posts/more")
     (post "old.html.pm" "◊date{2020-01-02}" 9000)
     (post "new.html.pmd" "◊title{x}\r\n◊date{2021-01-02}" 1000)
     (post "2020-06-01.html.pm" "" 1000)
     (post "undated.html.pm" "x" 9000)
     (post "older.html.pm" "12020-01-023" 8000)
     (post "data.txt" "2022-01-02" 9000)
     (post "more/inside.html.pm" "2022-01-02" 9000)
     (semaphore-wait (look-at-all))
     (check-equal? (names "posts") '("new.html.pmd" "2020-06-01.html.pm" "old.html.pm" "undated.html.pm" "older.html.pm"))
     (check-equal? (hash-ref (first (beginnings "posts")) 'text) "◊title{x}\n◊date{2021-01-02}")
     (delete-file "posts/old.html.pm") ; which the picture does not know
     (post "undated.html.pm" (make-string 3000 #\x) 9000)
     (check-equal? (names "posts") '("new.html.pmd" "2020-06-01.html.pm" "undated.html.pm" "older.html.pm"))
     (check-equal? (string-length (hash-ref (third (beginnings "posts")) 'text)) beginning-length)
     (for ([n 30]) (post (format "~a.html.pm" n) "◊date{2022-01-02}" 1000)) ; which it does not know either
     (check-equal? (length (names "posts")) most-sent)
     (check-equal? (length (hash-ref (directory-beginnings "posts") 'names)) 34 "also of those whose texts are not sent")
     (check-equal? (names "no such directory") '()))

    (test-case
     "an edit of a part"
     (define version (write "edit.txt" "😀 one\r\ntwo"))
     (define (edit from to insert) (file-write "edit.txt" version (hasheq 'from from 'to to 'insert insert)))
     (check-equal? (failure (λ () (edit 0 100 ""))) 'bad_request)
     (check-equal? (hash-ref (edit 2 7 "1\n") 'version) (version-of (file->bytes "edit.txt")))
     (check-equal? (file->string "edit.txt") "😀 1\ntwo"))

    (test-case
     "a write must know what it replaces"
     (define version (write "b.txt" "one"))
     (check-equal? (failure (λ () (write "b.txt" "two"))) 'conflict)
     (write "b.txt" "two" version)
     (check-equal? (failure (λ () (write "b.txt" "three" version))) 'conflict)
     (check-equal? (failure (λ () (file-write "gone.txt" version (hasheq 'from 0 'to 0 'insert "x")))) 'conflict)
     (check-equal? (file->string "b.txt") "two"))

    (test-case
     "every write is a second newer, for Pollen's cache"
     (define (seconds) (file-or-directory-modify-seconds "c.txt"))
     (define version (write "c.txt" "one"))
     (define before (seconds))
     (write "c.txt" "two" version)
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
     "the picture follows each change, and a read or a refused write that finds something else"
     (define (seen path) (index-version (project-index (settled-picture)) path))
     (define (there? path) (hash-has-key? (project-stamps (settled-picture)) path))
     (semaphore-wait (look-at-all))
     (define version (write "s.html.pm" "one"))
     (check-equal? (seen "s.html.pm") version)
     (display-to-file "two" "s.html.pm" #:exists 'truncate)
     (check-equal? (seen "s.html.pm") version "nobody looked")
     (check-equal? (failure (λ () (file-write "s.html.pm" version (hasheq 'from 0 'to 0 'insert "x")))) 'conflict)
     (check-equal? (seen "s.html.pm") (version-of #"two"))
     (display-to-file "three" "s.html.pm" #:exists 'truncate)
     (file-read "s.html.pm")
     (check-equal? (seen "s.html.pm") (version-of #"three"))
     (display-to-file "" "s.html")
     (display-to-file "" "beside")
     (entry-move "s.html.pm" "moved.html.pm" #t)
     (check-equal? (map there? '("s.html.pm" "s.html" "moved.html.pm" "beside")) '(#f #f #t #f))
     (delete-file "moved.html.pm")
     (check-equal? (failure (λ () (file-read "moved.html.pm"))) 'not_found)
     (check-false (there? "moved.html.pm"))
     (directory-create "s")
     (check-true (there? "s"))
     (entry-delete "s" #f)
     (check-false (there? "s")))

    (test-case
     "a client that leaves while it saves: the picture has it anyway"
     (define request (make-custodian))
     (parameterize ([current-custodian request])
       (thread (λ () (write "left.txt" "saved"))))
     (let wait () (unless (file-exists? "left.txt") (sleep 0) (wait)))
     (custodian-shutdown-all request)
     (exclusively void) ; after that
     (check-true (hash-has-key? (project-stamps (settled-picture)) "left.txt")))

    (test-case
     "files that cannot be read"
     (check-equal? (failure (λ () (file-read "missing"))) 'not_found)
     (call-with-output-file "binary" (λ (out) (write-bytes (bytes 137 255 0) out)))
     (check-equal? (failure (λ () (file-read "binary"))) 'not_text)))

  (delete-directory/files root))
