#lang racket/base

;; What the project looks like: one picture of it in memory for all clients. Nothing is
;; written to the project for this.
;;
;; Nobody watches the disk. The picture is made when the server starts, and from then on
;; follows what we change ourselves. What other programs change shows when someone asks
;; to look: at all when the editor is loaded, or at a directory when it is opened. So it
;; can be old, and nothing may rely on it that must not go wrong: a write compares the
;; file itself (files.rkt).

(require racket/contract
         racket/file
         racket/list
         racket/match
         racket/string
         "index.rkt"
         "paths.rkt"
         "source.rkt"
         "version.rkt")

(provide (struct-out project)
         project-indexing?
         output-predicate
         picture
         picture-with
         settled-picture
         look
         look-at-all
         stamp-of
         unless-gone
         news
         announce)

;; `stamps`: path -> 'directory, or what identifies the state of a file: any change to it
;; changes this. `children`: directory -> the names in it. `unread`: files that `index`
;; lacks, or knows only as they were before. `fresh`: files that could change again
;; without another stamp, so the next look at them does not rely on it. `changes`: another
;; number after each change to a file that Pollen does not make itself.
;; (Not looking into the hashes, because that would cost more than making them.)
(struct/contract project ([stamps hash?] [children hash?] [index index?] [unread (listof string?)]
                          [fresh (listof string?)] [changes exact-integer?]))
(define nothing (project (hash) (hash) empty-index '() '() 0)) ; before the first look

;; Whether there is more to come
(define/contract (project-indexing? project)
  (-> project? boolean?)
  (or (eq? project nothing) (pair? (project-unread project))))

;; ---------------------------------------------------------------- news

(define waiting (make-semaphore 0))

;; An event that happens at the next change after this call. So ask for it first, then
;; look at things, and then wait for it: nothing in between is missed.
(define/contract (news)
  (-> evt?)
  (semaphore-peek-evt waiting))

(define/contract (announce)
  (-> void?)
  (define before waiting)
  (set! waiting (make-semaphore 0))
  (semaphore-post before))

;; ---------------------------------------------------------------- asking

;; `latest`: the picture. `looker`: the only thread that changes it.
(struct/contract place ([looker (or/c thread? #f)] [latest project?]) #:mutable)

(define server-custodian (current-custodian))
(define places (make-hash)) ; by directory: there are several in tests
(define starting (make-semaphore 1))

(define/contract (this-place)
  (-> place?)
  (define root (current-directory))
  (define (start)
    (define new (place #f nothing))
    ;; It belongs to no request, since those can end at any moment
    (set-place-looker! new (parameterize ([current-custodian server-custodian]) (thread (λ () (keep-looking new)))))
    new)
  (or (hash-ref places root #f)
      (call-with-semaphore starting (λ () (hash-ref! places root start)))))

;; `paths`: files and directories to look at, "" for the root, or 'all. `files`: those to
;; read even if they cannot have tags. `written`: path -> (cons stamp bytes), for what we
;; know because we wrote it. `done` is posted when it is in the picture.
(struct/contract asking ([paths (or/c 'all (listof string?))] [files (listof string?)] [written hash?] [done semaphore?]))

;; Looks at some files and directories, which may be gone: at a file itself, and at the names
;; in a directory with the state of the files among them. The result is posted when that is done.
(define/contract (look paths #:files [files '()] #:written [written (hash)])
  (->* ((or/c 'all (listof string?))) (#:files (listof string?) #:written hash?) semaphore?)
  (define done (make-semaphore 0))
  (thread-send (place-looker (this-place)) (asking paths files written done))
  done)

;; Looks at the state of every file, and reads those that have another one than before. It is
;; done when it is known which files there are; reading them can take longer.
(define/contract (look-at-all)
  (-> semaphore?)
  (look 'all))

;; As it is now
(define/contract (picture)
  (-> project?)
  (place-latest (this-place)))

;; With all that was asked for before
(define/contract (settled-picture)
  (-> project?)
  (semaphore-wait (look '()))
  (picture))

;; One that has these, if they exist. Looks at those that it does not have.
(define/contract (picture-with directories files)
  (-> (listof string?) (listof string?) project?)
  (define now (if (eq? (picture) nothing) (settled-picture) (picture)))
  (define (known? path) (and (index-version (project-index now) path) (not (member path (project-unread now)))))
  (define missing (filter-not known? files))
  (define unlisted (filter (λ (directory) (not (hash-has-key? (project-children now) directory))) directories))
  (cond
    [(and (null? missing) (null? unlisted)) now]
    [else
     (semaphore-wait (look (append unlisted missing) #:files missing))
     (picture)]))

;; ---------------------------------------------------------------- looking

(define batch 500) ; reading more files than this takes a moment, in which others may ask

(define/contract (keep-looking here)
  (-> place? none/c)
  (let loop ()
    (define before (place-latest here))
    (define unread (project-unread before))
    (define question (if (null? unread) (thread-receive) (thread-try-receive)))
    (cond
      [question
       (with-handlers ([exn:fail? report-problem]) (show! here (after-look before question)))
       (semaphore-post (asking-done question))]
      [else
       (define-values (now later) (split-at unread (min batch (length unread))))
       (define after
         (with-handlers ([exn:fail? (λ (e) (report-problem e) (struct-copy project before [unread later]))])
           (after-reading before now later)))
       ;; Nobody needs to hear of each part
       (if (null? later) (show! here after) (set-place-latest! here after))])
    (loop)))

(define/contract (report-problem e)
  (-> exn? void?)
  (log-error "looking at the project: ~a" (exn-message e)))

(define/contract (show! here after)
  (-> place? project? void?)
  (define before (place-latest here))
  (set-place-latest! here after)
  (unless (and (eq? (project-index before) (project-index after))
               (equal? (project-unread before) (project-unread after))
               (equal? (project-stamps before) (project-stamps after))
               (equal? (project-children before) (project-children after)))
    (announce)))

(define/contract (after-look before question)
  (-> project? asking? project?)
  (match-define (asking paths files written _) question)
  (match-define (project _ _ index unread fresh changes) before)
  (define-values (stamps children changed) (survey before paths written))
  (define asked (set-of files))
  (define looked-at (if (eq? paths 'all) #f (set-of paths)))
  (define (looked-at? path) (or (not looked-at) (hash-has-key? looked-at path) (hash-has-key? looked-at (parent-of path))))
  (define (known? path) (and (index-version index path) #t))
  (define to-read
    (set-of (append (filter (λ (path) (or (known? path) (and (tagged? path) (string? (hash-ref stamps path #f))))) changed)
                    (filter looked-at? (append unread fresh))
                    (filter-not known? files))))
  (define all (hash-keys (for/fold ([all to-read]) ([path unread]) (hash-set all path #t))))
  ;; Then a change to it is no news for any page
  (define made-by-pollen? (output-predicate children index))
  ;; What there is can be shown before all is read. The code decides which tags there are.
  (define (urgent? path) (or (hash-has-key? asked path) (string-suffix? path ".rkt") (not (hash-has-key? stamps path))))
  (define-values (now later)
    (partition (if (> (hash-count to-read) batch) urgent? (λ (path) (hash-has-key? to-read path))) all))
  (after-reading
   (struct-copy project before [stamps stamps] [children children]
                [changes (if (andmap made-by-pollen? changed) changes (add1 changes))])
   now later written))

;; A directory can have thousands of sources. Compute their outputs once per directory
;; visited, using the setup in effect for this snapshot.
(define/contract (output-predicate children index)
  (-> hash? index? (-> string? boolean?))
  (define outputs (make-hash)) ; directory -> names
  (λ (path)
    (define directory (parent-of path))
    (define (outputs-in-it) (output-names (hash-ref children directory '()) (setup-poly-targets (setup-for index path))))
    (hash-has-key? (hash-ref! outputs directory outputs-in-it) (name-of path))))

(define/contract (set-of paths)
  (-> (listof string?) hash?)
  (for/hash ([path paths]) (values path #t)))

;; Reads some files, which leaves `later` to be read
(define/contract (after-reading before now later [written (hash)])
  (->* (project? (listof string?) (listof string?)) (hash?) project?)
  (define stamps (project-stamps before))
  (define fresh (make-hash (for/list ([path (project-fresh before)]) (cons path #t)))) ; which several threads change
  (define (read path)
    (define-values (content fresh?) (content-of path (hash-ref stamps path #f) (hash-ref written path #f)))
    (if fresh? (hash-set! fresh path #t) (hash-remove! fresh path))
    (if content
        (values (version-of content) (with-handlers ([exn:fail:contract? (λ (_) "")]) (bytes->string/utf-8 content)))
        (values #f #f)))
  (define index (index-update (project-index before) now read))
  (struct-copy project before [index index] [unread later] [fresh (hash-keys fresh)]))

;; Within this many milliseconds, a file could change twice without a difference in its
;; stamp, since systems count time in steps, some of them of seconds
(define step 2500)

;; -> its bytes or #f, and whether they could change without another stamp than `stamp`
(define/contract (content-of path stamp written)
  (-> string? (or/c string? symbol? #f) (or/c (cons/c string? bytes?) #f) (values (or/c bytes? #f) boolean?))
  (define content
    (cond [(not (string? stamp)) #f]
          [(and written (string=? (car written) stamp)) (cdr written)]
          [else (unless-gone (λ () (file->bytes path)))]))
  (define-values (now changed) (if content (stamp-and-time path) (values #f 0)))
  (values content (and content (or (not (equal? now stamp)) (< (abs (- (current-inexact-milliseconds) changed)) step)))))

;; ---------------------------------------------------------------- the files

(define/contract (names-in directory)
  (-> string? (listof string?))
  (map path->string (or (unless-gone (λ () (directory-list (if (string=? directory "") (current-directory) directory)))) '())))

;; What Pollen, git and package managers keep for themselves
(define/contract (ignored? name)
  (-> string? boolean?)
  (or (char=? (string-ref name 0) #\.)
      (and (member name '("compiled" "node_modules")) #t)))

;; -> the stamps and children of `before` after a look at `paths` (see `asking`).
;; Links to directories are not followed, since they can lead around in circles, except to
;; those that someone opened.
(define/contract (survey before paths written)
  (-> project? (or/c 'all (listof string?)) hash? (values hash? hash? (listof string?)))
  (define all? (eq? paths 'all))
  (define old (project-stamps before))
  (define stamps (if all? (hash) old))
  (define children (if all? (hash) (project-children before)))
  ;; A partial look need only compare the paths it touched. Compare their final states
  ;; because a request can name both a directory and a file in it.
  (define changed (make-hash))
  (define (compare! path stamp)
    (if (equal? stamp (hash-ref old path #f)) (hash-remove! changed path) (hash-set! changed path #t)))
  (define (record! path stamp)
    (define was (hash-ref stamps path #f))
    (unless (equal? was stamp)
      (when (eq? was 'directory)
        ;; A hidden file opened directly need not be in its parent's listing.
        (for ([one (in-hash-keys stamps)] #:when (within? one path))
          (compare! one #f)
          (set! stamps (hash-remove stamps one)))
        (for ([one (in-hash-keys children)] #:when (within? one path))
          (set! children (hash-remove children one))))
      (set! stamps (if stamp (hash-set stamps path stamp) (hash-remove stamps path))))
    (compare! path stamp))
  ;; At the entries of a directory, and at all in those directories that are new
  (define (list! directory)
    (define names (filter-not ignored? (names-in directory)))
    (define still (set-of names))
    (for ([name (hash-ref children directory '())] #:unless (hash-has-key? still name)) (record! (join-path directory name) #f))
    (set! children (hash-set children directory names))
    (for ([name names])
      (define path (join-path directory name))
      (define stamp (stamp-of path))
      (define new? (not (eq? (hash-ref stamps path #f) 'directory)))
      (record! path stamp)
      (when (and new? (eq? stamp 'directory) (not (link-exists? path))) (list! path))))
  (define (look-at! path)
    (define stamp (stamp-of path))
    (define-values (directory name) (values (parent-of path) (name-of path)))
    ;; On most Macs and on Windows there is an "a.txt" too if there is an "A.txt"
    (define there? (and stamp (or (hash-has-key? written path) (member name (names-in directory))) #t))
    (define names (hash-ref children directory #f))
    (when (and names (not (ignored? name)) (not (eq? there? (and (member name names) #t))))
      (set! children (hash-set children directory (if there? (sort (cons name names) string<?) (remove name names)))))
    (record! path (and there? stamp))
    (when (and there? (eq? stamp 'directory)) (list! path)))
  (cond
    [(not all?) (for ([path paths]) (if (string=? path "") (list! "") (look-at! path)))]
    [else
     (list! "")
     ;; What someone opened behind a link, or among hidden files
     (for ([directory (in-hash-keys (project-children before))]
           #:unless (hash-has-key? children directory)
           #:when (directory-exists? directory))
       (list! directory))
     (for ([path (in-hash-keys old)] #:unless (hash-has-key? stamps path))
       (record! path (stamp-of path)))])
  (values stamps children (hash-keys changed)))

;; -> 'directory, or what identifies the state of a file, and when it was last changed in
;; milliseconds; or #f and 0. The time of a change, unlike that of a modification, cannot
;; be set, so files that `cp -p`, `tar` or `touch` give an old time are noticed too. Not on
;; Windows, if the size is the same as well.
(define/contract (stamp-and-time path)
  (-> path-string? (values (or/c 'directory string? #f) real?))
  (define stat (unless-gone (λ () (file-or-directory-stat path))))
  (if stat (stamp-and-time-in stat) (values #f 0)))

(define/contract (stamp-and-time-in stat)
  (-> hash? (values (or/c 'directory string?) real?))
  (cond
    [(= (bitwise-and (hash-ref stat 'mode) #o170000) #o040000) (values 'directory 0)]
    [else
     (define modified (hash-ref stat 'modify-time-nanoseconds))
     (define changed (hash-ref stat 'change-time-nanoseconds)) ; 0 on Windows, which has none
     (values (string-append (number->string modified 16) "."
                            (number->string changed 16) "."
                            (number->string (hash-ref stat 'size) 16) "."
                            (number->string (hash-ref stat 'inode) 16))
             (/ (if (zero? changed) modified changed) 1000000))]))

;; What identifies the state of a file now
(define/contract (stamp-of path)
  (-> string? (or/c 'directory string? #f))
  (define-values (stamp _) (stamp-and-time path))
  stamp)

;; Files can disappear while we look at them
(define/contract (unless-gone look)
  (-> (-> any/c) any/c)
  (with-handlers ([exn:fail:filesystem? (λ (_) #f)])
    (look)))

(module+ test
  (require rackunit)

  (define root (simplify-path (make-temporary-directory)))
  (define (put path text) (display-to-file text path #:exists 'truncate/replace))
  (define (after question) (semaphore-wait question) (picture))
  (define (whole) ; after looking at all, when all is read
    (let loop ([now (after (look-at-all))])
      (define next (news))
      (cond [(project-indexing? (picture)) (sync next) (loop (picture))] [else (picture)])))
  (define (uses id [project (picture)])
    (define summary (hash-ref (tag-summaries (project-index project) number->string) id #f))
    (and summary (hash-ref summary 'uses)))
  (define (paths [project (picture)]) (sort (hash-keys (project-stamps project)) string<?))

  (parameterize ([current-directory root])
    (test-case
     "nothing is looked at without a reason"
     (put "a.html.pm" "◊em{x}")
     (check-equal? (uses "#em" (whole)) 1)
     (put "a.html.pm" "◊em{x}◊em{x}")
     (put "b.html.pm" "◊em{x}")
     (sleep 0.1)
     (check-equal? (uses "#em") 1)
     (check-equal? (uses "#em" (after (look '("a.html.pm")))) 2 "only what was asked for")
     (check-equal? (uses "#em" (whole)) 3)
     (delete-file "b.html.pm"))

    (test-case
     "looking at all"
     (make-directory* "deep/er")
     (put "deep/er/b.html.pm" "◊em{x}")
     (check-equal? (uses "#em" (whole)) 3)
     (rename-file-or-directory "deep" "moved")
     (check-equal? (uses "#em" (whole)) 3)
     (check-equal? (paths) '("a.html.pm" "moved" "moved/er" "moved/er/b.html.pm"))
     (delete-directory/files "moved")
     (check-equal? (uses "#em" (whole)) 2)
     (check-equal? (paths) '("a.html.pm")))

    (test-case
     "looking at a directory: at its files, and at all in what is new, but not in what is known"
     (make-directory* "dir/known")
     (whole)
     (put "dir/known/unseen.html.pm" "◊em{x}")
     (put "dir/c.html.pm" "◊em{x}")
     (make-directory* "dir/new/er")
     (put "dir/new/er/d.html.pm" "◊em{x}")
     (define seen (after (look '("dir"))))
     (check-equal? (uses "#em" seen) 4)
     (check-equal? (paths seen) '("a.html.pm" "dir" "dir/c.html.pm" "dir/known" "dir/new" "dir/new/er" "dir/new/er/d.html.pm"))
     (check-equal? (hash-ref (project-children seen) "dir") '("c.html.pm" "known" "new"))
     (delete-directory/files "dir/new")
     (delete-file "dir/c.html.pm")
     (check-equal? (paths (after (look '("dir")))) '("a.html.pm" "dir" "dir/known"))
     (delete-directory/files "dir")
     (put "at the top" "")
     (define top (after (look '(""))))
     (check-equal? (paths top) '("a.html.pm" "at the top"))
     (check-equal? (hash-ref (project-children top) "") '("a.html.pm" "at the top"))
     (delete-file "at the top"))

    (test-case
     "looking at one that was made, moved or removed"
     (whole)
     (put "x" "")
     (check-equal? (hash-ref (project-children (after (look '("x")))) "") '("a.html.pm" "x"))
     (rename-file-or-directory "x" "X" #t)
     (check-equal? (hash-ref (project-children (after (look '("x" "X")))) "") '("X" "a.html.pm"))
     (check-equal? (paths) '("X" "a.html.pm"))
     (delete-file "X")
     (check-equal? (paths (after (look '("X" "never/was")))) '("a.html.pm")))

    (test-case
     "a file replacing a directory removes its former children and tags"
     (make-directory "chapter")
     (put "chapter/page.pm" "◊old{x}")
     (check-equal? (uses "#old" (whole)) 1)
     (delete-directory/files "chapter")
     (put "chapter" "text")
     (define seen (after (look '("chapter"))))
     (check-false (hash-has-key? (project-children seen) "chapter"))
     (check-false (hash-has-key? (project-stamps seen) "chapter/page.pm"))
     (check-false (uses "#old" seen))
     (delete-file "chapter"))

    (test-case
     "what we wrote is not read again"
     (put "a.html.pm" "◊em{x}")
     (define claimed #"\342\227\212said{x}") ; to tell it from what is there
     (check-equal? (uses "#said" (after (look '("a.html.pm") #:written (hash "a.html.pm" (cons (stamp-of "a.html.pm") claimed))))) 1)
     (check-equal? (uses "#em" (whole)) 1 "but later, since it was new")
     (check-equal? (uses "#em" (after (look '("a.html.pm") #:written (hash "a.html.pm" (cons "of another state" claimed))))) 1))

    (test-case
     "changes that leave size and time as they were"
     (for ([n 200])
       (define seconds (file-or-directory-modify-seconds "a.html.pm"))
       (define name (if (even? n) "one" "two"))
       (put "a.html.pm" (format "◊~a{x}" name))
       (file-or-directory-modify-seconds "a.html.pm" seconds)
       (check-equal? (uses (string-append "#" name) (after (look '("a.html.pm")))) 1))
     (put "other" "◊six{x}")
     (file-or-directory-modify-seconds "other" (file-or-directory-modify-seconds "a.html.pm"))
     (rename-file-or-directory "other" "a.html.pm" #t) ; as most editors do
     (check-equal? (uses "#six" (whole)) 1))

    (test-case
     "a file whose stamp did not change is read again while it is new"
     ;; What a system does that counts time in large steps: the stamp stays the same
     (define-values (_content fresh?) (content-of "a.html.pm" (stamp-of "a.html.pm") #f))
     (check-true fresh?)
     (check-equal? (project-fresh (whole)) '("a.html.pm"))
     (sleep (/ (+ step 100) 1000))
     (check-equal? (project-fresh (whole)) '()))

    (test-case
     "a new file is known as such without a time of change, as on Windows"
     (define now (* 1000000 (inexact->exact (floor (current-inexact-milliseconds)))))
     (define-values (_stamp time)
       (stamp-and-time-in (hasheq 'mode #o100644 'modify-time-nanoseconds now 'change-time-nanoseconds 0 'size 1 'inode 0)))
     (check-equal? time (/ now 1000000)))

    (test-case
     "nothing new is no news, and what Pollen makes is none for a page"
     (define before (whole))
     (define next (news))
     (check-eq? (project-index (whole)) (project-index before))
     (check-false (sync/timeout 0 next))
     (put "a.html" "")
     (check-equal? (project-changes (whole)) (project-changes before))
     (check-not-false (sync/timeout 0 next))
     (put "data.txt" "")
     (check-true (> (project-changes (whole)) (project-changes before)))
     (delete-file "a.html")
     (delete-file "data.txt"))

    (test-case
     "hidden files, links and names"
     (make-directory "compiled")
     (put "compiled/x" "")
     (put ".hidden" "")
     (make-directory "loop")
     (make-file-or-directory-link root "loop/around")
     (make-file-or-directory-link "nowhere" "loop/broken")
     (put "back\\slash" "")
     (check-equal? (paths (whole)) '("a.html.pm" "back\\slash" "loop" "loop/around"))
     (check-equal? (hash-ref (project-children (picture)) "loop") '("around" "broken"))
     ;; but someone can look into them, and then does so each time
     (picture-with '("loop/around") '(".hidden"))
     (put "later" "")
     (put ".hidden" "changed")
     (define opened (whole))
     (check-not-false (member "later" (hash-ref (project-children opened) "loop/around")))
     (check-equal? (index-version (project-index opened) ".hidden") (version-of #"changed"))
     (delete-directory/files "loop"))

    (test-case
     "what someone shows is looked at only if it is not known"
     (define before (whole))
     (put "later" "changed")
     (check-eq? (picture-with '("") '("a.html.pm")) before)
     (check-equal? (index-version (project-index (picture-with '() '("later"))) "later") (version-of #"changed"))
     (check-false (hash-ref (project-children (picture-with '("no such directory") '("no such file"))) "no such file" #f)))

    (test-case
     "files that are not text have a version and no tags"
     (call-with-output-file "latin.pm" (λ (out) (void (write-bytes #"\351 \342\227\212em{x}" out))))
     (check-pred string? (index-version (project-index (whole)) "latin.pm"))
     (check-false (uses "#em")))

    (test-case
     "of many files, what is urgent comes first, and nothing gets lost"
     (make-directory "many")
     (define (page n) (format "many/~a.html.pm" n))
     (define count (* 4 batch))
     (put "many/pollen.rkt" "#lang racket/base\n(define (old . x) 1)")
     (for ([n count]) (put (page n) "◊old{x}"))
     (define first (after (look-at-all)))
     (check-true (project-indexing? first))
     (check-equal? (length (hash-ref (project-children first) "many")) (add1 count))
     (check-false (member "many/pollen.rkt" (project-unread first)))
     (define asked (picture-with '() (list (page (sub1 count)))))
     (check-pred string? (index-version (project-index asked) (page (sub1 count))))
     (check-equal? (uses "many/pollen.rkt#old" (whole)) count)
     ;; Changes while the rest is read
     (for ([n count]) (put (page n) "◊new{x}"))
     (look-at-all)
     (put (page 1) "")
     (look (list (page 1)))
     (delete-file (page 2))
     (look '("many"))
     (define last (let loop () (define next (news)) (settled-picture) (if (project-indexing? (picture)) (begin (sync next) (loop)) (picture))))
     (check-equal? (uses "#new" last) (- count 2))
     (check-equal? (uses "many/pollen.rkt#old" last) 0)
     (delete-directory/files "many")))

  (delete-directory/files root))
