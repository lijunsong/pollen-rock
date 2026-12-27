#lang racket/base

;; What the project looks like now, whoever changes it: one picture of it in memory for
;; all clients. Nothing is written to the project for this.
;;
;; A look at the project asks for the state of every file, and reads those that have
;; another one than before. The operating system could notify us instead, but not alike
;; everywhere: a Mac needs an open file for each file watched, and not every system
;; says which file changed. And whoever missed a notification would be wrong for good.
;; Looking takes 40 ms for 10,000 files, and works the same on all of them.

(require racket/contract
         racket/file
         racket/list
         "index.rkt"
         "lock.rkt"
         "paths.rkt"
         "version.rkt")

(provide (struct-out project)
         look
         look-soon
         latest-look
         sleep-past-changes
         news
         announce)

;; `stamps`: path -> 'directory, or what identifies the state of a file: any change to it
;; changes this. `children`: directory -> the names in it. `indexing?`: whether `index`
;; still lacks files. `fresh`: files that could change again without another stamp.
;; (Not looking into the hashes, because that would cost more than making them.)
(struct/contract project ([stamps hash?] [children hash?] [index index?] [indexing? boolean?] [fresh (listof string?)]))
(define nothing (project (hash) (hash) empty-index #t '()))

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

;; ---------------------------------------------------------------- watching

;; `asked`: when someone last wanted to know
(struct/contract watcher ([thread (or/c thread? #f)] [latest project?] [asked real?]) #:mutable)

(define server-custodian (current-custodian))
(define watchers (make-hash)) ; by directory: there are several in tests
(define starting (make-semaphore 1))

(define/contract (the-watcher)
  (-> watcher?)
  (define root (current-directory))
  (define (start)
    (define new (watcher #f nothing 0))
    ;; It belongs to no request, since those can end at any moment
    (set-watcher-thread! new (parameterize ([current-custodian server-custodian]) (thread (λ () (keep-looking new)))))
    new)
  (or (hash-ref watchers root #f)
      (call-with-semaphore starting (λ () (hash-ref! watchers root start)))))

;; What a client looks at, which can be where a look does not go by itself: behind a
;; link, or among hidden files. `done` is posted when that was looked at.
(struct/contract asking ([directories (listof string?)] [files (listof string?)] [done semaphore?]))

;; The project as it is now: every change made before this call is in it
(define/contract (look [directories '()] [files '()])
  (->* () ((listof string?) (listof string?)) project?)
  (semaphore-wait (look-soon directories files))
  (watcher-latest (the-watcher)))

;; The same without waiting for it, for whoever has just changed something
(define/contract (look-soon [directories '()] [files '()])
  (->* () ((listof string?) (listof string?)) semaphore?)
  (define watcher (the-watcher))
  (define done (make-semaphore 0))
  (set-watcher-asked! watcher (current-inexact-milliseconds))
  (thread-send (watcher-thread watcher) (asking directories files done))
  done)

;; As it was at the last look. While someone asks for this, there is a look every second.
(define/contract (latest-look)
  (-> project?)
  (define watcher (the-watcher))
  (set-watcher-asked! watcher (current-inexact-milliseconds))
  (watcher-latest watcher))

(define seconds-between-looks 1)
(define rest-per-look 20) ; looking at a huge project then takes 5% of a processor
(define seconds-interested 30) ; longer than a client is ever quiet: see sync.rkt

(define/contract (keep-looking watcher)
  (-> watcher? none/c)
  (let loop ([pause 0] [directories (hash)] [files (hash)])
    (define interested? (< (- (current-inexact-milliseconds) (watcher-asked watcher)) (* 1000 seconds-interested)))
    (sync/timeout (and interested? pause) (thread-receive-evt))
    (define questions (let more () (define one (thread-try-receive)) (if one (cons one (more)) '())))
    (define (all known new) (for*/fold ([known known]) ([one questions] [path (new one)]) (hash-set known path #t)))
    (define all-directories (all directories asking-directories))
    (define all-files (all files asking-files))
    (define start (current-inexact-milliseconds))
    (with-handlers ([exn:fail? (λ (e) (log-error "looking at the project: ~a" (exn-message e)))]) ; the next look tries again
      (look-again watcher all-directories all-files))
    (for ([one questions]) (semaphore-post (asking-done one)))
    (loop (max seconds-between-looks (* rest-per-look (/ (- (current-inexact-milliseconds) start) 1000)))
          all-directories all-files)))

(define many 500) ; reading more files than this takes a moment

(define/contract (look-again watcher directories files)
  (-> watcher? hash? hash? void?)
  (define before (watcher-latest watcher))
  ;; Not in the middle of a change of our own
  (define-values (stamps children) (apply values (exclusively (λ () (survey directories files)))))
  (define (publish! next)
    (set-watcher-latest! watcher next)
    (announce))
  (define (stamp-before path) (hash-ref (project-stamps before) path #f))
  (define fresh (for/hash ([path (project-fresh before)]) (values path #t)))
  (define changed
    (append
     (for/list ([(path stamp) (in-hash stamps)]
                #:when (and (string? stamp) (or (tagged? path) (hash-has-key? files path)))
                #:unless (and (equal? stamp (stamp-before path)) (index-version (project-index before) path) (not (hash-has-key? fresh path))))
       path)
     (for/list ([path (in-hash-keys (project-stamps before))]
                #:when (and (not (hash-has-key? stamps path)) (index-version (project-index before) path)))
       path)))
  (define still-fresh '())
  (define (read path)
    (define-values (content fresh?) (content-of path (hash-ref stamps path #f)))
    (when fresh? (set! still-fresh (cons path still-fresh)))
    (if content
        (values (version-of content) (with-handlers ([exn:fail:contract? (λ (_) "")]) (bytes->string/utf-8 content)))
        (values #f #f)))
  (define slow? (> (length changed) many))
  (define first-index
    (if slow?
        ;; What there is can be shown already. The code decides which tags there are.
        (index-update (project-index before) (filter (λ (path) (regexp-match? #rx"[.]rkt$" path)) changed) read)
        (project-index before)))
  (when slow? (publish! (project stamps children first-index #t '())))
  (define index (index-update first-index changed read))
  (define after (project stamps children index #f (remove-duplicates still-fresh)))
  (if (and (not (project-indexing? (watcher-latest watcher)))
           (eq? index (project-index before))
           (equal? stamps (project-stamps before))
           (equal? children (project-children before)))
      (set-watcher-latest! watcher after)
      (publish! after)))

;; Within this many milliseconds, a file could change twice without a difference in its
;; stamp, since systems count time in steps, some of them of seconds
(define step 2500)

;; -> its bytes or #f, and whether they could change without another stamp than `stamp`
(define/contract (content-of path stamp)
  (-> string? (or/c string? #f) (values (or/c bytes? #f) boolean?))
  (define content (and stamp (unless-gone (λ () (file->bytes path)))))
  (define-values (now changed) (stamp-and-time path))
  (values content (and content (or (not (equal? now stamp)) (< (abs (- (current-inexact-milliseconds) changed)) step)))))

;; ---------------------------------------------------------------- the files

;; What Pollen, git and package managers keep for themselves
(define/contract (ignored? name)
  (-> string? boolean?)
  (or (char=? (string-ref name 0) #\.)
      (and (member name '("compiled" "node_modules")) #t)))

;; -> (list stamps children). Links to directories are not followed, since they can lead
;; around in circles, except to directories that someone opened.
(define/contract (survey directories files)
  (-> hash? hash? (list/c hash? hash?))
  (define root (current-directory))
  (define stamps (make-hash))
  (define children (make-hash))
  (define (visit directory deep?)
    (define base (if (string=? directory "") root (build-path root directory)))
    (define names
      (for/list ([name (in-list (map path->string (or (unless-gone (λ () (directory-list base))) '())))] #:unless (ignored? name)) name))
    (hash-set! children directory names)
    (for ([name (in-list names)])
      (define full (build-path base name))
      (define path (join-path directory name))
      (define-values (stamp _) (stamp-and-time full))
      (when stamp (hash-set! stamps path stamp))
      (when (and deep? (eq? stamp 'directory) (not (link-exists? full))) (visit path #t))))
  (visit "" #t)
  (for ([directory (in-hash-keys directories)]
        #:unless (hash-has-key? children directory)
        #:when (directory-exists? (build-path root directory)))
    (visit directory #f))
  (for ([path (in-hash-keys files)] #:unless (hash-has-key? stamps path))
    (define-values (stamp _) (stamp-and-time (build-path root path)))
    (when stamp (hash-set! stamps path stamp)))
  (list stamps children))

;; -> 'directory, or what identifies the state of a file, and when it was last changed in
;; milliseconds; or #f and 0. The time of a change, unlike that of a modification, cannot
;; be set, so files that `cp -p`, `tar` or `touch` give an old time are noticed too.
(define/contract (stamp-and-time path)
  (-> path-string? (values (or/c 'directory string? #f) real?))
  (define stat (unless-gone (λ () (file-or-directory-stat path))))
  (cond
    [(not stat) (values #f 0)]
    [(= (bitwise-and (hash-ref stat 'mode) #o170000) #o040000) (values 'directory 0)]
    [else
     (define changed (hash-ref stat 'change-time-nanoseconds))
     (values (string-append (number->string (hash-ref stat 'modify-time-nanoseconds) 16) "."
                            (number->string changed 16) "."
                            (number->string (hash-ref stat 'size) 16) "."
                            (number->string (hash-ref stat 'inode) 16))
             (/ changed 1000000))]))

;; Racket and Pollen know what they keep of a file by its time in whole seconds. If they
;; read one that changes again within the same second, they keep the old one for good. So
;; this waits until the second in which a file was changed is over. Our own changes need
;; no waiting: they have a whole second as their time, which was not used before (`touch`
;; in files.rkt).
(define/contract (sleep-past-changes project paths)
  (-> project? (listof string?) void?)
  (define second 1000000000)
  (define now (current-inexact-milliseconds))
  (define this-second (quotient (inexact->exact (floor now)) 1000))
  (when (for/or ([path paths])
          (define stamp (hash-ref (project-stamps project) path #f))
          (define time (and (string? stamp) (string->number (car (regexp-match #rx"^[^.]*" stamp)) 16)))
          (and time (= (quotient time second) this-second) (not (zero? (remainder time second)))))
    (sleep (/ (- (* 1000 (add1 this-second)) now) 1000))))

;; Files can disappear while we look at them
(define/contract (unless-gone look)
  (-> (-> any/c) any/c)
  (with-handlers ([exn:fail:filesystem? (λ (_) #f)])
    (look)))

(module+ test
  (require rackunit)

  (define root (simplify-path (make-temporary-directory)))
  (define (put path text) (display-to-file text path #:exists 'truncate/replace))
  (define (uses id) ; in the project as it is now
    (define summary (hash-ref (tag-summaries (project-index (look)) number->string) id #f))
    (and summary (hash-ref summary 'uses)))
  (define (paths) (sort (hash-keys (project-stamps (look))) string<?))

  (parameterize ([current-directory root])
    (test-case
     "every change is seen by the next look"
     (put "a.html.pm" "◊em{x}")
     (check-equal? (uses "#em") 1)
     (put "a.html.pm" "◊em{x}◊em{x}")
     (check-equal? (uses "#em") 2)
     (make-directory* "deep/er")
     (put "deep/er/b.html.pm" "◊em{x}")
     (check-equal? (uses "#em") 3)
     (rename-file-or-directory "deep" "moved")
     (check-equal? (uses "#em") 3)
     (check-equal? (paths) '("a.html.pm" "moved" "moved/er" "moved/er/b.html.pm"))
     (delete-directory/files "moved")
     (check-equal? (uses "#em") 2))

    (test-case
     "changes that leave size and time as they were"
     (for ([n 200])
       (define seconds (file-or-directory-modify-seconds "a.html.pm"))
       (define name (if (even? n) "one" "two"))
       (put "a.html.pm" (format "◊~a{x}" name))
       (file-or-directory-modify-seconds "a.html.pm" seconds)
       (check-equal? (uses (string-append "#" name)) 1))
     (put "other" "◊six{x}")
     (file-or-directory-modify-seconds "other" (file-or-directory-modify-seconds "a.html.pm"))
     (rename-file-or-directory "other" "a.html.pm" #t) ; as most editors do
     (check-equal? (uses "#six") 1))

    (test-case
     "a file whose stamp did not change is read again while it is new"
     ;; What a system does that counts time in large steps: the stamp stays the same
     (define-values (stamp _time) (stamp-and-time "a.html.pm"))
     (define-values (_content fresh?) (content-of "a.html.pm" stamp))
     (check-true fresh?)
     (check-equal? (project-fresh (look)) '("a.html.pm"))
     (sleep (/ (+ step 100) 1000))
     (check-equal? (project-fresh (look)) '()))

    (test-case
     "nothing new is no news"
     (define before (look))
     (define next (news))
     (check-eq? (project-index (look)) (project-index before))
     (check-false (sync/timeout 0 next))
     (put "new" "")
     (look)
     (check-not-false (sync/timeout 0 next)))

    (test-case
     "others' changes are noticed without asking for a look"
     (latest-look)
     (define next (news))
     (put "later" "")
     (check-not-false (sync/timeout 10 next))
     (check-true (hash-has-key? (project-stamps (latest-look)) "later")))

    (test-case
     "hidden files, links and names"
     (make-directory "compiled")
     (put "compiled/x" "")
     (put ".hidden" "")
     (make-directory "loop")
     (make-file-or-directory-link root "loop/around")
     (make-file-or-directory-link "nowhere" "loop/broken")
     (put "back\\slash" "")
     (check-equal? (paths) '("a.html.pm" "back\\slash" "later" "loop" "loop/around" "new"))
     (check-equal? (hash-ref (project-children (look)) "loop") '("around" "broken"))
     ;; but someone can look into them
     (define opened (look '("loop/around") '(".hidden")))
     (check-not-false (member "new" (hash-ref (project-children opened) "loop/around")))
     (check-pred string? (index-version (project-index opened) ".hidden")))

    (test-case
     "files that are not text have a version and no tags"
     (call-with-output-file "latin.pm" (λ (out) (void (write-bytes #"\351 \342\227\212em{x}" out))))
     (check-pred string? (index-version (project-index (look)) "latin.pm"))
     (check-false (uses "#em"))))

  (delete-directory/files root))
