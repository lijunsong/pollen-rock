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
         project-indexing?
         look
         look-soon
         look-at-once
         latest-look
         sleep-past-changes
         news
         announce)

;; `stamps`: path -> 'directory, or what identifies the state of a file: any change to it
;; changes this. `children`: directory -> the names in it. `unread`: files that `index`
;; lacks, or knows only as they were before. `fresh`: files that could change again
;; without another stamp. Both are read at the next look, whatever their stamp.
;; (Not looking into the hashes, because that would cost more than making them.)
(struct/contract project ([stamps hash?] [children hash?] [index index?] [unread (listof string?)] [fresh (listof string?)]))
(define nothing (project (hash) (hash) empty-index '() '())) ; before the first look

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

;; What there is to say of these without waiting for a look at all files, which can be long.
;; It may be a little out of date, but then there will be news.
(define/contract (look-at-once directories files)
  (-> (listof string?) (listof string?) project?)
  (define done (look-soon directories files))
  (let loop ()
    (define next (news))
    (define project (latest-look))
    (define known?
      (and (not (eq? project nothing))
           (andmap (λ (directory) (hash-has-key? (project-children project) directory)) directories)
           (andmap (λ (path) (and (index-version (project-index project) path) (not (member path (project-unread project))))) files)))
    (cond [known? project]
          [(eq? (sync next (wrap-evt done (λ (_) 'done))) 'done) (latest-look)]
          [else (loop)])))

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
    (define questions (received))
    (define all-directories (with-all directories questions asking-directories))
    (define all-files (with-all files questions asking-files))
    ;; Those that come during a long look are answered after the next one, but show already
    ;; which files are the most urgent
    (define later '())
    (define (urgent)
      (define more (received))
      (set! later (append later more))
      (append-map asking-files more))
    (define start (current-inexact-milliseconds))
    (with-handlers ([exn:fail? (λ (e) (log-error "looking at the project: ~a" (exn-message e)))]) ; the next look tries again
      (look-again watcher all-directories all-files urgent))
    (for ([one questions]) (semaphore-post (asking-done one)))
    (for ([one later]) (thread-send (current-thread) one))
    (loop (max seconds-between-looks (* rest-per-look (/ (- (current-inexact-milliseconds) start) 1000)))
          all-directories all-files)))

(define/contract (received)
  (-> (listof asking?))
  (define one (thread-try-receive))
  (if one (cons one (received)) '()))

(define/contract (with-all known questions paths-of)
  (-> hash? (listof asking?) (-> asking? (listof string?)) hash?)
  (for*/fold ([known known]) ([one questions] [path (paths-of one)]) (hash-set known path #t)))

(define many 500) ; reading more files than this takes a moment

;; `urgent`: gives the files that someone asked for since the last time
(define/contract (look-again watcher directories files urgent)
  (-> watcher? hash? hash? (-> (listof string?)) void?)
  (define before (watcher-latest watcher))
  ;; Not in the middle of a change of our own
  (define-values (stamps children) (apply values (exclusively (λ () (survey directories files)))))
  (define (publish! next)
    (set-watcher-latest! watcher next)
    (announce))
  (define (stamp-before path) (hash-ref (project-stamps before) path #f))
  (define again (for/hash ([path (append (project-unread before) (project-fresh before))]) (values path #t)))
  (define changed
    (append
     (for/list ([(path stamp) (in-hash stamps)]
                #:when (and (string? stamp) (or (tagged? path) (hash-has-key? files path)))
                #:unless (and (equal? stamp (stamp-before path)) (index-version (project-index before) path) (not (hash-has-key? again path))))
       path)
     (for/list ([path (in-hash-keys (project-stamps before))]
                #:when (and (not (hash-has-key? stamps path)) (index-version (project-index before) path)))
       path)))
  (define still-fresh (make-hash)) ; which several threads can add to
  (define (read path)
    (define-values (content fresh?) (content-of path (hash-ref stamps path #f)))
    (when fresh? (hash-set! still-fresh path #t))
    (if content
        (values (version-of content) (with-handlers ([exn:fail:contract? (λ (_) "")]) (bytes->string/utf-8 content)))
        (values #f #f)))
  ;; Most can be shown before all is read: the files that there are, those that are open,
  ;; and what decides how these are rendered
  (define (first? path)
    (or (hash-has-key? files path) (regexp-match? #rx"[.]rkt$" path) (default-template? path)))
  (define index
    (let loop ([index (project-index before)] [left changed] [now? first?])
      (cond
        [(<= (length left) many) (index-update index left read)]
        [else
         (define-values (now later) (partition now? left))
         (define next (index-update index now read))
         (when (or (eq? now? first?) (pair? now))
           (publish! (project stamps children next later (hash-keys still-fresh))))
         (define-values (some others) (split-at later (min many (length later))))
         (define asked (urgent))
         (loop (index-update next some read) others (λ (path) (member path asked)))])))
  (define after (project stamps children index '() (hash-keys still-fresh)))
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
     "a new file is known as such without a time of change, as on Windows"
     (define now (* 1000000 (inexact->exact (floor (current-inexact-milliseconds)))))
     (define-values (_stamp time)
       (stamp-and-time-in (hasheq 'mode #o100644 'modify-time-nanoseconds now 'change-time-nanoseconds 0 'size 1 'inode 0)))
     (check-equal? time (/ now 1000000)))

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
     "an answer at once may be old, but not about what was not known, and news follow"
     (define before (look))
     (put "sudden" "")
     (define next (news))
     (check-eq? (look-at-once '("") '()) before)
     (check-not-false (sync/timeout 10 next))
     (check-true (hash-has-key? (project-stamps (latest-look)) "sudden"))
     (make-directory "opened")
     (put "opened/x.html.pm" "")
     (check-pred string? (index-version (project-index (look-at-once '() '("opened/x.html.pm"))) "opened/x.html.pm"))
     (delete-directory/files "opened")
     (delete-file "sudden")
     (check-false (hash-ref (project-children (look-at-once '("nowhere") '())) "nowhere" #f)))

    (test-case
     "a long look shows what it has, and what someone asks for comes first"
     (make-directory "many")
     (define (page n) (format "many/~a.html.pm" n))
     (define count (* 4 many))
     (for ([n count]) (put (page n) "◊old{x}"))
     (put "many/pollen.rkt" "#lang racket/base\n(define (old . x) 1)")
     (define one (watcher #f nothing 0))
     (define (look-here urgent) (look-again one (hash) (hash (page 7) #t) urgent) (watcher-latest one))
     (define (known? project path) (and (index-version (project-index project) path) (not (member path (project-unread project)))))
     (define pictures '())
     (define (collect path) (λ () (set! pictures (append pictures (list (watcher-latest one)))) (list path)))
     (define whole (look-here (collect (page (sub1 count)))))
     (check-false (project-indexing? whole))
     (define first (car pictures))
     (check-true (project-indexing? first))
     (check-equal? (project-children first) (project-children whole))
     (check-not-false (known? first (page 7)))
     (check-not-false (known? first "many/pollen.rkt"))
     (check-false (known? first (page (sub1 count))))
     (check-not-false (known? (cadr pictures) (page (sub1 count))))
     ;; The same when all are known, but have changed
     (for ([n count]) (put (page n) "◊new{x}"))
     (check-exn #rx"broken" (λ () (look-here (λ () (error "broken")))))
     (define halfway (watcher-latest one))
     (check-true (project-indexing? halfway))
     (check-false (known? halfway (page 8)))
     (check-not-false (known? halfway (page 7)))
     ;; What was left is read by the next look, although no stamp differs from that picture
     (define after (tag-summaries (project-index (look-here (λ () '()))) number->string))
     (check-equal? (hash-ref (hash-ref after "#new") 'uses) count)
     (check-equal? (hash-ref (hash-ref after "many/pollen.rkt#old") 'uses) 0)
     (delete-directory/files "many"))

    (test-case
     "files that are not text have a version and no tags"
     (call-with-output-file "latin.pm" (λ (out) (void (write-bytes #"\351 \342\227\212em{x}" out))))
     (check-pred string? (index-version (project-index (look)) "latin.pm"))
     (check-false (uses "#em"))))

  (delete-directory/files root))
