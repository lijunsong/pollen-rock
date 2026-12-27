#lang racket/base

;; project.sync: keeps a client up to date, over any number of broken connections
;;
;; A client says what it looks at. That gives a *state*: all that it needs to know, as one
;; value. It gets the first state whole and then only differences, each from one state,
;; which it names with a token, to the next. The server remembers the latest states. So a
;; client that comes back names the one it has, and gets the difference, whatever it
;; missed. If the server does not know that state, because it was restarted, the client
;; gets all of it. There is no other case, and none in which either has to guess.

(require json
         racket/contract
         "build.rkt"
         "index.rkt"
         "paths.rkt"
         "picture.rkt"
         "project.rkt"
         "source.rkt"
         "../guard.rkt")

(provide project-sync
         view/c)

;; `directories`: those whose entries it shows. `documents`: those that are open, as
;; (list path target build?).
(define view/c (list/c (listof (or/c "" project-path/c))
                       (listof (list/c project-path/c (or/c target/c #f) boolean?))))

;; ---------------------------------------------------------------- states

;; The parts of a state, which are those of SyncEvent in protocol/schema.json. Each is a
;; hash from paths or names to JSON, except 'server, which is JSON. The entries of
;; directories are a hash once more, because they can be long.
(define state/c (hash/c symbol? any/c #:flat? #t))

(define/contract (state-of project view)
  (-> project? view/c state/c)
  (define-values (directories documents) (apply values view))
  (define index (project-index project))
  (define (present keys value-of) (for*/hash ([key keys] [value (in-value (value-of key))] #:when value) (values key value)))
  (hasheq 'server (server-state project)
          'directories (present directories (λ (directory) (entries-of project directory)))
          'setups (for/hash ([(home one) (index-setups index)])
                    (values home (hasheq 'commandChar (string (setup-command-char one)) 'polyTargets (setup-poly-targets one))))
          'tags (tag-summaries index version-of-serial)
          'files (present (map car documents) (λ (path) (file-state project path)))
          'builds (for*/hash ([document documents]
                              #:when (caddr document)
                              [result (in-value (build-of project (car document) (cadr document)))]
                              #:when result)
                    (values (car document) result))
          'problems (render-problems)))

;; Not the same after a restart, when the numbers begin again
(define run (number->string (inexact->exact (floor (current-inexact-milliseconds))) 16))
(define/contract (version-of-serial serial)
  (-> exact-integer? string?)
  (string-append run "." (number->string serial)))

;; What tells whether a file has changed, and to what. #f if it is gone.
(define/contract (file-state project path)
  (-> project? project-path/c (or/c jsexpr? #f))
  (define stamp (hash-ref (project-stamps project) path #f))
  (define version (index-version (project-index project) path))
  (and (string? stamp) version (hasheq 'stamp stamp 'version version)))

;; The entries of a directory: name -> Role in protocol/schema.json. #f if it is gone.
(define/contract (entries-of project directory)
  (-> project? string? (or/c hash? #f))
  (define index (project-index project))
  (define names (hash-ref (project-children project) directory #f))
  (define targets (setup-poly-targets (setup-for index (join-path directory "any"))))
  ;; Making this for thousands of files takes longer than all the rest
  (define made-of (list names targets (named-templates index) (directories-with-sources index)))
  (define last (hash-ref last-entries directory #f))
  (cond
    [(not names) #f]
    [(and last (andmap eq-or-equal? (car last) made-of)) (cdr last)]
    [else
     (define outputs (output-names names targets))
     (define entries
       (for/hash ([name names])
         (define path (join-path directory name))
         (define directory? (eq? (hash-ref (project-stamps project) path #f) 'directory))
         (values name
                 (cond [directory? (if (hash-has-key? (directories-with-sources index) path) "sources" "directory")]
                       [(hash-has-key? outputs name) "output"]
                       [(rendered? index path) "source"]
                       [else "file"]))))
     (hash-set! last-entries directory (cons made-of entries))
     entries]))
(define last-entries (make-hash)) ; directory -> (cons what it was made of, entries)

(define/contract (eq-or-equal? a b)
  (-> any/c any/c boolean?)
  (or (eq? a b) (equal? a b)))

;; ---------------------------------------------------------------- differences

;; What turns `before` into `after`, both hashes: new values, and null for what is gone
(define/contract (difference before after [between (λ (_ value) value)])
  (->* (hash? hash?) ((-> any/c any/c jsexpr?)) hash?)
  (define changed
    (for/hasheq ([(key value) (in-hash after)]
                 #:unless (let ([was (hash-ref before key #f)]) (and was (eq-or-equal? was value))))
      (values (string->symbol key) (between (hash-ref before key #f) value))))
  (for/fold ([all changed]) ([key (in-hash-keys before)] #:unless (hash-has-key? after key))
    (hash-set all (string->symbol key) (json-null))))

;; SyncEvent in protocol/schema.json, without its token
(define/contract (event-between before after)
  (-> (or/c state/c #f) state/c jsexpr?)
  (define all
    (for/hasheq ([(part value) (in-hash after)])
      (define was (if before (hash-ref before part) (hash)))
      (values part
              (case part
                [(server) (if (equal? was value) (hasheq) value)]
                [(directories) (difference was value (λ (was entries) (difference (or was (hash)) entries)))]
                [else (difference was value)]))))
  (for/fold ([event (hasheq 'complete (not before))]) ([(part value) all] #:unless (zero? (hash-count value)))
    (hash-set event part value)))

;; ---------------------------------------------------------------- the stream

;; token -> state. A client that was away for longer than this gets everything again.
(define remembered (make-hash))
(define most-remembered 256)
(define next-token 0)
(define remembering (make-semaphore 1))

(define/contract (remember state)
  (-> state/c string?)
  ;; Not `exclusively`: nothing here takes long enough for the client to leave
  (call-with-semaphore
   remembering
   (λ ()
     (define token (version-of-serial next-token))
     (hash-set! remembered token state)
     (hash-remove! remembered (version-of-serial (- next-token most-remembered)))
     (set! next-token (add1 next-token))
     token)))

;; Clients that hear nothing for longer than twice this think that the connection is broken.
;; Writing is also how the server notices that a client is gone.
(define seconds-between-signs-of-life 10)

;; client -> what ends its stream. A client that looks at something else asks anew. The
;; stream before that ends by itself, because if the client broke it off, the browser would
;; have to make a new connection for the next request.
(define streams (make-hash))

;; Writes a SyncEvent for each change. The first one comes at once, even if there is none.
;; `opened`: directories that someone has just unfolded. They are read from disk first, so
;; the first event has what other programs did there. A client that has nothing was just
;; loaded, and then we look at the whole project. The first event does not wait for that:
;; it tells what is known already, and what has changed since then follows. A client that
;; comes back needs neither.
(define/contract (project-sync client have view [opened '()])
  (->* (string? (or/c string? #f) view/c) ((listof (or/c "" project-path/c))) (-> output-port? void?))
  (define replaced (make-semaphore 0))
  (define earlier (hash-ref streams client #f))
  (hash-set! streams client replaced)
  (when earlier (semaphore-post earlier))
  (λ (out)
    (define (send event)
      (write-json event out)
      (newline out)
      (flush-output out))
    (unless have (look-at-all))
    (unless (null? opened) (semaphore-wait (look opened)))
    (let loop ([state (and have (hash-ref remembered have #f))] [token have] [first? #t])
      (define next (news))
      (define-values (directories files) (values (car view) (map car (cadr view))))
      ;; One that did not exist can do so by now, and then nobody has read it yet
      (define (exists? path) (hash-has-key? (project-stamps (picture)) path))
      (define project (if first? (picture-with directories files) (picture-with '() (filter exists? files))))
      (define now (state-of project view))
      (define same? (and state (equal? state now)))
      (define now-token (if same? token (remember now)))
      (when (or first? (not same?))
        (send (hash-set (event-between state now) 'token now-token)))
      (define woken (sync/timeout seconds-between-signs-of-life next (wrap-evt replaced (λ (_) 'replaced))))
      (unless woken (newline out) (flush-output out))
      (unless (eq? woken 'replaced) (loop now now-token #f)))
    (when (eq? (hash-ref streams client #f) replaced) (hash-remove! streams client))))

(module+ test
  (require rackunit
           racket/file
           racket/port)

  (define root (simplify-path (make-temporary-directory)))
  (define (put path text) (display-to-file text path #:exists 'truncate/replace))

  ;; A client: what it has, and the stream that it reads
  (define (follow client have directories [documents '()])
    (semaphore-wait (look-at-all)) ; so that the first event has every change until now
    (follow/at-once client have directories documents))
  (define (follow/at-once client have directories [documents '()] [opened '()])
    (define-values (in out) (make-pipe))
    (thread (λ () ((project-sync client have (list directories documents) opened) out) (close-output-port out)))
    in)
  (define (next in)
    (define line (sync/timeout 20 (read-line-evt in)))
    (cond [(equal? line "") (next in)]
          [(string? line) (string->jsexpr line)]
          [else line]))
  ;; What a client knows after an event. The one in core/sync.ts must do the same.
  (define (apply-event state event)
    (define (merge into changes nested?)
      (for/fold ([into into]) ([(key value) changes])
        (cond [(equal? value (json-null)) (hash-remove into key)]
              [nested? (hash-set into key (merge (hash-ref into key (hasheq)) value #f))]
              [else (hash-set into key value)])))
    (define base (if (hash-ref event 'complete) (hasheq) state))
    (for/fold ([state base]) ([(part changes) event] #:unless (memq part '(complete token)))
      (hash-set state part
                (if (eq? part 'server) changes (merge (hash-ref state part (hasheq)) changes (eq? part 'directories))))))
  (define (without-empty state)
    (for/hasheq ([(part value) state] #:unless (equal? value (hasheq))) (values part value)))
  (define (whole directories [documents '()])
    (without-empty (apply-event #f (next (follow "whole" #f directories documents)))))

  (parameterize ([current-directory root])
    (put "pollen.rkt" "#lang racket/base\n(define (note . x) 1)")
    (put "a.html.pm" "#lang pollen\n◊note{x}")
    (put "a.html" "")
    (make-directory "dir")
    (put "dir/plain.txt" "")

    (test-case
     "all that a client needs to know"
     (define event (next (follow "one" #f '("" "dir" "gone") '(("a.html.pm" #f #f) ("gone.html.pm" #f #t)))))
     (check-true (hash-ref event 'complete))
     (check-equal? (hash-ref event 'directories)
                   (hasheq '|| (hasheq 'pollen.rkt "file" 'a.html.pm "source" 'a.html "output" 'dir "directory")
                           'dir (hasheq 'plain.txt "file")))
     (check-equal? (hash-ref event 'setups) (hasheq '|| (hasheq 'commandChar "◊" 'polyTargets '("html"))))
     (check-equal? (hash-ref (hash-ref (hash-ref event 'tags) '|pollen.rkt#note|) 'uses) 1)
     (check-equal? (hash-keys (hash-ref event 'files)) '(a.html.pm))
     (check-false (hash-has-key? event 'builds)))

    (test-case
     "only what has changed"
     (define in (follow "two" #f '("")))
     (next in)
     (put "b.html.pm" "")
     (look '("b.html.pm"))
     (check-equal? (hash-remove (next in) 'token)
                   (hasheq 'complete #f 'directories (hasheq '|| (hasheq 'b.html.pm "source")))))

    (test-case
     "a client that comes back gets what it missed, and nothing else"
     (define first (next (follow "three" #f '("" "dir"))))
     (check-equal? (hash-remove (next (follow "three" (hash-ref first 'token) '("" "dir"))) 'token) (hasheq 'complete #f))
     (delete-file "b.html.pm")
     (delete-directory/files "dir")
     (check-equal? (hash-remove (next (follow "three" (hash-ref first 'token) '("" "dir"))) 'token)
                   (hasheq 'complete #f 'directories (hasheq '|| (hasheq 'b.html.pm (json-null) 'dir (json-null)) 'dir (json-null))))
     (check-true (hash-ref (next (follow "three" "of another run" '(""))) 'complete)))

    (test-case
     "a client that was just loaded gets at once what is known, and what is new follows"
     (next (follow "at once" #f '(""))) ; now all is known
     (define names (for/list ([n 50]) (format "new~a" n)))
     (for ([name names]) (put name ""))
     (define in (follow/at-once "at once" #f '("")))
     (define (all? state) (for/and ([name names]) (hash-has-key? (hash-ref (hash-ref state 'directories) '||) (string->symbol name))))
     (check-true (let loop ([state (apply-event #f (next in))]) (or (all? state) (loop (apply-event state (next in))))))
     (for-each delete-file names))

    (test-case
     "an open file that was gone comes back"
     (define in (follow "back" #f '() '(("back.txt" #f #f))))
     (check-false (hash-has-key? (next in) 'files))
     (put "back.txt" "back")
     (look '(""))
     (check-equal? (hash-keys (hash-ref (next in) 'files)) '(back.txt))
     (delete-file "back.txt"))

    (test-case
     "a directory is read when it is opened, and not when a client comes back"
     (make-directory "opened")
     (define token (hash-ref (next (follow "opens" #f '("" "opened"))) 'token))
     (put "opened/new" "")
     (put "at the top" "")
     (define (missed opened) (hash-remove (next (follow/at-once "opens" token '("" "opened") '() opened)) 'token))
     (check-equal? (missed '()) (hasheq 'complete #f))
     (check-equal? (missed '("opened")) (hasheq 'complete #f 'directories (hasheq 'opened (hasheq 'new "file"))))
     (check-equal? (missed '("")) (hasheq 'complete #f 'directories (hasheq 'opened (hasheq 'new "file") '|| (hasheq '|at the top| "file"))))
     (delete-directory/files "opened")
     (delete-file "at the top"))

    (test-case
     "the stream before ends when the client asks anew"
     (define before (follow "four" #f '("")))
     (next before)
     (next (follow "four" #f '("")))
     (check-pred eof-object? (next before)))

    (test-case
     "a document that is shown is built after each change, also while nobody listens"
     (define documents '(("a.html.pm" #f #t)))
     (put "template.html.p" "◊(->html doc)")
     (define (build-in state) (hash-ref (hash-ref state 'builds (hasheq)) 'a.html.pm #f))
     (define (finished in state)
       (let loop ([state (apply-event state (next in))])
         (if (equal? (hash-ref (build-in state) 'status) "running") (loop (apply-event state (next in))) state)))
     (define in (follow "five" #f '() documents))
     (define state (finished in #f))
     (define (names state) (map (λ (call) (hash-ref call 'name)) (hash-ref (build-in state) 'calls)))
     (check-equal? (length (names state)) 1)
     (put "a.html.pm" "#lang pollen\n◊string-append{x}")
     (look '("a.html.pm"))
     (define after (finished in state))
     (check-equal? (names after) '("string-append"))
     (check-equal? (build-in (whole '() documents)) (build-in after)))

    (test-case
     "whatever is missed, each client ends up with the same as one that starts anew"
     (define paths '("a.html.pm" "b.html.pm" "pollen.rkt" "x/pollen.rkt" "x/c.html.pm" "x/y/d.css.pp"))
     (define texts '("#lang pollen\n◊note{x} ◊em{y}" "◊em{" "#lang racket/base\n(define (em . x) 1)" "#lang racket/base\n(module setup racket/base (define command-char #\\@))"))
     (define (pick from) (list-ref from (random (length from))))
     (random-seed 3)
     (define view '("" "x" "x/y"))
     (for/fold ([have #f] [state #f] [in #f] #:result (void)) ([round 120])
       (for ([_ (random 4)])
         (define path (pick paths))
         (cond [(zero? (random 3)) (when (file-exists? path) (delete-file path))
                                   (when (zero? (random 4)) (delete-directory/files "x" #:must-exist? #f))]
               [else (make-parent-directory* path) (put path (pick texts))]))
       ;; It asks anew, sometimes with an old state, as one does whose last messages were lost
       (define event (next (follow "six" have view)))
       (define now (apply-event state event))
       (check-equal? (without-empty now) (whole view) (format "round ~a" round))
       (if (zero? (random 3)) (values have state in) (values (hash-ref event 'token) now in)))))

  (delete-directory/files root))
