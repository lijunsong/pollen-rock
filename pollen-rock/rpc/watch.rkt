#lang racket/base

;; project.watch: reports changes to the project's files, whoever makes them
;;
;; This looks at every file once a second. The operating system could notify us
;; instead, but not alike everywhere: a Mac needs an open file for each file
;; watched, and not every system says which file changed. Looking takes 5 ms for a
;; project of 900 files, and works the same on all of them.

(require racket/contract
         "stream.rkt")

(provide project-watch
         snapshot)

;; Path -> what identifies the state of the file: any change to it changes this
;; (flat, because checking each key again at each use would cost more than looking)
(define snapshot/c (hash/c string? any/c #:flat? #t))

;; Also often enough for a heartbeat
(define seconds-between-looks 1)

(define/contract (project-watch)
  (-> (-> output-port? void?))
  (λ (out)
    (define send (event-sender out))
    (define first-snapshot (snapshot))
    (send (hasheq 'type "ready"))
    (let loop ([before first-snapshot])
      (sleep seconds-between-looks)
      (define after (snapshot))
      (define event (changes before after))
      (if event (send event) (heartbeat out))
      (loop after))))

;; What Pollen, git and package managers keep for themselves
(define/contract (ignored? name)
  (-> string? boolean?)
  (or (regexp-match? #rx"^[.]" name)
      (and (member name '("compiled" "node_modules")) #t)))

;; Links to directories are not followed, since they can lead around in circles.
(define/contract (snapshot)
  (-> snapshot/c)
  (define root (current-directory))
  (define found (make-hash))
  (define (visit-directory directory prefix)
    (for ([name (map path->string (unless-gone (λ () (directory-list directory)) '()))]
          #:unless (ignored? name))
      (define full (build-path directory name))
      (define path (string-append prefix name))
      (define state (unless-gone (λ () (state-of full)) #f))
      (when state (hash-set! found path state))
      (when (and (eq? state 'directory) (not (link-exists? full))) (visit-directory full (string-append path "/")))))
  (visit-directory root "")
  found)

(define/contract (state-of path)
  (-> path? any/c)
  (cond
    [(directory-exists? path) 'directory] ; its entries are looked at separately
    [else
     (define stat (file-or-directory-stat path))
     (list (hash-ref stat 'modify-time-nanoseconds) (hash-ref stat 'size) (hash-ref stat 'inode))]))

;; Files can disappear while we look at them.
(define/contract (unless-gone look default)
  (-> (-> any/c) any/c any/c)
  (with-handlers ([exn:fail:filesystem? (λ (e) default)])
    (look)))

;; -> a "changed" event, or #f if nothing has
(define/contract (changes before after)
  (-> snapshot/c snapshot/c (or/c hash? #f))
  (define (paths-where keep? from)
    (sort (for/list ([(path state) (in-hash from)] #:when (keep? path state)) path) string<?))
  (define added (paths-where (λ (path _) (not (hash-has-key? before path))) after))
  (define removed (paths-where (λ (path _) (not (hash-has-key? after path))) before))
  (define modified
    (paths-where (λ (path state) (not (equal? state (hash-ref before path state)))) after))
  (and (ormap pair? (list added removed modified))
       (hasheq 'type "changed" 'added added 'removed removed 'modified modified)))

(module+ test
  (require rackunit
           racket/file
           racket/port
           json)

  (define root (make-temporary-directory))

  ;; What is reported when `change!` runs
  (define (report change!)
    (define before (snapshot))
    (change!)
    (define event (changes before (snapshot)))
    (and event (map (λ (key) (hash-ref event key)) '(added removed modified))))
  (define (put path text) (display-to-file text path #:exists 'truncate))

  (parameterize ([current-directory root])
    (check-equal? (report (λ () (make-directory* "a/b") (put "a/b/f" "1") (put "g" "1")))
                  '(("a" "a/b" "a/b/f" "g") () ()))
    (check-false (report void))
    (check-equal? (report (λ () (put "g" "2"))) '(() () ("g")) "same size, same second")
    (check-equal? (report (λ () (rename-file-or-directory "g" "h"))) '(("h") ("g") ()))
    (check-equal? (report (λ ()
                            (define seconds (file-or-directory-modify-seconds "h"))
                            (put "new" "3")
                            (file-or-directory-modify-seconds "new" seconds)
                            (rename-file-or-directory "new" "h" #t)))
                  '(() () ("h")) "replaced, as most editors do")
    (check-false (report (λ () (make-directory "compiled") (put "compiled/x" "") (put ".hidden" ""))))
    (unless (eq? (system-type) 'windows)
      (check-equal? (report (λ () (put "back\\slash" ""))) '(("back\\slash") () ())
                    "a name that the API refuses"))
    (check-equal? (report (λ () (delete-directory/files "a"))) '(() ("a" "a/b" "a/b/f") ()))

    (make-directory "loop")
    (make-file-or-directory-link root "loop/around")
    (make-file-or-directory-link "nowhere" "loop/broken")
    (check-equal? (hash-ref (snapshot) "loop/around") 'directory)

    (test-case
     "the stream"
     (define-values (in out) (make-pipe))
     (define watching (thread (λ () ((project-watch) out))))
     (define (next) ; skips heartbeats
       (define line (sync/timeout 10 (read-line-evt in)))
       (if (equal? line "") (next) (string->jsexpr line)))
     (check-equal? (next) (hasheq 'type "ready" 'seq 1))
     (put "s" "")
     (check-equal? (next) (hasheq 'type "changed" 'seq 2 'added '("s") 'removed '() 'modified '()))
     (kill-thread watching)))

  (delete-directory/files root))
