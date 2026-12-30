#lang racket/base

;; Compiles the project's Racket code, as `raco make` does. Racket itself does
;; not keep what it compiled, so each new process would do it again, which takes
;; most of the time of a build.

(require racket/contract
         racket/list
         racket/path
         compiler/cm
         compiler/compilation-path
         (only-in pollen/private/project get-directory-require-files))

(provide compile-code-for)

;; Compiles what `source` requires without saying so, its pollen.rkt
(define/contract (compile-code-for source)
  (-> complete-path? void?)
  (define files (or (get-directory-require-files source) '()))
  (define compiled files)
  (parameterize ([manager-compile-notify-handler (λ (path) (set! compiled (cons path compiled)))]
                 [current-namespace (make-base-empty-namespace)]
                 ;; Looking for changes in installed packages would take most of the time
                 [manager-skip-file-handler stamp-if-installed])
    (for ([file files])
      ;; What is wrong will be reported when the file is used
      (with-handlers ([exn:fail? void]) (managed-compile-zo file))))
  (for-each date-like-sources (remove-duplicates (map path-only compiled))))

;; What Racket asks of each file before it looks for changes in it. Finding out which are
;; installed takes hundreds of requests to the disk, and this process has loaded them anyway.
(define installed (make-hash)) ; path -> stamp
(define/contract (stamp-if-installed path)
  (-> path? any/c)
  (or (hash-ref installed path #f)
      (let ([stamp (file-stamp-in-collection path)])
        (when stamp (hash-set! installed path stamp))
        stamp)))

;; Racket compiles a file again if what it requires was compiled later, in whole seconds.
;; So if that changes in the second in which both were compiled, the old one stays for
;; good. Not if what was compiled has the time of its source, or an older one while that
;; second lasts. The editor's own changes have a whole second as their time, which was not
;; used before (`touch` in files.rkt).
(define/contract (date-like-sources directory)
  (-> path? void?)
  (define (nanoseconds path)
    (with-handlers ([exn:fail:filesystem? (λ (_) 0)]) (hash-ref (file-or-directory-stat path) 'modify-time-nanoseconds)))
  (for ([source (directory-list directory #:build? #t)] #:when (path-has-extension? source #".rkt"))
    (define compiled (get-compilation-bytecode-file source))
    (define-values (second rest) (quotient/remainder (nanoseconds source) 1000000000))
    (define time (if (and (>= second (current-seconds)) (positive? rest)) (sub1 second) second))
    (when (< 0 time (quotient (nanoseconds compiled) 1000000000))
      (with-handlers ([exn:fail:filesystem? void]) ; another build was faster
        (file-or-directory-modify-seconds compiled time)))))

(module+ test
  (require rackunit
           racket/file)
  (define root (simplify-path (path->complete-path (make-temporary-directory))))
  (define setup (build-path root "pollen.rkt"))
  (define page (build-path root "index.html.pm"))
  ;; Not always in compiled/ next to the source: see PLTCOMPILEDROOTS
  (define (bytecode) (get-compilation-bytecode-file setup))
  (define (compiled?) (file-exists? (bytecode)))
  (display-to-file "#lang pollen\nhi" page)
  (parameterize ([current-directory root])
    (check-not-exn (λ () (compile-code-for page)) "no code at all")
    (display-to-file "#lang racket/base\n(define" setup)
    (check-not-exn (λ () (compile-code-for page)) "code that does not compile")
    (check-false (compiled?))
    (display-to-file "#lang racket/base\n(provide x) (define x 1)" setup #:exists 'truncate)
    (file-or-directory-modify-seconds setup (- (current-seconds) 5))
    (compile-code-for page)
    (check-true (compiled?))
    (check-equal? (file-or-directory-modify-seconds (bytecode))
                  (file-or-directory-modify-seconds setup))
    (test-case
     "code that requires what changes again within a second"
     (define (value) (parameterize ([current-namespace (make-base-namespace)]) (dynamic-require setup 'x)))
     (display-to-file "#lang racket/base\n(require \"more.rkt\") (provide x) (define x (+ 1 y))" setup #:exists 'truncate)
     (for ([n 30])
       (display-to-file (format "#lang racket/base\n(provide y) (define y ~a)" (+ 10 n)) (build-path root "more.rkt") #:exists 'truncate)
       (compile-code-for page)
       (check-equal? (value) (+ 11 n)))))
  (delete-directory/files root))
