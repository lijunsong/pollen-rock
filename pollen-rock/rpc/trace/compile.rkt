#lang racket/base

;; Compiles the project's Racket code, as `raco make` does. Racket itself does
;; not keep what it compiled, so each new process would do it again, which takes
;; most of the time of a build.

(require racket/contract
         racket/list
         racket/path
         compiler/cm
         (only-in pollen/private/project get-directory-require-files))

(provide compile-code-for)

;; Compiles what `source` requires without saying so, its pollen.rkt, and returns that
(define/contract (compile-code-for source)
  (-> complete-path? (listof path?))
  (define files (or (get-directory-require-files source) '()))
  (define compiled files)
  (parameterize ([manager-compile-notify-handler (λ (path) (set! compiled (cons path compiled)))]
                 [current-namespace (make-base-empty-namespace)]
                 ;; Looking for changes in installed packages would take most of the time
                 [manager-skip-file-handler file-stamp-in-collection])
    (for ([file files])
      ;; What is wrong will be reported when the file is used
      (with-handlers ([exn:fail? void]) (managed-compile-zo file))))
  (for-each date-like-sources (remove-duplicates (map path-only compiled)))
  files)

;; Racket uses what it compiled if that is not older than the source, in whole seconds. A
;; source that changes in the second in which it was compiled would then stay the old one
;; for good. Not if what was compiled has the time of its source.
(define/contract (date-like-sources directory)
  (-> path? void?)
  (define compiled (build-path directory "compiled"))
  (for ([name (if (directory-exists? compiled) (directory-list compiled) '())])
    (define source (cond [(regexp-match #rx"^(.*)_rkt[.]zo$" (path->string name)) => (λ (m) (build-path directory (string-append (cadr m) ".rkt")))]
                         [else #f]))
    (define (seconds path) (file-or-directory-modify-seconds path #f (λ () 0)))
    (when (and source (< 0 (seconds source) (seconds (build-path compiled name))))
      (with-handlers ([exn:fail:filesystem? void]) ; another build was faster
        (file-or-directory-modify-seconds (build-path compiled name) (seconds source))))))

(module+ test
  (require rackunit
           racket/file)
  (define root (simplify-path (path->complete-path (make-temporary-directory))))
  (define setup (build-path root "pollen.rkt"))
  (define page (build-path root "index.html.pm"))
  (define (compiled?) (file-exists? (build-path root "compiled" "pollen_rkt.zo")))
  (display-to-file "#lang pollen\nhi" page)
  (parameterize ([current-directory root])
    (check-not-exn (λ () (compile-code-for page)) "no code at all")
    (display-to-file "#lang racket/base\n(define" setup)
    (check-not-exn (λ () (compile-code-for page)) "code that does not compile")
    (check-false (compiled?))
    (display-to-file "#lang racket/base\n(provide x) (define x 1)" setup #:exists 'truncate)
    (compile-code-for page)
    (check-true (compiled?))
    (check-equal? (file-or-directory-modify-seconds (build-path root "compiled" "pollen_rkt.zo"))
                  (file-or-directory-modify-seconds setup)))
  (delete-directory/files root))
