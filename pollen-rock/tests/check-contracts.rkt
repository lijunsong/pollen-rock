#lang racket

;; Tests that every function and struct at the top level of a module has a
;; contract. See CLAUDE.md for the rule.

(require racket/runtime-path
         syntax/modread)

(define-runtime-path project-root "../..")

;; Not our server code: the old and new front ends' dependencies, and the
;; sample project, which is written the way users write theirs.
(define skipped-directories '("node_modules" "fixtures" "compiled" ".git"))

(define/contract (racket-files)
  (-> (listof path?))
  (for/list ([path (in-directory
                    project-root
                    (lambda (dir)
                      (define-values (_base name _dir?) (split-path dir))
                      (not (member (path->string name) skipped-directories))))]
             #:when (path-has-extension? path #".rkt"))
    (simplify-path path)))

(define/contract (read-module path)
  (-> path? syntax?)
  (with-module-reading-parameterization
    (lambda ()
      (call-with-input-file path
        (lambda (in)
          (port-count-lines! in)
          (read-syntax path in))))))

;; The definitions in a module that need a contract and have none, as
;; (cons name line)
(define/contract (unannotated stx)
  (-> syntax? (listof (cons/c symbol? (or/c exact-positive-integer? #f))))
  (define (found name) (list (cons (syntax-e name) (syntax-line name))))
  (syntax-case* stx (module module* module+ #%module-begin define struct lambda λ case-lambda)
                (lambda (a b) (eq? (syntax-e a) (syntax-e b)))
    [(module _ _ form ...) (append-map unannotated (syntax->list #'(form ...)))]
    [(module* _ _ form ...) (append-map unannotated (syntax->list #'(form ...)))]
    ;; tests may define small helpers freely
    [(module+ name form ...)
     (if (eq? (syntax-e #'name) 'test)
         '()
         (append-map unannotated (syntax->list #'(form ...))))]
    [(#%module-begin form ...) (append-map unannotated (syntax->list #'(form ...)))]
    [(define (head . _) . _) (found (let loop ([h #'head]) ; curried: (define ((f a) b) ...)
                                      (if (identifier? h) h (loop (car (syntax-e h))))))]
    [(define name (lambda . _)) (found #'name)]
    [(define name (λ . _)) (found #'name)]
    [(define name (case-lambda . _)) (found #'name)]
    [(struct name . _) (found #'name)]
    [_ '()]))

(module+ test
  (require rackunit)

  (test-case
   "every function has a contract (define/contract, struct/contract)"
   (check-equal?
    (for*/list ([path (racket-files)]
                [problem (unannotated (read-module path))])
      (format "~a:~a: ~a" path (cdr problem) (car problem)))
    '()))

  ;; the check itself
  (define (names . forms)
    (map car (unannotated (datum->syntax #f `(module m racket (#%module-begin ,@forms))))))
  (check-equal? (names '(define (f x) x)
                       '(define ((g x) y) x)
                       '(define h (lambda (x) x))
                       '(struct s (a))
                       '(module+ main (define (k) 1)))
                '(f g h s k))
  (check-equal? (names '(define/contract (f x) (-> any/c any/c) x)
                       '(define x 1)
                       '(define p (make-parameter #f))
                       '(struct/contract s ([a any/c]))
                       '(module+ test (define (helper) 1)))
                '()))
