#lang racket/base

;; What the names of files say. Paths are relative to the project and separated by
;; "/", as in the protocol; "" is the project itself.

(require racket/contract
         racket/list
         racket/string)

(provide parent-of
         name-of
         join-path
         ancestors
         within?
         resolve-path
         tagged?
         page?
         rendered-name?
         default-template?
         setup-file?
         outputs-of
         output-of
         output-names)

;; The directory it is directly in
(define/contract (parent-of path)
  (-> string? string?)
  (cond [(regexp-match #rx"^(.*)/[^/]*$" path) => second] [else ""]))

(define/contract (name-of path)
  (-> string? string?)
  (car (regexp-match #rx"[^/]*$" path)))

(define/contract (join-path directory name)
  (-> string? string? string?)
  (if (string=? directory "") name (string-append directory "/" name)))

;; The directories it is in, the closest first, and "" last
(define/contract (ancestors path)
  (-> string? (listof string?))
  (let loop ([directory (parent-of path)])
    (if (string=? directory "") '("") (cons directory (loop (parent-of directory))))))

;; Whether it is that directory or in it
(define/contract (within? path directory)
  (-> string? string? boolean?)
  (or (string=? directory "") (string=? path directory) (string-prefix? path (string-append directory "/"))))

;; #f if that is outside of the project
(define/contract (resolve-path directory relative)
  (-> string? string? (or/c string? #f))
  (let loop ([names (string-split relative "/" #:trim? #f)] [base (reverse (string-split directory "/"))])
    (cond
      [(null? names) (string-join (reverse base) "/")]
      [(string=? (car names) ".") (loop (cdr names) base)]
      [(string=? (car names) "..") (and (pair? base) (loop (cdr names) (cdr base)))]
      [else (loop (cdr names) (cons (car names) base))])))

;; Whether a file is written in Pollen or Racket, and so can use or define tags
(define/contract (tagged? path)
  (-> string? boolean?)
  (regexp-match? #px"[.](?:rkt|pmd?|pp|p)$" path))

;; Whether it is markup or Markdown, which Pollen puts in a template
(define/contract (page? path)
  (-> string? boolean?)
  (regexp-match? #px"[.]pmd?$" path))

;; Whether Pollen makes another file of it, going by its name: templates do not count
(define/contract (rendered-name? path)
  (-> string? boolean?)
  (and (regexp-match? #px"[^/][.](?:pmd?|pp|p|ptree|scrbl)$" path) (not (default-template? path))))

(define/contract (default-template? path)
  (-> string? boolean?)
  (string-prefix? (name-of path) "template."))

(define/contract (setup-file? path)
  (-> string? boolean?)
  (string=? (name-of path) "pollen.rkt"))

;; The output files of a source, by the rules of Pollen: "a.html" for "a.html.pm" and
;; "a_html.pm", and one for each target for "a.poly.pm". None for other files.
(define/contract (outputs-of path poly-targets)
  (-> string? (listof string?) (listof string?))
  (cond
    [(regexp-match #px"^(.*[^/])[.]scrbl$" path) => (λ (m) (list (string-append (second m) ".html")))]
    [(regexp-match #px"^(.*[^/])[.](?:pmd?|pp|p)$" path)
     => (λ (m)
          (define name (second m))
          (define output (if (string-contains? (name-of name) ".") name (regexp-replace #px"_([^_/]+)$" name ".\\1")))
          (if (string-suffix? output ".poly")
              (for/list ([target poly-targets]) (string-append (substring output 0 (- (string-length output) 4)) target))
              (list output)))]
    [else '()]))

;; The one output file. #f if it has none or, as a poly source, may have several.
(define/contract (output-of path)
  (-> string? (or/c string? #f))
  (define found (outputs-of path '()))
  (and (pair? found) (car found)))

;; The names of what is made of the sources among the files of a directory, as a hash
(define/contract (output-names names poly-targets)
  (-> (listof string?) (listof string?) hash?)
  (for*/hash ([name names] [output (outputs-of name poly-targets)]) (values output #t)))

(module+ test
  (require rackunit)
  (check-equal? (map parent-of '("a" "a/b" "a/b/c")) '("" "a" "a/b"))
  (check-equal? (ancestors "a/b/c") '("a/b" "a" ""))
  (check-equal? (ancestors "c") '(""))
  (check-equal? (map (λ (path) (within? path "a")) '("a" "a/b" "ab" "b/a")) '(#t #t #f #f))
  (check-equal? (map (λ (path) (resolve-path "a/b" path)) '("c" "../c" "./c" "../../../c")) '("a/b/c" "a/c" "a/b/c" #f))
  (check-equal? (map (λ (path) (outputs-of path '("html" "pdf")))
                     '("a.html.pm" "d_x/a_b_html.pmd" "s.css.pp" "t.html.p" "x.poly.pm" "d/x_poly.pp" "m.scrbl" "i.ptree" "a.html" ".pm"))
                '(("a.html") ("d_x/a_b.html") ("s.css") ("t.html") ("x.html" "x.pdf") ("d/x.html" "d/x.pdf") ("m.html") () () ()))
  (check-equal? (map output-of '("a.html.pm" "x.poly.pm" "a.html")) '("a.html" #f #f))
  (check-equal? (output-names '("a.html.pm" "b.poly.pm" "c.txt") '("pdf")) (hash "a.html" #t "b.pdf" #t))
  (check-equal? (map rendered-name? '("a.html.pm" "template.html.p" "x/template.css.pp" "i.ptree" "pollen.rkt" ".pm"))
                '(#t #f #f #t #f #f)))
