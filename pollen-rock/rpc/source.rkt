#lang racket/base

;; What one file says about tags, found by reading it and never by running it:
;; the commands in a Pollen source, or the functions and settings in a .rkt file.

(require racket/contract
         racket/list
         racket/match
         racket/string
         ;; Not its `read-syntax`, which takes "@" for a command wherever it is
         (only-in scribble/reader make-at-reader make-at-readtable)
         "paths.rkt")

(provide analyse
         with-newlines
         (struct-out facts)
         (struct-out use)
         (struct-out argument)
         (struct-out long)
         (struct-out definition)
         (struct-out param)
         (struct-out setup)
         default-setup
         nothing)

;; What is kept of a long value: how it starts, and a digest to tell it from others
(struct/contract long ([start string?] [digest bytes?]) #:transparent)
;; `keyword`: "#:class", or #f if it was given by position. `source` is without quotes or braces.
(struct/contract argument ([keyword (or/c string? #f)] [kind (or/c 'string 'code 'body)] [source (or/c string? long?)])
                 #:transparent)
;; A command that calls `name`. `source` is all of it, but has "…" for a long body.
;; `line`: where it starts, from 1
(struct/contract use ([name string?] [source string?] [arguments (listof argument?)] [line exact-positive-integer?])
                 #:transparent)

(struct/contract param ([kind (or/c 'keyword 'positional 'rest)] [name string?] [optional? boolean?]) #:transparent)
;; `note`: the comment right above it
(struct/contract definition ([name string?] [line exact-positive-integer?] [params (listof param?)]
                             [note (or/c string? #f)] [source string?] [tag? boolean?])
                 #:transparent)

;; What the `setup` submodule of a pollen.rkt sets, as far as it is written out
(struct/contract setup ([command-char char?] [poly-targets (listof string?)]) #:transparent)
(define default-setup (setup #\◊ '("html")))

;; `requires`: the .rkt files of the project that it requires. `templates`: those named
;; in its metas, as the files that Pollen reads, without ".p". `setup`: only of a pollen.rkt.
(struct/contract facts ([uses (listof use?)] [definitions (listof definition?)] [requires (listof string?)]
                        [templates (listof string?)] [setup (or/c setup? #f)])
                 #:transparent)
(define nothing (facts '() '() '() '() #f))

(define/contract (analyse path content command-char)
  (-> string? string? char? facts?)
  (define text (with-newlines content))
  (cond
    [(> (string-length text) max-text) nothing]
    [(string-suffix? path ".rkt") (analyse-code path text command-char)]
    [(and (tagged? path) (has-commands? path text))
     (struct-copy facts nothing
                  [uses (if (for/or ([c (in-string text)]) (char=? c command-char)) (uses-in text command-char) '())]
                  [templates (templates-in path text command-char)])]
    [else nothing]))

(define max-text (* 1024 1024))

;; Racket counts "\r\n" as one character
(define/contract (with-newlines text)
  (-> string? string?)
  (if (string-contains? text "\r") (regexp-replace* #rx"\r\n?" text "\n") text))

;; The first line of a source decides, as in Pollen: "feed.xml.pp" can be plain Racket
(define/contract (has-commands? path text)
  (-> string? string? boolean?)
  (define lang (cond [(regexp-match #px"^\\s*#lang\\s+(\\S+)" text) => second] [else #f]))
  (or (string-suffix? path ".p") (not lang)
      (and (member lang '("pollen" "pollen/markup" "pollen/markdown" "pollen/pre" "pollen/ptree")) #t)))

;; ---------------------------------------------------------------- commands

(define max-source 1000) ; longer ones are no use as an example
(define max-value 200)

(define readers (make-hasheqv)) ; making one takes longer than reading a short file
(define/contract (reader-for command-char)
  (-> char? procedure?)
  (hash-ref! readers command-char (λ () (make-at-reader #:command-char command-char #:syntax? #t #:inside? #t))))

(define readtables (make-hasheqv))
(define/contract (readtable-for command-char)
  (-> char? readtable?)
  (hash-ref! readtables command-char (λ () (make-at-readtable #:command-char command-char))))

;; Only data comes out of reading, whatever a file says
(define-syntax-rule (reading-safely body ...)
  (parameterize ([read-accept-reader #f] [read-accept-lang #f] [read-accept-compiled #f])
    body ...))

(define/contract (port-of text)
  (-> string? input-port?)
  (define in (open-input-string text))
  (port-count-lines! in)
  in)

(define/contract (uses-in text command-char)
  (-> string? char? (listof use?))
  (with-handlers ([exn:fail? (λ (_) (uses-in-broken text command-char))])
    (define document (reading-safely ((reader-for command-char) 'source (port-of text))))
    (if (eof-object? document) '() (commands-in text 0 1 command-char document))))

;; One mistake must not hide a whole file, so then this reads command by command.
;; Each failure can take reading the rest of the file, so not too many of them.
(define/contract (uses-in-broken text command-char)
  (-> string? char? (listof use?))
  (define (line-breaks from to) (for/sum ([c (in-string text from to)] #:when (char=? c #\newline)) 1))
  ;; `line`: that of `from`
  (let loop ([from 0] [line 1] [failures 0] [found '()])
    (define at (and (< failures 50)
                    (for/first ([i (in-range from (string-length text))] #:when (char=? (string-ref text i) command-char)) i)))
    (define (go-on next failures found) (loop next (+ line (line-breaks from next)) failures found))
    (cond
      [(not at) (append* (reverse found))]
      [(regexp-match-positions #rx"^;[^{\n][^\n]*" text (add1 at)) => (λ (m) (go-on (cdar m) failures found))] ; a comment
      [else
       (define in (port-of (substring text at)))
       (define command
         (with-handlers ([exn:fail? (λ (_) #f)])
           (reading-safely
            (parameterize ([current-readtable (readtable-for command-char)]) (read-syntax 'source in)))))
       (define-values (_line _column next) (port-next-location in))
       (if (syntax? command)
           (go-on (max (add1 at) (+ at (sub1 next))) failures
                  (cons (commands-in text at (+ line (line-breaks from at)) command-char command) found))
           (go-on (add1 at) (add1 failures) found))])))

;; The commands in what was read, outer ones first. `offset` and `line`: where in the text reading began.
(define/contract (commands-in text offset line command-char read)
  (-> string? exact-nonnegative-integer? exact-positive-integer? char? any/c (listof use?))
  (define found '())
  (let loop ([v read])
    (define e (if (syntax? v) (syntax-e v) v))
    (when (syntax? v)
      (match (syntax-property v 'scribble)
        [(list 'form datums body)
         #:when (or datums body) ; or else it is Racket code, as in ◊(f x)
         (define one (and (pair? e) (use-of text offset line command-char v e (or datums 0) body)))
         (when one (set! found (cons one found)))]
        [_ (void)]))
    (cond [(pair? e) (loop (car e)) (loop (cdr e))]
          [(vector? e) (for ([x (in-vector e)]) (loop x))]
          [(box? e) (loop (unbox e))]))
  (reverse found))

;; Names, and not Racket code such as ◊(f x){y}
(define tag-name #px"^[^\\s()\\[\\]{}\"'`,;#|\\d][^\\s()\\[\\]{}\"'`,;|]*$")

(define/contract (use-of text offset line command-char stx parts datums body)
  (-> string? exact-nonnegative-integer? exact-positive-integer? char? syntax? pair? exact-nonnegative-integer? any/c (or/c use? #f))
  (define head (if (syntax? (car parts)) (syntax-e (car parts)) (car parts)))
  (define name (and (symbol? head) (symbol->string head)))
  (define-values (from to) (extent offset stx))
  (cond
    [(not (and name from (regexp-match? tag-name name))) #f]
    [else
     (define-values (_from head-end) (extent offset (car parts)))
     (define given (let ([rest (if (syntax? (cdr parts)) (syntax->list (cdr parts)) (cdr parts))])
                     (take rest (min datums (length rest)))))
     ;; After the datums there can only be spaces before the "]"
     (define last-end (for/fold ([end (or head-end from)]) ([datum given]) (let-values ([(_ e) (extent offset datum)]) (or e end))))
     (define content (and body (body-extent text last-end to)))
     (define source
       (cond
         [(<= (- to from) max-source) (substring text from to)]
         [content (string-append (substring text from (min (car content) (+ from max-source))) "…" (substring text (cdr content) to))]
         [else (substring text from (+ from max-source))]))
     (use (short name)
          (string->immutable-string source)
          (append (arguments-of text offset given command-char)
                  (if content (list (argument #f 'body (value (substring text (car content) (cdr content))))) '()))
          (+ line (sub1 (syntax-line stx))))]))

;; Where it starts and ends, or two times #f
(define/contract (extent offset stx)
  (-> exact-nonnegative-integer? any/c (values (or/c exact-integer? #f) (or/c exact-integer? #f)))
  (cond
    [(and (syntax? stx) (syntax-position stx) (syntax-span stx))
     (define from (+ offset (sub1 (syntax-position stx))))
     (values from (+ from (syntax-span stx)))]
    [else (values #f #f)]))

;; What is between "{" and "}", or "|{" and "}|", as a pair of positions
(define/contract (body-extent text after end)
  (-> string? exact-nonnegative-integer? exact-nonnegative-integer? (or/c pair? #f))
  (define opening (regexp-match-positions #px"^[^{|]*(\\|[^\\s{]*\\{|\\{)" text after end))
  (and opening
       (let ([from (cdr (second opening))])
         (cons from (max from (- end (- from (car (second opening)))))))))

(define/contract (arguments-of text offset datums command-char)
  (-> string? exact-nonnegative-integer? list? char? (listof argument?))
  ;; The reader leaves the command character out of ◊x
  (define (is-command? from) (and (> from 0) (char=? (string-ref text (sub1 from)) command-char)))
  (let loop ([datums datums] [keyword #f])
    (match datums
      ['() '()]
      [(cons datum rest)
       (define-values (from to) (extent offset datum))
       (define source (if from (substring text (if (is-command? from) (sub1 from) from) to) ""))
       (cond
         [(string-prefix? source "#:") (loop rest (short source))]
         [(string-prefix? source "\"")
          (cons (argument keyword 'string (value (substring source 1 (max 1 (sub1 (string-length source)))))) (loop rest #f))]
         [else (cons (argument keyword 'code (value source)) (loop rest #f))])])))

(define/contract (value source)
  (-> string? (or/c string? long?))
  (if (<= (string-length source) max-value)
      (short source)
      (long (short (substring source 0 max-value)) (sha1-bytes (string->bytes/utf-8 source)))))

;; Most names and values are written again and again. This keeps one of each.
(define/contract (short text)
  (-> string? string?)
  (datum-intern-literal text))

;; Those given to ◊(define-meta template "a.html") or ◊define-meta[template]{a.html}, or a
;; list of them for poly targets
(define/contract (templates-in path text command-char)
  (-> string? string? char? (listof string?))
  (define names
    (for*/list ([found (regexp-match-positions* #rx"define-meta" text)] ; much faster than looking for all of it
                [after (in-value (cdr found))]
                [before (in-value (substring text (max 0 (- (car found) 2)) (car found)))]
                [given (in-value
                        (cond
                          [(string-suffix? before (string command-char))
                           (regexp-match #px"^\\[\\s*template\\s*\\]\\{([^{}]*)\\}" text after)]
                          [(string=? before (string command-char #\())
                           (regexp-match #px"^\\s+template\\s((?:[^()\"]|\"[^\"\n]*\"|\\([^()]*\\))*)\\)" text after)]
                          [else #f]))]
                #:when given
                [name (if (string-suffix? before "(")
                          (regexp-match* #rx"\"([^\"\n]+)\"" (second given) #:match-select second)
                          (list (string-trim (second given))))])
      name))
  (for*/list ([name names] [file (in-value (resolve-path (parent-of path) name))] #:when file)
    (or (output-of file) file)))

;; ---------------------------------------------------------------- code

(define/contract (analyse-code path text command-char)
  (-> string? string? char? facts?)
  (define forms (forms-in text command-char))
  (define datums (map syntax->datum forms))
  (facts '()
         (filter-map (λ (form) (definition-of text form)) forms)
         (for*/list ([datum datums]
                     #:when (and (pair? datum) (eq? (car datum) 'require))
                     [name (flatten datum)]
                     #:when (and (string? name) (string-suffix? name ".rkt"))
                     [file (in-value (resolve-path (parent-of path) name))]
                     #:when file)
           file)
         '()
         (and (setup-file? path) (setup-in datums))))

;; What is written at the top of a module, up to the first mistake
(define/contract (forms-in text command-char)
  (-> string? char? (listof syntax?))
  (define in (port-of text))
  (define lang (cond [(regexp-try-match #px"^\\s*#lang[^\n]*" in) => (λ (m) (bytes->string/utf-8 (car m) #\?))] [else ""]))
  (define table
    (cond [(string-contains? lang "pollen/mode") (readtable-for command-char)]
          [(string-contains? lang "at-exp") (readtable-for #\@)]
          [else #f]))
  (reading-safely
   (parameterize ([current-readtable table])
     (let loop ()
       (define form (with-handlers ([exn:fail? (λ (_) eof)]) (read-syntax 'source in)))
       (if (eof-object? form) '() (cons form (loop)))))))

(define/contract (setup-in forms)
  (-> list? setup?)
  (define settings
    (for*/hasheq ([form forms]
                  #:when (match form [(list-rest (or 'module 'module* 'module+) 'setup _) #t] [_ #f])
                  [inner form]
                  #:when (match inner [(list 'define (? symbol?) _) #t] [_ #f]))
      (values (second inner) (third inner))))
  (define char (hash-ref settings 'command-char #f))
  (setup (if (char? char) char (setup-command-char default-setup))
         (match (hash-ref settings 'poly-targets #f)
           [(or (list 'quote (list (? symbol? targets) ...)) (list 'list (list 'quote (? symbol? targets)) ...))
            #:when (pair? targets)
            (map symbol->string targets)]
           [_ (setup-poly-targets default-setup)])))

;; #f if it does not define a function
(define/contract (definition-of text form)
  (-> string? syntax? (or/c definition? #f))
  (match (syntax-e form)
    [(list-rest (app syntax-e* (? symbol? (app symbol->string kind))) target more)
     #:when (regexp-match? #px"^define(?!-(?:syntax|values|meta|struct|runtime))" kind)
     (define-values (from to) (extent 0 form))
     (define tag? (string-prefix? kind "define-tag"))
     (define (found name params)
       (and (symbol? name)
            (definition (symbol->string name)
              (syntax-line (if (pair? (syntax-e* target)) (car (syntax-e target)) target))
              params (comment-above text from) (substring text from to) tag?)))
     (define any-text (list (param 'rest "elements" #t)))
     (match (syntax-e* target)
       [(cons name params)
        ;; Pollen's own form hands over attributes and elements, whatever was given
        (found (syntax-e* name) (if (string=? kind "define-tag-function") any-text (params-of params)))]
       [name
        (define value (match more [(cons (app syntax->datum* value) _) value] [_ #f]))
        (and (or (string-contains? kind "tag")
                 (match value
                   [(cons (or 'lambda 'λ 'curry) _) #t]
                   [_ (regexp-match? #rx"tag-function" (format "~s" value))]))
             (found name any-text))])]
    [_ #f]))

(define/contract (syntax-e* v) (-> any/c any/c) (if (syntax? v) (syntax-e v) v))
(define/contract (syntax->datum* v) (-> any/c any/c) (if (syntax? v) (syntax->datum v) v))

(define/contract (params-of items [keyword #f])
  (->* (any/c) ((or/c string? #f)) (listof param?))
  (match (syntax-e* items)
    ['() '()]
    [(? symbol? rest) (list (param 'rest (symbol->string rest) #t))]
    [(cons (app syntax-e* first) rest)
     (cond
       [(keyword? first) (params-of rest (string-append "#:" (keyword->string first)))]
       [else
        (define name (if (pair? first) (syntax-e* (car first)) first))
        (cons (param (if keyword 'keyword 'positional) (or keyword (format "~a" name)) (pair? first))
              (params-of rest))])]
    [_ '()]))

(define/contract (comment-above text position)
  (-> string? exact-nonnegative-integer? (or/c string? #f))
  (define lines (drop-right (string-split (substring text 0 position) "\n" #:trim? #f) 1))
  (define comments
    (for*/list ([line (in-list (reverse lines))]
                [words (in-value (regexp-match #px"^\\s*;+\\s*(.*)$" line))]
                #:break (not words))
      (second words)))
  (define note (string-trim (string-join (reverse comments) " ")))
  (and (non-empty-string? note) note))

(module+ test
  (require rackunit)

  (define (summary content [path "a.html.pm"] [char #\◊])
    (for/list ([one (facts-uses (analyse path content char))])
      (cons (use-source one)
            (for/list ([a (use-arguments one)]) (list (argument-keyword a) (argument-kind a) (argument-source a))))))

  (test-case
   "commands and what they are given"
   (check-equal? (summary "#lang pollen\nHi ◊em{all}, ◊x ◊link[\"a b\" #:class \"c\" (f 1)]{see ◊em{it}}")
                 '(("◊em{all}" (#f body "all"))
                   ("◊link[\"a b\" #:class \"c\" (f 1)]{see ◊em{it}}"
                    (#f string "a b") ("#:class" string "c") (#f code "(f 1)") (#f body "see ◊em{it}"))
                   ("◊em{it}" (#f body "it"))))
   (check-equal? (summary "◊a[◊x \"y\"]") '(("◊a[◊x \"y\"]" (#f code "◊x") (#f string "y"))))
   (check-equal? (summary "◊(define a 1)◊(f ◊b{x}) ◊;{◊no{x}} ◊br[]") '(("◊b{x}" (#f body "x")) ("◊br[]")))
   (check-equal? (summary "◊code|{a {b}|") '(("◊code|{a {b}|" (#f body "a {b"))))
   (check-equal? (summary "◊code|{a {b}}|") '(("◊code|{a {b}}|" (#f body "a {b}"))))
   (check-equal? (summary "◊a[]{\r\nx}") '(("◊a[]{\nx}" (#f body "\nx"))))
   (check-equal? (summary "∆em{x} ◊em{y}" "a.html.pm" #\∆) '(("∆em{x}" (#f body "x")))))

  (test-case
   "a mistake hides one command only"
   (check-equal? (map car (summary "◊a{1} ◊b{ ◊c{2} ◊d[)] ◊; it's \"\n◊e{3}")) '("◊a{1}" "◊c{2}" "◊e{3}")))

  (test-case
   "the line of each command, also after a mistake"
   (define (lines text) (map (λ (one) (list (use-name one) (use-line one))) (facts-uses (analyse "a.html.pm" text #\◊))))
   (check-equal? (lines "#lang pollen\n◊a{x\n◊b{y}}\r\n\r\n◊c{} ◊d{}") '(("a" 2) ("b" 3) ("c" 5) ("d" 5)))
   (check-equal? (lines "◊a{\n1}\n◊; it's\n◊b{ ◊c{2\n}\n◊d[)]\n◊e{\n◊f{}}") '(("a" 1) ("c" 4) ("e" 7) ("f" 8))))

  (test-case
   "long bodies are cut out"
   (define long-text (make-string 3000 #\x))
   (define (body-of text) (third (last (car (summary (string-append "◊note{" text "}"))))))
   (match-define (list (list source _ (list _ _ body))) (summary (string-append "◊note[1]{" long-text "}")))
   (check-equal? source "◊note[1]{…}")
   (check-equal? (long-start body) (make-string 200 #\x))
   (check-equal? body (body-of long-text))
   (check-not-equal? body (body-of (string-append long-text "y"))))

  (test-case
   "what a source is written in"
   (check-equal? (summary "#lang racket\n(define x \"◊em{x}\")" "feed.xml.pp") '())
   (check-equal? (length (summary "#lang pollen/pre\n◊em{x}" "feed.xml.pp")) 1)
   (check-equal? (length (summary "<p>◊em{x}</p>" "template.html.p")) 1))

  (test-case
   "templates named in metas"
   (define (templates text) (facts-templates (analyse "dir/a.poly.pm" text #\◊)))
   (check-equal? (templates "◊(define-meta template \"fancy.html.p\")") '("dir/fancy.html"))
   (check-equal? (templates "◊define-meta[template]{../b.html}") '("b.html"))
   (check-equal? (templates "◊(define-meta template '(\"b.html\" \"b.pdf\"))") '("dir/b.html" "dir/b.pdf"))
   (check-equal? (templates "◊(define-meta title \"b.html\") ◊(define-meta template \"../../b.html\")") '()))

  (define (definitions text) (facts-definitions (analyse "pollen.rkt" (string-append "#lang racket/base\n" text) #\◊)))

  (test-case
   "tag functions"
   (match-define (list link title big em)
     (definitions "(define x 1)\n;; Links to\n;; a page\n(define (link url #:class [class #f] #:id id . text) `(a))
(define-tag-function (title attributes elements) 1)
(define big (default-tag-function 'big))
(define em (λ text text))
(define-values (a b) (values 1 2)) (define-syntax-rule (m) 1)"))
   (check-equal? (list (definition-name link) (definition-line link) (definition-note link)) '("link" 5 "Links to a page"))
   (check-equal? (definition-params link)
                 (list (param 'positional "url" #f) (param 'keyword "#:class" #t) (param 'keyword "#:id" #f) (param 'rest "text" #t)))
   (check-equal? (definition-source big) "(define big (default-tag-function 'big))")
   (check-equal? (map definition-tag? (list link title big em)) '(#f #t #f #f))
   (check-equal? (map definition-note (list title big em)) '(#f #f #f)))

  (test-case
   "\"@\" is only a character in code, as in Pollen's tag for splicing"
   (check-equal? (map definition-name (definitions "(define (a . x) `(@ ,@x))\n(define (b . x) x)")) '("a" "b")))

  (test-case
   "code after a mistake is not read, and that before it is"
   (check-equal? (map definition-name (definitions "(define (a . x) 1)\n(define (b . x) ")) '("a")))

  (test-case
   "settings and requirements"
   (define (read text) (analyse "dir/pollen.rkt" text #\◊))
   (check-equal? (facts-setup (read "#lang racket/base")) default-setup)
   (check-equal? (facts-setup (read "#lang racket/base\n(module setup racket/base (provide (all-defined-out))
(define command-char #\\∆) (define poly-targets '(html pdf)))"))
                 (setup #\∆ '("html" "pdf")))
   (check-equal? (setup-poly-targets (facts-setup (read "(module+ setup (define poly-targets (list 'txt)))"))) '("txt"))
   (check-equal? (facts-requires (read "(require racket/list \"a.rkt\" (only-in \"../b.rkt\" x) \"../../c.rkt\")"))
                 '("dir/a.rkt" "b.rkt"))))
