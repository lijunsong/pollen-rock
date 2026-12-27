#lang racket/base

;; The tags of a whole project: where each is defined, and every way it was used.
;;
;; An index is immutable. A change to a few files makes a new one, which shares the
;; rest with the old one. So whoever reads an index never sees half of a change, and
;; the result must be the same as that of reading everything again: see the tests.

(require file/sha1
         json
         racket/contract
         racket/list
         racket/match
         racket/string
         "parallel.rkt"
         "paths.rkt"
         "source.rkt")

(provide index?
         empty-index
         index-update
         index-version
         index-setups
         code-version
         setup-for
         rendered?
         named-templates
         directories-with-sources
         page-like
         tag-summaries
         tag-details
         tag-uses
         only/c
         take/c
         tag-given
         tag-values)

;; `version`: of the contents. `home`: the directory of its pollen.rkt, or #f.
;; `serial`: a number that no other entry has had, so that equal numbers mean no change.
(struct/contract entry ([version string?] [home (or/c string? #f)] [char char?] [facts facts?] [serial exact-integer?]))

;; What is known about a name in the files of one home. `serial` is new after each change.
(struct/contract group ([count exact-nonnegative-integer?] [serial exact-integer?] [paths hash?]))

;; `files`: path -> entry. `groups`: (cons home name) -> group. `setups`: home -> setup.
;; `known`: what was worked out from the rest, to do that once. Its keys are the functions below.
(struct/contract index ([files hash?] [groups hash?] [setups hash?] [serial exact-integer?] [known hash?]))
(define empty-index (index (hash) (hash) (hash) 0 (make-hash)))

(define-syntax-rule (once an-index key body ...)
  (hash-ref! (index-known an-index) key (λ () body ...)))

;; ---------------------------------------------------------------- changes

;; The version of a file and its text, or two times #f if it is gone
(define read/c (-> string? (values (or/c string? #f) (or/c string? #f))))

;; The index after some files were changed, made or removed. It can also have files in
;; which there are no tags, for their versions. Several threads call `read` at once.
(define/contract (index-update old changed read)
  (-> index? (listof string?) read/c index?)
  (define serial (index-serial old))
  (define files (index-files old))
  (define groups (index-groups old))

  (define (count! home name path before after)
    (define key (cons home name))
    (define was (hash-ref groups key (λ () (group 0 0 (hash)))))
    (define total (+ (group-count was) (- after before)))
    (define paths (if (zero? after) (hash-remove (group-paths was) path) (hash-set (group-paths was) path #t)))
    (set! groups (if (zero? total) (hash-remove groups key) (hash-set groups key (group total serial paths)))))

  (define (replace! path new)
    (define was (hash-ref files path #f))
    (set! files (if new (hash-set files path new) (hash-remove files path)))
    (define before (uses-by-name was))
    (define after (uses-by-name new))
    (define moved? (not (and was new (equal? (entry-home was) (entry-home new)))))
    (for ([(name uses) (in-hash before)])
      (when (or moved? (not (hash-has-key? after name))) (count! (entry-home was) name path (length uses) 0)))
    (for ([(name uses) (in-hash after)])
      (define earlier (if moved? '() (hash-ref before name '())))
      (unless (same-uses? uses earlier) (count! (entry-home new) name path (length earlier) (length uses)))))

  ;; -> (list path home char version facts), without facts if they are still right. It
  ;; only reads, since several threads do this at once.
  (define ((look-at setups) path)
    (define was (hash-ref (index-files old) path #f))
    (define home (if (code? path) #f (home-in setups path)))
    (define char (char-in setups home))
    (define-values (version text) (read path))
    (define same? (and was version (equal? version (entry-version was)) (equal? home (entry-home was)) (eqv? char (entry-char was))))
    (list path home char version (and version (not same?) (analyse path text char))))

  (define (learn! path home char version facts)
    (cond
      [(not version) (when (hash-ref files path #f) (replace! path #f))]
      [facts
       (set! serial (add1 serial))
       (replace! path (entry version home char facts serial))]))

  (define (look-at-all! paths setups)
    (for ([found (map/parallel (look-at setups) (remove-duplicates paths))]) (apply learn! found)))

  ;; First the code, since it says how to read the rest
  (define (code? path) (string-suffix? path ".rkt"))
  (define-values (code others) (partition code? changed))
  (look-at-all! code (hash))
  (define setups
    (if (null? code)
        (index-setups old)
        (for/hash ([(path one) (in-hash files)] #:when (facts-setup (entry-facts one)))
          (values (parent-of path) (facts-setup (entry-facts one))))))
  (define moved
    (if (equal? setups (index-setups old))
        '()
        (for/list ([(path one) (in-hash (index-files old))]
                   #:unless (code? path)
                   #:unless (let ([home (home-in setups path)])
                              (and (equal? home (entry-home one)) (eqv? (char-in setups home) (entry-char one)))))
          path)))
  (look-at-all! (append others moved) setups)
  (define new (index files groups setups serial (make-hash)))
  (cond
    [(eq? files (index-files old)) old]
    [else
     ;; After most changes, the same files are there and name the same templates
     (define same-files?
       (for/and ([path (append changed moved)])
         (define-values (before after) (values (hash-ref (index-files old) path #f) (hash-ref files path #f)))
         (and before after (equal? (facts-templates (entry-facts before)) (facts-templates (entry-facts after))))))
     (when same-files?
       (for* ([key '(templates directories pages)] [found (in-value (hash-ref (index-known old) key #f))] #:when found)
         (hash-set! (index-known new) key found)))
     (define code-before (hash-ref (index-known old) 'code #f))
     (when (and (null? code) code-before) (hash-set! (index-known new) 'code code-before))
     new]))

(define/contract (uses-by-name one)
  (-> (or/c entry? #f) hash?)
  (if one (group-by-name (facts-uses (entry-facts one))) (hash)))

(define/contract (group-by-name uses)
  (-> list? hash?)
  (for/fold ([found (hash)]) ([one (in-list uses)])
    (hash-update found (use-name one) (λ (others) (cons one others)) '())))

;; Whether nothing but their lines differs. Those change with every line written above, which is
;; no news about a tag.
(define/contract (same-uses? some others)
  (-> (listof use?) (listof use?) boolean?)
  (and (= (length some) (length others))
       (for/and ([one (in-list some)] [other (in-list others)])
         (and (equal? (use-source one) (use-source other)) (equal? (use-arguments one) (use-arguments other))))))

(define/contract (index-version an-index path)
  (-> index? string? (or/c string? #f))
  (define found (hash-ref (index-files an-index) path #f))
  (and found (entry-version found)))

;; ---------------------------------------------------------------- settings

(define/contract (home-in setups path)
  (-> hash? string? (or/c string? #f))
  (findf (λ (directory) (hash-has-key? setups directory)) (ancestors path)))

(define/contract (char-in setups home)
  (-> hash? (or/c string? #f) char?)
  (setup-command-char (hash-ref setups home default-setup)))

;; The directory of the pollen.rkt that Pollen uses for a file, which need not exist
(define/contract (home-of an-index path)
  (-> index? string? (or/c string? #f))
  (home-in (index-setups an-index) path))

(define/contract (setup-for an-index path)
  (-> index? string? setup?)
  (hash-ref (index-setups an-index) (home-of an-index path) default-setup))

;; ---------------------------------------------------------------- files

(define/contract (named-templates an-index)
  (-> index? hash?)
  (once an-index 'templates
        (for*/hash ([one (in-hash-values (index-files an-index))] [name (facts-templates (entry-facts one))])
          (values name #t))))

;; Whether Pollen makes something of a file by itself. It uses templates only for others.
(define/contract (rendered? an-index path)
  (-> index? string? boolean?)
  (and (rendered-name? path) (not (hash-ref (named-templates an-index) (or (output-of path) path) #f))))

;; The directories with sources that are rendered in them, at any depth
(define/contract (directories-with-sources an-index)
  (-> index? hash?)
  (once an-index 'directories
        (for/fold ([found (hash)]) ([path (in-hash-keys (index-files an-index))]
                                    #:when (and (tagged? path) (rendered? an-index path)))
          (let loop ([directory (parent-of path)] [found found])
            (if (or (string=? directory "") (hash-has-key? found directory))
                found
                (loop (parent-of directory) (hash-set found directory #t)))))))

;; Another one after a change to any Racket file
(define/contract (code-version an-index)
  (-> index? string?)
  (once an-index 'code
        (define versions
          (for/list ([(path one) (in-hash (index-files an-index))] #:when (string-suffix? path ".rkt"))
            (string-append path " " (entry-version one))))
        (substring (sha1 (open-input-string (string-join (sort versions string<?) "\n"))) 0 16)))

;; A page that uses the same pollen.rkt as `path`: itself if it is one. Rather markup,
;; where any result of a tag works.
(define/contract (page-like an-index path)
  (-> index? string? (or/c string? #f))
  (cond
    [(page? path) path]
    [else
     (define pages (once an-index 'pages (sort (filter page? (hash-keys (index-files an-index))) string<?)))
     (define home (home-of an-index path))
     (define usable (filter (λ (page) (equal? (home-of an-index page) home)) pages))
     (or (findf (λ (page) (string-suffix? page ".pm")) usable) (and (pair? usable) (car usable)))]))

;; A file and all that it requires, the closest first
(define/contract (reachable an-index path)
  (-> index? string? (listof string?))
  (let loop ([found '()] [left (list path)])
    (cond
      [(null? left) (reverse found)]
      [(or (member (car left) found) (not (hash-has-key? (index-files an-index) (car left)))) (loop found (cdr left))]
      [else (loop (cons (car left) found)
                  (append (cdr left) (facts-requires (entry-facts (hash-ref (index-files an-index) (car left))))))])))

(define/contract (setup-path home)
  (-> string? string?)
  (join-path home "pollen.rkt"))

;; ---------------------------------------------------------------- tags

(struct/contract tag ([name string?] [path (or/c string? #f)] [definition (or/c definition? #f)]
                      [scopes (listof string?)] [groups (listof group?)] [serial exact-integer?]))

;; What each name means in the files of a home: name -> (cons path definition)
(define/contract (visible an-index home)
  (-> index? (or/c string? #f) hash?)
  (once an-index (list 'visible home)
        (for*/fold ([found (hash)])
                   ([path (if home (reachable an-index (setup-path home)) '())]
                    [one (facts-definitions (entry-facts (hash-ref (index-files an-index) path)))]
                    #:unless (hash-has-key? found (definition-name one)))
          (hash-set found (definition-name one) (cons path one)))))

;; Functions of Pollen and Racket that look like tags are not worth a place in the list
(define/contract (element-name? name)
  (-> string? boolean?)
  (and (regexp-match? #px"^[a-z][a-z0-9]*(?:-[a-z0-9]+)*$" name)
       (not (regexp-match? #px"^(?:define|define-meta|require|provide|select|select-.*|when|when-.*|if|let|for|for-.*|hash-.*|string-.*|apply|root|include.*)$" name))))

(define/contract (id-of name path)
  (-> string? (or/c string? #f) string?)
  (string-append (or path "") "#" name))

;; id -> tag
(define/contract (tags an-index)
  (-> index? hash?)
  (once an-index 'tags
        (define found (make-hash))
        (define (add! name meaning home one)
          (define path (and meaning (car meaning)))
          (define was (hash-ref found (id-of name path) #f))
          (hash-set! found (id-of name path)
                     (tag name path (and meaning (cdr meaning))
                          (let ([scopes (if was (tag-scopes was) '())])
                            (if (and path (not (member home scopes))) (cons home scopes) scopes))
                          (append (if one (list one) '()) (if was (tag-groups was) '()))
                          (max (if one (group-serial one) 0)
                               (cond [was (tag-serial was)]
                                     [path (entry-serial (hash-ref (index-files an-index) path))]
                                     [else 0])))))
        (for ([(key one) (in-hash (index-groups an-index))])
          (define meaning (hash-ref (visible an-index (car key)) (cdr key) #f))
          (when (or meaning (element-name? (cdr key))) (add! (cdr key) meaning (car key) one)))
        ;; Those that were not used, or not in this home. Helpers do not take text, so they are not listed.
        (for* ([home (in-hash-keys (index-setups an-index))]
               [(name meaning) (in-hash (visible an-index home))])
          (define one (cdr meaning))
          (define meant? (or (definition-tag? one) (ormap (λ (param) (eq? (param-kind param) 'rest)) (definition-params one))))
          (when (or (hash-has-key? found (id-of name (car meaning))) (and meant? (not (string=? name "root"))))
            (add! name meaning home #f)))
        found))

(define/contract (uses-count one)
  (-> tag? exact-nonnegative-integer?)
  (for/sum ([group (tag-groups one)]) (group-count group)))

;; id -> TagSummary in protocol/schema.json, for all tags. `serial->version` makes a
;; version of the details of a tag.
(define/contract (tag-summaries an-index serial->version)
  (-> index? (-> exact-integer? string?) hash?)
  (once an-index 'summaries
        (for/hash ([(id one) (in-hash (tags an-index))])
          (values id (hasheq 'name (tag-name one)
                             'path (or (tag-path one) (json-null))
                             'uses (uses-count one)
                             'scopes (sort (tag-scopes one) string<?)
                             'version (serial->version (tag-serial one)))))))

;; Each use of a tag, with the path of its file. By file, and there in the order of the text.
(define/contract (uses-of an-index id)
  (-> index? string? (listof (cons/c string? use?)))
  (define one (hash-ref (tags an-index) id #f))
  (once an-index (list 'uses id)
        (for*/list ([path (sort (append-map (λ (group) (hash-keys (group-paths group))) (if one (tag-groups one) '())) string<?)]
                    [use (facts-uses (entry-facts (hash-ref (index-files an-index) path)))]
                    #:when (string=? (use-name use) (tag-name one)))
          (cons path use))))

(define max-forms 50)
(define max-values 12)
(define max-taken 100)
(define max-first 3)

;; How many a client can ask for at once
(define take/c (integer-in 1 max-taken))
;; Which uses of a tag: those with a form, those that gave a value to an argument, or all
(define only/c (or/c (list/c 'form string?) (list/c 'value string? string?) #f))

;; TagDetails in protocol/schema.json, or #f if there is no such tag
(define/contract (tag-details an-index id)
  (-> index? string? (or/c jsexpr? #f))
  (define one (hash-ref (tags an-index) id #f))
  (and one
       (once an-index (list 'details id)
             (define uses (uses-of an-index id))
             (define definition (tag-definition one))
             (hasheq 'files (for/sum ([group (tag-groups one)]) (hash-count (group-paths group)))
                     'definition
                     (if definition
                         (hasheq 'line (definition-line definition)
                                 'note (or (definition-note definition) (json-null))
                                 'source (definition-source definition)
                                 'params (for/list ([param (definition-params definition)])
                                           (hasheq 'kind (symbol->string (param-kind param))
                                                   'name (param-name param)
                                                   'optional (param-optional? param))))
                         (json-null))
                     'forms (forms-of an-index id (positional-names (params-of one)))
                     'arguments (arguments-given one uses)))))

;; Uses that give the same arguments, whatever their values, are one form: its key -> its uses
(define/contract (uses-by-form an-index id)
  (-> index? string? hash?)
  (once an-index (list 'forms id)
        (for/fold ([forms (hash)]) ([found (in-list (reverse (uses-of an-index id)))])
          (hash-update forms (form-key (use-arguments (cdr found))) (λ (others) (cons found others)) '()))))

;; Form in protocol/schema.json. The most common first.
(define/contract (forms-of an-index id positional)
  (-> index? string? (listof string?) (listof jsexpr?))
  (define ordered (sort (hash->list (uses-by-form an-index id))
                        (λ (a b) (or (> (cadr a) (cadr b)) (and (= (cadr a) (cadr b)) (string<? (car a) (car b)))))
                        #:key (λ (form) (list (car form) (length (cdr form)))) #:cache-keys? #t))
  (for/list ([form (if (> (length ordered) max-forms) (take ordered max-forms) ordered)])
    (define same (cdr form))
    ;; One of average length
    (define by-length (sort same (λ (a b) (or (< (cadr a) (cadr b)) (and (= (cadr a) (cadr b)) (string<? (caddr a) (caddr b)))))
                            #:key (λ (one) (list (car one) (string-length (use-source (cdr one))) (string-append (use-source (cdr one)) (car one))))
                            #:cache-keys? #t))
    (define example (list-ref by-length (quotient (length by-length) 2)))
    (hasheq 'key (car form)
            'arguments (names-of (use-arguments (cdar same)) positional)
            'uses (length same)
            'source (use-source (cdr example))
            'first (first-few same))))

;; Uses of a tag: Use in protocol/schema.json. The first `take` of those after `skip` others.
(define/contract (tag-uses an-index id only skip take)
  (-> index? string? only/c exact-nonnegative-integer? take/c (listof jsexpr?))
  (define uses
    (match only
      [#f (uses-of an-index id)]
      [(list 'form form) (hash-ref (uses-by-form an-index id) form '())]
      [(list 'value name key)
       (define found (findf (λ (given) (string=? (first given) key)) (values-given an-index id name)))
       (if found (third found) '())]))
  (map use->jsexpr (next-few uses skip take)))

;; What a use of a tag gives to an argument. Nearly always one thing or nothing.
(define/contract (given-by use name positional)
  (-> use? string? (listof string?) (listof argument?))
  (define arguments (use-arguments use))
  (for/list ([argument (in-list arguments)] [its-name (in-list (names-of arguments positional))] #:when (string=? its-name name))
    argument))

;; Each value that an argument was given, also long ones: its key, its text or the start of that, and
;; its uses. The most common first. The same text is one value, whether it was given as a string, as
;; code or in braces.
(define/contract (values-given an-index id name)
  (-> index? string? string? (listof (list/c string? string? (listof (cons/c string? use?)))))
  (once an-index (list 'given id name)
        (let ([positional (positional-of an-index id)])
          (define given ; source -> uses
            (for*/fold ([given (hash)]) ([found (in-list (reverse (uses-of an-index id)))]
                                         [source (remove-duplicates (map argument-source (given-by (cdr found) name positional)))])
              (hash-update given source (λ (others) (cons found others)) '())))
          (sort (for/list ([(source uses) (in-hash given)])
                  (if (long? source)
                      (list (bytes->hex-string (long-digest source)) (long-start source) uses)
                      (list source source uses)))
                (λ (a b)
                  (define-values (more fewer) (values (length (third a)) (length (third b))))
                  (cond [(not (= more fewer)) (> more fewer)]
                        [(not (string=? (second a) (second b))) (string<? (second a) (second b))]
                        [else (use-before? (car (third a)) (car (third b)))]))))))

(define/contract (first-few uses)
  (-> (listof (cons/c string? use?)) (listof jsexpr?))
  (map use->jsexpr (next-few uses 0 max-first)))

(define/contract (next-few items skip take)
  (-> list? exact-nonnegative-integer? take/c list?)
  (for/list ([one (in-list (list-tail items (min skip (length items))))] [_ (in-range take)]) one))

(define/contract (use->jsexpr found)
  (-> (cons/c string? use?) jsexpr?)
  (hasheq 'path (car found) 'line (use-line (cdr found)) 'source (use-source (cdr found))))

;; Names, and how many without one. Whether those are strings or code is not a different way to call
;; a function; braces are, since that is how a tag is given text. `formKeyOf` in core/args.ts does the same.
(define/contract (form-key arguments)
  (-> (listof argument?) string?)
  (define-values (named others) (partition argument-keyword arguments))
  (string-join (append (sort (map argument-keyword named) string<?)
                       (map (λ (one) (if (eq? (argument-kind one) 'body) "body" "argument")) others))
               " "))

;; The names of arguments, as far as the definition tells. `namesOf` in core/args.ts does the same.
(define/contract (names-of arguments positional)
  (-> (listof argument?) (listof string?) (listof string?))
  (let loop ([arguments arguments] [names positional] [n 1])
    (cond
      [(null? arguments) '()]
      [(argument-keyword (car arguments)) => (λ (keyword) (cons keyword (loop (cdr arguments) names n)))]
      [else
       (cons (cond [(pair? names) (car names)]
                   [(eq? (argument-kind (car arguments)) 'body) "text"]
                   [else (format "argument ~a" n)])
             (loop (cdr arguments) (if (pair? names) (cdr names) '()) (add1 n)))])))

(define/contract (params-of one)
  (-> tag? (listof param?))
  (if (tag-definition one) (definition-params (tag-definition one)) '()))

;; None if there is no such tag
(define/contract (positional-of an-index id)
  (-> index? string? (listof string?))
  (define one (hash-ref (tags an-index) id #f))
  (if one (positional-names (params-of one)) '()))

(define/contract (positional-names params)
  (-> (listof param?) (listof string?))
  (for/list ([param params] #:when (eq? (param-kind param) 'positional)) (param-name param)))

;; Every argument that a tag can take or has taken, and the values that it was given
(define/contract (arguments-given one uses)
  (-> tag? (listof (cons/c string? use?)) (listof jsexpr?))
  (define params (params-of one))
  (define positional (positional-names params))
  (define values-of (make-hash)) ; name -> value -> how often
  (define times (make-hash)) ; name -> in how many uses
  (define order (for/list ([param params] #:unless (eq? (param-kind param) 'rest)) (param-name param)))
  (define others '())
  (for ([use (in-list uses)])
    (define arguments (use-arguments (cdr use)))
    (define names (names-of arguments positional))
    (for ([name (in-list names)] [argument (in-list arguments)])
      (unless (or (hash-has-key? values-of name) (member name order)) (set! others (cons name others)))
      (define given (hash-ref! values-of name make-hash))
      (hash-update! given (cons (argument-source argument) (argument-kind argument)) add1 0))
    (for ([name (in-list (remove-duplicates names))]) (hash-update! times name add1 0)))
  (for/list ([name (append order (sort others string<?))])
    (define given (hash-ref values-of name hash))
    (define param (findf (λ (param) (string=? (param-name param) name)) params))
    (hasheq 'name name
            'optional (if param (param-optional? param) (< (hash-ref times name 0) (length uses)))
            'uses (hash-ref times name 0)
            'distinct (length (remove-duplicates (map car (hash-keys given))))
            'values (most-given given ""))))

;; Those with `typed` in them, the most common first
(define/contract (most-given given typed)
  (-> hash? string? (listof jsexpr?))
  (define found
    (sort (for/list ([(value times) (in-hash given)]
                     #:when (and (string? (car value)) (string-contains? (car value) typed)))
            (cons times value))
          (λ (a b) (or (> (car a) (car b)) (and (= (car a) (car b)) (string<? (cadr a) (cadr b)))))))
  (for/list ([one (if (> (length found) max-values) (take found max-values) found)])
    (hasheq 'source (cadr one) 'kind (symbol->string (cddr one)) 'uses (car one))))

;; The values that an argument was given and that contain what was typed
(define/contract (tag-values an-index id name typed)
  (-> index? string? string? string? (listof jsexpr?))
  (define given ; kept, since each letter that is typed asks again
    (once an-index (list 'values id name)
          (let ([positional (positional-of an-index id)])
            (for*/fold ([given (hash)]) ([found (in-list (uses-of an-index id))] [argument (given-by (cdr found) name positional)])
              (hash-update given (cons (argument-source argument) (argument-kind argument)) add1 0)))))
  (most-given given typed))

;; GivenValue in protocol/schema.json. The first `take` after `skip` others.
(define/contract (tag-given an-index id name skip take)
  (-> index? string? string? exact-nonnegative-integer? take/c (listof jsexpr?))
  (for/list ([given (next-few (values-given an-index id name) skip take)])
    (match-define (list key source uses) given)
    (hasheq 'key key 'source source 'uses (length uses) 'first (first-few uses))))

;; Only to have an order when all else is the same
(define/contract (use-before? a b)
  (-> (cons/c string? use?) (cons/c string? use?) boolean?)
  (define (key found) (format "~a ~a ~a" (car found) (use-line (cdr found)) (use-source (cdr found))))
  (string<? (key a) (key b)))

(module+ test
  (require rackunit)

  ;; A project in memory: path -> text
  (define ((reading files) path)
    (define text (hash-ref files path #f))
    (values text text))
  (define (index-all files) (index-update empty-index (hash-keys files) (reading files)))
  (define (version n) (number->string n))
  ;; All that can be asked, without the numbers that differ
  (define (answers an-index)
    (define summaries (tag-summaries an-index version))
    (list (for/hash ([(id summary) summaries]) (values id (hash-remove summary 'version)))
          (for/hash ([id (hash-keys summaries)]) (values id (tag-details an-index id)))
          (for/hash ([id (hash-keys summaries)]) (values id (tag-uses an-index id '(form "body") 0 20)))
          (for/hash ([id (hash-keys summaries)]) (values id (tag-given an-index id "text" 0 20)))
          (index-setups an-index)
          (named-templates an-index)
          (code-version an-index)
          (directories-with-sources an-index)))
  (define (summary an-index id)
    (define found (hash-ref (tag-summaries an-index version) id #f))
    (and found (list (hash-ref found 'uses) (hash-ref found 'scopes))))

  (define code "#lang racket/base\n(require \"more.rkt\")\n(define (link url #:class [c #f] . text) 1)\n(define (helper x) x)\n(define (root . x) x)")
  (define site
    (hash "pollen.rkt" code
          "more.rkt" "#lang racket/base\n(define (link . x) 2)\n;; Rare\n(define (unused . x) 1)"
          "a.html.pm" "#lang pollen\n◊link[\"u\" #:class \"c\"]{one} ◊link[\"v\"]{two two} ◊em{x} ◊helper[1] ◊define-thing[2]"
          "part/pollen.rkt" "#lang racket/base\n(module setup racket/base (define command-char #\\∆))\n(define (note . x) 1)"
          "part/b.html.pm" "#lang pollen\n∆note{x} ∆em{y} ◊em{z}"
          "part/deep/c.css.pp" "#lang pollen\n∆em{y}"
          "other/plain.html.pmd" "#lang pollen\n◊(define-meta template \"mine.html\")◊link[\"u\"]{one}"
          "other/mine.html.p" "◊em{x}"))
  (define all (index-all site))

  (test-case
   "what the names mean"
   (check-equal? (summary all "pollen.rkt#link") '(3 ("")))
   (check-equal? (summary all "#em") '(4 ()))
   (check-equal? (summary all "part/pollen.rkt#note") '(1 ("part")))
   (check-equal? (summary all "more.rkt#unused") '(0 ("")))
   (check-equal? (summary all "pollen.rkt#helper") '(1 ("")))
   (check-false (summary all "more.rkt#link") "hidden by the one in pollen.rkt")
   (check-false (summary all "pollen.rkt#root")))

  (test-case
   "details of a tag"
   (define link (tag-details all "pollen.rkt#link"))
   (check-equal? (hash-ref link 'files) 2)
   (check-equal? (hash-ref (hash-ref link 'definition) 'line) 3)
   (check-equal? (map (λ (form) (list (hash-ref form 'key) (hash-ref form 'uses) (hash-ref form 'source))) (hash-ref link 'forms))
                 '(("argument body" 2 "◊link[\"v\"]{two two}") ("#:class argument body" 1 "◊link[\"u\" #:class \"c\"]{one}")))
   (check-equal? (for/list ([form (hash-ref link 'forms)]) (list (hash-ref form 'arguments) (map (λ (use) (hash-ref use 'path)) (hash-ref form 'first))))
                 '((("url" "text") ("a.html.pm" "other/plain.html.pmd")) (("url" "#:class" "text") ("a.html.pm"))))
   (check-equal? (for/list ([a (hash-ref link 'arguments)])
                   (list (hash-ref a 'name) (hash-ref a 'optional) (hash-ref a 'uses) (hash-ref a 'distinct) (hash-ref (car (hash-ref a 'values)) 'source)))
                 '(("url" #f 3 2 "u") ("#:class" #t 1 1 "c") ("text" #t 3 2 "one")))
   (check-false (tag-details all "#nothing")))

  (test-case
   "a form is which arguments are given, not how each is written"
   (define (forms-in text)
     (define found (index-all (hash "pollen.rkt" "#lang racket/base\n(define (link url . text) 1)" "a.html.pm" (string-append "#lang pollen\n" text))))
     (map (λ (form) (list (hash-ref form 'key) (hash-ref form 'uses))) (hash-ref (tag-details found "pollen.rkt#link") 'forms)))
   (check-equal? (forms-in "◊link[\"u\"]{a} ◊link[home]{b} ◊link[◊home]{c} ◊link[42]{d}") '(("argument body" 4)))
   (check-equal? (forms-in "◊link[\"u\"]{a} ◊link[\"u\" \"v\"]{b} ◊link[\"u\"] ◊link{c}")
                 '(("argument" 1) ("argument argument body" 1) ("argument body" 1) ("body" 1)))
   (check-equal? (forms-in "◊link[#:class \"c\" #:id x]{a} ◊link[#:id \"x\" #:class c]{b}") '(("#:class #:id body" 2))))

  (test-case
   "the uses of a tag, by file and line, a part at a time"
   (define (places uses) (map (λ (use) (list (hash-ref use 'path) (hash-ref use 'line) (hash-ref use 'source))) uses))
   (define with-url '(form "argument body"))
   (check-equal? (places (tag-uses all "pollen.rkt#link" #f 0 20))
                 '(("a.html.pm" 2 "◊link[\"u\" #:class \"c\"]{one}")
                   ("a.html.pm" 2 "◊link[\"v\"]{two two}")
                   ("other/plain.html.pmd" 2 "◊link[\"u\"]{one}")))
   (check-equal? (places (tag-uses all "pollen.rkt#link" '(value "url" "u") 0 20))
                 '(("a.html.pm" 2 "◊link[\"u\" #:class \"c\"]{one}") ("other/plain.html.pmd" 2 "◊link[\"u\"]{one}")))
   (check-equal? (tag-uses all "pollen.rkt#link" '(value "text" "u") 0 20) '())
   (check-equal? (places (tag-uses all "pollen.rkt#link" with-url 0 20))
                 '(("a.html.pm" 2 "◊link[\"v\"]{two two}") ("other/plain.html.pmd" 2 "◊link[\"u\"]{one}")))
   (check-equal? (places (tag-uses all "pollen.rkt#link" with-url 1 20)) '(("other/plain.html.pmd" 2 "◊link[\"u\"]{one}")))
   (check-equal? (tag-uses all "pollen.rkt#link" with-url 9 20) '())
   (check-equal? (tag-uses all "pollen.rkt#link" '(form "argument") 0 20) '())
   (check-equal? (tag-uses all "#nothing" #f 0 20) '())
   (define many (index-all (hash "a.html.pm" (string-append* "#lang pollen\n" (for/list ([n 50]) (format "◊em{~a}\n" n))))))
   (define parts (for/list ([skip '(0 20 40 60)]) (tag-uses many "#em" '(form "body") skip 20)))
   (check-equal? (map length parts) '(20 20 10 0))
   (check-equal? (map (λ (use) (hash-ref use 'line)) (append* parts)) (range 2 52)))

  (test-case
   "values that contain what was typed"
   (define (sources typed) (map (λ (value) (hash-ref value 'source)) (tag-values all "pollen.rkt#link" "url" typed)))
   (check-equal? (sources "") '("u" "v"))
   (check-equal? (sources "v") '("v"))
   (check-equal? (tag-values all "#nothing" "url" "") '()))

  (test-case
   "every value of an argument, a part at a time"
   (define (given an-index id name [skip 0])
     (for/list ([value (tag-given an-index id name skip 20)])
       (list (hash-ref value 'source) (hash-ref value 'uses) (map (λ (use) (list (hash-ref use 'path) (hash-ref use 'line))) (hash-ref value 'first)))))
   (check-equal? (given all "pollen.rkt#link" "url") '(("u" 2 (("a.html.pm" 2) ("other/plain.html.pmd" 2))) ("v" 1 (("a.html.pm" 2)))))
   (check-equal? (given all "pollen.rkt#link" "url" 1) '(("v" 1 (("a.html.pm" 2)))))
   (check-equal? (given all "pollen.rkt#link" "url" 2) '())
   (check-equal? (given all "pollen.rkt#link" "no such") '())
   (check-equal? (given all "#nothing" "url") '())
   ;; Two that differ only after what is kept of them
   (define start (make-string 200 #\x))
   (define many
     (index-all (hash "a.html.pm" (string-append* "#lang pollen\n◊em{" start "1}\n◊em{" start "2}\n" (for/list ([n 30]) (format "◊em{~a}\n" n))))))
   (define listed (append* (for/list ([skip '(0 20)]) (given many "#em" "text" skip))))
   (check-equal? (length listed) 32)
   (check-equal? (length listed) (hash-ref (car (hash-ref (tag-details many "#em") 'arguments)) 'distinct))
   (check-equal? (take-right listed 2) (list (list start 1 '(("a.html.pm" 2))) (list start 1 '(("a.html.pm" 3)))))
   (check-equal? (tag-values many "#em" "text" "x") '() "one cannot choose what is not all there")
   (define alike (tag-given many "#em" "text" 30 20))
   (check-equal? (for/list ([value alike]) (map (λ (use) (hash-ref use 'line)) (tag-uses many "#em" (list 'value "text" (hash-ref value 'key)) 0 20)))
                 '((2) (3)))
   ;; Of a common one only the first uses are sent, and how it is written makes no difference
   (define common
     (index-all (hash "a.html.pm" (string-append* "#lang pollen\n◊em[\"x\"]\n◊em[x]\n" (for/list ([n 30]) "◊em{x}\n")))))
   (check-equal? (given common "#em" "argument 1") '(("x" 2 (("a.html.pm" 2) ("a.html.pm" 3)))))
   (check-equal? (given common "#em" "text") '(("x" 30 (("a.html.pm" 4) ("a.html.pm" 5) ("a.html.pm" 6)))))
   (check-equal? (length (tag-uses common "#em" '(value "text" "x") 0 100)) 30))

  (test-case
   "files"
   (check-true (rendered? all "a.html.pm"))
   (check-false (rendered? all "other/mine.html.p") "named in a meta")
   (check-equal? (sort (hash-keys (directories-with-sources all)) string<?) '("other" "part" "part/deep"))
   (check-equal? (page-like all "a.html.pm") "a.html.pm")
   (check-equal? (page-like all "pollen.rkt") "a.html.pm")
   (check-equal? (page-like all "part/deep/c.css.pp") "part/b.html.pm"))

  (test-case
   "nothing is new when nothing has changed"
   (check-eq? (index-update all (hash-keys site) (reading site)) all))

  (test-case
   "many files are read by several threads, with the same result"
   (define many
     (for*/hash ([n 40] [(path text) site] #:unless (string=? path "more.rkt"))
       (values (if (string-suffix? path ".rkt") path (format "~a/~a" n path)) (string-append text (format " ◊em{~a} ◊link[\"~a\"]{" n (modulo n 7)) (if (even? n) "}" "")))))
   (define one-by-one (for/fold ([an-index empty-index]) ([path (hash-keys many)]) (index-update an-index (list path) (reading many))))
   (for ([_ 20]) (check-equal? (answers (index-all many)) (answers one-by-one))))

  (test-case
   "the version of a tag changes with it, and only then"
   (define (versions an-index)
     (for/hash ([(id summary) (tag-summaries an-index version)]) (values id (hash-ref summary 'version))))
   (define (changed-by path text)
     (define new (index-update all (list path) (reading (hash-set site path text))))
     (sort (for/list ([(id version) (versions new)] #:unless (equal? version (hash-ref (versions all) id #f))) id) string<?))
   (check-equal? (changed-by "a.html.pm" (string-append (hash-ref site "a.html.pm") " words")) '())
   (check-equal? (changed-by "a.html.pm" (string-replace (hash-ref site "a.html.pm") "pollen\n" "pollen\n\nwords\n")) '())
   (check-equal? (changed-by "a.html.pm" (string-append (hash-ref site "a.html.pm") " ◊em{2}")) '("#em"))
   (check-equal? (changed-by "more.rkt" "#lang racket/base\n(define (unused a . x) 1)") '("more.rkt#unused")))

  (test-case
   "following changes gives the same as reading everything again"
   (define texts
     (append (hash-values site)
             (list "#lang pollen\n◊link{broken ◊em{fine}" "" "#lang racket/base\n(define (em . x) 1)"
                   "#lang racket/base\n(require \"../more.rkt\")\n(module setup racket/base (define command-char #\\@) (define poly-targets '(a b)))")))
   (define paths (append (hash-keys site) '("other/pollen.rkt" "part/deep/pollen.rkt" "part/new.html.pm" "part/deep/more.rkt")))
   (define (pick from) (list-ref from (random (length from))))
   (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
     (random-seed 7)
     (for/fold ([files site] [an-index all] #:result (void)) ([round 400])
       (define-values (after changed)
         (for/fold ([after files] [changed '()]) ([_ (add1 (random 3))])
           (define path (pick paths))
           (values (if (zero? (random 3)) (hash-remove after path) (hash-set after path (pick texts))) (cons path changed))))
       (define followed (index-update an-index changed (reading after)))
       (check-equal? (answers followed) (answers (index-all after)) (format "round ~a" round))
       (values after followed)))))
