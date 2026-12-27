;;; (quietbook scheme-syntax) — tokenizer, scope-aware undefined-symbol diagnostics,
;;; calm palette color mapping, and drawing helpers shared by Scheme Studio and Blocks.
(define-library (quietbook scheme-syntax)
  (export scheme-tokenize-lines
          scheme-undefined-spans
          scheme-defined-functions
          scheme-syntax-color
          scheme-draw-highlighted-line
          scheme-draw-squiggly
          (rename builtin-aliases scheme-builtin-aliases))
  (import (scheme base)
          (scheme char)
          (summa fuzzy)
          (quietbook function-catalog)
          (quietbook komodo)
          (quietbook theme))
  (begin
    ;; ── Word tables ──────────────────────────────────────────────────────────

    (define keyword-names
      '("define" "define-syntax" "define-record-type" "lambda" "let" "let*"
        "letrec" "letrec*" "if" "cond" "else" "case" "when" "unless" "begin"
        "do" "set!" "and" "or" "quote" "quasiquote" "unquote"
        "unquote-splicing" "syntax-rules" "import" "guard" "=>"))

    (define standard-names
      '("+" "-" "*" "/" "=" "<" ">" "<=" ">=" "abs" "modulo" "remainder"
        "quotient" "floor" "ceiling" "round" "truncate" "min" "max" "zero?"
        "positive?" "negative?" "even?" "odd?" "sqrt" "expt" "sin" "cos" "tan"
        "asin" "acos" "atan" "log" "exp" "number?" "integer?" "exact" "inexact"
        "exact-integer?" "not" "boolean?" "eq?" "eqv?" "equal?" "pair?" "null?"
        "list?" "cons" "car" "cdr" "caar" "cadr" "cdar" "cddr" "caddr"
        "cadddr" "list" "make-list" "length" "append" "reverse" "list-tail"
        "list-ref" "member" "memq" "memv" "assoc" "assq" "assv" "map"
        "for-each" "apply" "procedure?" "string?" "string" "make-string"
        "string-length" "string-ref" "string-set!" "string=?" "string<?"
        "string>?" "string<=?" "string>=?" "string-append" "string-copy"
        "string->list" "list->string" "string->number" "number->string"
        "string->symbol" "symbol->string" "symbol?" "symbol=?" "char?"
        "char=?" "char<?" "char>?" "char<=?" "char>=?" "char->integer"
        "integer->char" "char-upcase" "char-downcase" "char-alphabetic?"
        "char-numeric?" "char-whitespace?" "vector?" "vector" "make-vector"
        "vector-length" "vector-ref" "vector-set!" "vector->list"
        "list->vector" "vector-copy" "vector-append" "vector-for-each"
        "vector-map" "display" "write" "newline" "write-char" "write-string"
        "read" "open-input-string" "open-output-string" "get-output-string"
        "error" "values" "call-with-values" "eof-object?" "string-upcase"
        "string-downcase" "string-for-each" "string-map" "set-car!" "set-cdr!"
        "list-set!" "gcd" "lcm" "numerator" "denominator" "rational?" "real?"
        "finite?" "infinite?" "nan?" "square" "exact-integer-sqrt"
        "floor-quotient" "floor-remainder" "truncate-quotient"
        "truncate-remainder" "call/cc" "call-with-current-continuation"
        "dynamic-wind" "raise" "error-object?" "error-object-message"
        "read-char" "peek-char" "read-line" "eof-object"))

    ;; QuietBook's own functions: everything in the catalog that is not plain Scheme.
    (define builtin-entries
      (let loop ((entries function-catalog))
        (cond ((null? entries) '())
              ((let ((name (function-name (car entries)))) (or (member name keyword-names) (member name standard-names)))
               (loop (cdr entries)))
              (else (cons (car entries) (loop (cdr entries)))))))

    (define builtin-names (map function-name builtin-entries))

    ;; Their other names, as (alias . name).
    (define builtin-aliases
      (apply append
             (map (lambda (entry) (map (lambda (alias) (cons alias (function-name entry))) (function-aliases entry)))
                  builtin-entries)))

    (define (builtin? name) (or (member name builtin-names) (assoc name builtin-aliases)))

    ;; ── Tokenizer ────────────────────────────────────────────────────────────

    (define (delimiter? ch)
      (or (char-whitespace? ch)
          (memv ch '(#\( #\) #\[ #\] #\" #\; #\|))))

    (define (scan-until-delim line start n)
      (let loop ((j start))
        (if (and (< j n) (not (delimiter? (string-ref line j))))
            (loop (+ j 1))
            j)))

    ;; Returns (values end-index new-depth).
    (define (scan-block-comment line start n depth)
      (let loop ((j start) (d depth))
        (cond ((or (= d 0) (>= j n)) (values j d))
              ((and (< (+ j 1) n)
                    (char=? (string-ref line j) #\#)
                    (char=? (string-ref line (+ j 1)) #\|))
               (loop (+ j 2) (+ d 1)))
              ((and (< (+ j 1) n)
                    (char=? (string-ref line j) #\|)
                    (char=? (string-ref line (+ j 1)) #\#))
               (loop (+ j 2) (- d 1)))
              (else (loop (+ j 1) d)))))

    ;; Returns (values end-index still-in-string?).
    (define (scan-string line start n)
      (let loop ((j start))
        (cond ((>= j n) (values n #t))
              ((char=? (string-ref line j) #\\) (loop (min n (+ j 2))))
              ((char=? (string-ref line j) #\") (values (+ j 1) #f))
              (else (loop (+ j 1))))))

    ;; Returns index just past closing |, or #f if unclosed on this line.
    (define (scan-pipe-ident line start n)
      (let loop ((j start))
        (cond ((>= j n) #f)
              ((char=? (string-ref line j) #\\) (loop (min n (+ j 2))))
              ((char=? (string-ref line j) #\|) (+ j 1))
              (else (loop (+ j 1))))))

    (define (classify-atom word)
      (cond ((string=? word ".") 'other)
            ((string->number word) 'number)
            ((member word keyword-names) 'keyword)
            ((builtin? word) 'builtin)
            (else 'ident)))

    ;; Returns (values token-list new-block-depth new-in-string?).
    (define (tokenize-line line block-depth in-string?)
      (let ((n (string-length line)))
        (let loop ((i 0) (depth block-depth) (str? in-string?) (acc '()))
          (cond
           ((>= i n)
            (values (reverse acc) depth str?))
           ((> depth 0)
            (let-values (((j new-depth) (scan-block-comment line i n depth)))
              (loop j new-depth #f (cons (list i (- j i) 'comment) acc))))
           (str?
            (let-values (((j still-str?) (scan-string line i n)))
              (loop j 0 still-str? (cons (list i (- j i) 'string) acc))))
           (else
            (let ((ch (string-ref line i)))
              (cond
               ((char-whitespace? ch)
                (loop (+ i 1) 0 #f acc))
               ((char=? ch #\;)
                (values (reverse (cons (list i (- n i) 'comment) acc)) 0 #f))
               ((char=? ch #\")
                (let-values (((j still-str?) (scan-string line (+ i 1) n)))
                  (loop j 0 still-str? (cons (list i (- j i) 'string) acc))))
               ((memv ch '(#\( #\) #\[ #\]))
                (loop (+ i 1) 0 #f (cons (list i 1 'paren) acc)))
               ((or (char=? ch #\') (char=? ch #\`))
                (loop (+ i 1) 0 #f (cons (list i 1 'quote) acc)))
               ((char=? ch #\,)
                (if (and (< (+ i 1) n) (char=? (string-ref line (+ i 1)) #\@))
                    (loop (+ i 2) 0 #f (cons (list i 2 'quote) acc))
                    (loop (+ i 1) 0 #f (cons (list i 1 'quote) acc))))
               ((char=? ch #\#)
                (if (= (+ i 1) n)
                    (values (reverse (cons (list i 1 'other) acc)) 0 #f)
                    (let ((next (string-ref line (+ i 1))))
                      (cond
                       ((char=? next #\|)
                        (let-values (((j new-depth) (scan-block-comment line (+ i 2) n 1)))
                          (loop j new-depth #f (cons (list i (- j i) 'comment) acc))))
                       ((char=? next #\;)
                        (loop (+ i 2) 0 #f (cons (list i 2 'comment) acc)))
                       ((char=? next #\\)
                        (cond
                         ((>= (+ i 2) n)
                          (values (reverse (cons (list i 2 'char) acc)) 0 #f))
                         ((char-alphabetic? (string-ref line (+ i 2)))
                          (let ((j (scan-until-delim line (+ i 3) n)))
                            (loop j 0 #f (cons (list i (- j i) 'char) acc))))
                         (else
                          (loop (+ i 3) 0 #f (cons (list i 3 'char) acc)))))
                       (else
                        (let* ((j (scan-until-delim line (+ i 1) n))
                               (tok (string-copy line i j))
                               (low (string-downcase tok))
                               (kind (cond ((member low '("#t" "#f" "#true" "#false")) 'boolean)
                                           ((string->number tok) 'number)
                                           (else 'other))))
                          (loop j 0 #f (cons (list i (- j i) kind) acc))))))))
               ((char=? ch #\|)
                (let ((end (scan-pipe-ident line (+ i 1) n)))
                  (if end
                      (loop end 0 #f (cons (list i (- end i) 'ident) acc))
                      (loop (+ i 1) 0 #f (cons (list i 1 'other) acc)))))
               (else
                (let* ((j (scan-until-delim line (+ i 1) n))
                       (word (string-copy line i j)))
                  (loop j 0 #f (cons (list i (- j i) (classify-atom word)) acc)))))))))))

    (define (scheme-tokenize-lines lines)
      (let loop ((rest lines) (depth 0) (str? #f) (out '()))
        (if (null? rest)
            (reverse out)
            (let-values (((tokens new-depth new-str?) (tokenize-line (car rest) depth str?)))
              (loop (cdr rest) new-depth new-str? (cons tokens out))))))

    ;; ── Tolerant CST parser for diagnostics ──────────────────────────────────

    (define (tok-row t) (car t))
    (define (tok-col t) (cadr t))
    (define (tok-len t) (list-ref t 2))
    (define (tok-kind t) (list-ref t 3))
    (define (tok-text t) (list-ref t 4))

    (define (opener? t)
      (and (eq? (tok-kind t) 'paren)
           (let ((s (tok-text t))) (or (string=? s "(") (string=? s "[")))))

    (define (closer? t)
      (and (eq? (tok-kind t) 'paren)
           (let ((s (tok-text t))) (or (string=? s ")") (string=? s "]")))))

    (define (vector-prefix? t)
      (and (eq? (tok-kind t) 'other)
           (let ((s (tok-text t))) (or (string=? s "#") (string=? s "#u8")))))

    (define (quote-kind-of text)
      (cond ((string=? text "'") 'quote)
            ((string=? text "`") 'quasiquote)
            ((string=? text ",") 'unquote)
            ((string=? text ",@") 'unquote-splicing)
            (else #f)))

    (define (build-token-stream lines tokenized)
      (let row-loop ((ls lines) (ts tokenized) (row 0) (acc '()))
        (if (null? ls)
            (reverse acc)
            (let ((line (car ls)))
              (let tok-loop ((toks (car ts)) (acc acc))
                (if (null? toks)
                    (row-loop (cdr ls) (cdr ts) (+ row 1) acc)
                    (let* ((tok (car toks))
                           (col (car tok))
                           (len (cadr tok))
                           (kind (list-ref tok 2))
                           (text (string-copy line col (+ col len))))
                      (cond ((eq? kind 'comment)
                             (if (string=? text "#;")
                                 (tok-loop (cdr toks) (cons (list row col len 'datum-comment text) acc))
                                 (tok-loop (cdr toks) acc)))
                            (else
                             (tok-loop (cdr toks) (cons (list row col len kind text) acc)))))))))))

    ;; Returns (values elem-list rest-stream) after consuming matching closer if present.
    (define (parse-list stream)
      (let loop ((s stream) (elems '()))
        (cond ((null? s) (values (reverse elems) '()))
              ((closer? (car s)) (values (reverse elems) (cdr s)))
              (else
               (let-values (((node rest) (parse-one s)))
                 (if node
                     (loop rest (cons node elems))
                     (loop rest elems)))))))

    ;; Returns (values node-or-#f rest-stream). Never consumes a closing paren directly.
    (define (parse-one stream)
      (if (null? stream)
          (values #f '())
          (let ((t (car stream)))
            (cond
             ((closer? t)
              (values #f stream))
             ((eq? (tok-kind t) 'datum-comment)
              (let-values (((_ignored rest) (parse-one (cdr stream))))
                (values #f rest)))
             ((opener? t)
              (let-values (((elems rest) (parse-list (cdr stream))))
                (values (list 'list elems) rest)))
             ((and (vector-prefix? t) (pair? (cdr stream)) (opener? (cadr stream)))
              (let-values (((elems rest) (parse-list (cddr stream))))
                (values (list 'vector elems) rest)))
             ((eq? (tok-kind t) 'quote)
              (let ((qk (quote-kind-of (tok-text t))))
                (let child-loop ((s (cdr stream)))
                  (cond ((or (null? s) (closer? (car s)))
                         (values #f s))
                        (else
                         (let-values (((child rest) (parse-one s)))
                           (if child
                               (values (list 'quote-wrap qk child) rest)
                               (child-loop rest))))))))
             (else
              (values (list 'atom (tok-row t) (tok-col t) (tok-len t) (tok-kind t) (tok-text t))
                      (cdr stream)))))))

    (define (parse-all stream)
      (let loop ((s stream) (forms '()))
        (cond ((null? s) (reverse forms))
              ((closer? (car s)) (loop (cdr s) forms))
              (else
               (let-values (((node rest) (parse-one s)))
                 (if node
                     (loop rest (cons node forms))
                     (loop rest forms)))))))

    ;; ── Scope-aware undefined-symbol checker ─────────────────────────────────

    (define (atom-node? n) (and (pair? n) (eq? (car n) 'atom)))
    (define (atom-row n) (list-ref n 1))
    (define (atom-col n) (list-ref n 2))
    (define (atom-len n) (list-ref n 3))
    (define (atom-kind n) (list-ref n 4))
    (define (atom-text n) (list-ref n 5))

    (define (list-node? n) (and (pair? n) (eq? (car n) 'list)))
    (define (list-elems n) (cadr n))

    (define (vector-node? n) (and (pair? n) (eq? (car n) 'vector)))
    (define (quote-wrap? n) (and (pair? n) (eq? (car n) 'quote-wrap)))

    (define (name-atom? n)
      (and (atom-node? n)
           (memq (atom-kind n) '(ident keyword builtin))))

    (define (known-name? name env)
      (or (member name env)
          (builtin? name)
          (member name keyword-names)
          (member name standard-names)))

    ;; The closest known name, or #f. A name close to an alias gets the canonical name instead.
    (define (suggest-name name env)
      (let ((best (closest-name name env)))
        (cond ((and best (not (member best env)) (assoc best builtin-aliases)) => cdr)
              (else best))))

    (define (closest-name name env)
      (let ((nlen (string-length name)))
        (let group-loop ((groups (list env builtin-names (map car builtin-aliases) keyword-names standard-names))
                         (best-name #f)
                         (best-dist 3))
          (if (or (null? groups) (= best-dist 1))
              best-name
              (let cand-loop ((cands (car groups)) (bn best-name) (bd best-dist))
                (cond
                 ((or (null? cands) (= bd 1))
                  (group-loop (cdr groups) bn bd))
                 (else
                  (let ((cand (car cands)))
                    (if (<= (abs (- nlen (string-length cand))) 2)
                        (let ((d (fuzzy-damerau name cand)))
                          (if (and (> d 0) (< d bd))
                              (cand-loop (cdr cands) cand d)
                              (cand-loop (cdr cands) bn bd)))
                        (cand-loop (cdr cands) bn bd))))))))))

    (define (extract-formals node)
      (cond ((name-atom? node) (list (atom-text node)))
            ((list-node? node)
             (let loop ((elems (list-elems node)) (acc '()))
               (if (null? elems)
                   acc
                   (loop (cdr elems)
                         (if (name-atom? (car elems))
                             (cons (atom-text (car elems)) acc)
                             acc)))))
            (else '())))

    (define (define-target-name node)
      (cond ((name-atom? node) (atom-text node))
            ((and (list-node? node) (pair? (list-elems node)))
             (define-target-name (car (list-elems node))))
            (else #f)))

    (define (define-formals node)
      (if (and (list-node? node) (pair? (list-elems node)))
          (let ((head (car (list-elems node)))
                (params (cdr (list-elems node))))
            (append (extract-formals (list 'list params))
                    (if (list-node? head) (define-formals head) '())))
          '()))

    (define (collect-record-defs args)
      (if (null? args)
          '()
          (let* ((argc (length args))
                 (acc (if (name-atom? (car args)) (list (atom-text (car args))) '()))
                 (acc (if (and (>= argc 2)
                               (list-node? (cadr args))
                               (pair? (list-elems (cadr args)))
                               (name-atom? (car (list-elems (cadr args)))))
                          (cons (atom-text (car (list-elems (cadr args)))) acc)
                          acc))
                 (acc (if (and (>= argc 3) (name-atom? (list-ref args 2)))
                          (cons (atom-text (list-ref args 2)) acc)
                          acc)))
            (if (>= argc 3)
                (let loop ((fields (list-tail args 3)) (acc acc))
                  (if (null? fields)
                      acc
                      (let* ((f (car fields))
                             (elems (if (list-node? f) (list-elems f) '()))
                             (flen (length elems))
                             (acc (if (and (>= flen 2) (name-atom? (cadr elems)))
                                      (cons (atom-text (cadr elems)) acc)
                                      acc))
                             (acc (if (and (>= flen 3) (name-atom? (list-ref elems 2)))
                                      (cons (atom-text (list-ref elems 2)) acc)
                                      acc)))
                        (loop (cdr fields) acc))))
                acc))))

    (define (collect-defs forms)
      (let loop ((fs forms) (acc '()))
        (if (null? fs)
            acc
            (let ((f (car fs)))
              (if (and (list-node? f)
                       (pair? (list-elems f))
                       (name-atom? (car (list-elems f))))
                  (let ((head (atom-text (car (list-elems f))))
                        (args (cdr (list-elems f))))
                    (cond
                     ((and (string=? head "define") (pair? args))
                      (let ((name (define-target-name (car args))))
                        (loop (cdr fs) (if name (cons name acc) acc))))
                     ((and (string=? head "define-syntax") (pair? args) (name-atom? (car args)))
                      (loop (cdr fs) (cons (atom-text (car args)) acc)))
                     ((string=? head "define-record-type")
                      (loop (cdr fs) (append (collect-record-defs args) acc)))
                     ((and (string=? head "define-values") (pair? args))
                      (loop (cdr fs) (append (extract-formals (car args)) acc)))
                     ((string=? head "begin")
                      (loop (cdr fs) (append (collect-defs args) acc)))
                     (else
                      (loop (cdr fs) acc))))
                  (loop (cdr fs) acc))))))

    ;; The functions that the program in `lines` makes at its top level, as (name argument-name ...).
    (define (scheme-defined-functions lines)
      (define (names node)
        (cond ((name-atom? node) (list (atom-text node)))
              ((list-node? node) (apply append (map (lambda (n) (if (name-atom? n) (names n) '())) (list-elems node))))
              (else '())))
      (define (head-is? node name)
        (and (list-node? node) (pair? (list-elems node))
             (name-atom? (car (list-elems node))) (string=? name (atom-text (car (list-elems node))))))
      (define (made form)
        (let ((elems (if (head-is? form "define") (list-elems form) '())))
          (cond ((< (length elems) 3) #f)
                ((and (list-node? (cadr elems)) (pair? (list-elems (cadr elems))) (name-atom? (car (list-elems (cadr elems)))))
                 (names (cadr elems)))
                ((and (name-atom? (cadr elems)) (head-is? (list-ref elems 2) "lambda")
                      (pair? (cdr (list-elems (list-ref elems 2)))))
                 (cons (atom-text (cadr elems)) (names (cadr (list-elems (list-ref elems 2))))))
                (else #f))))
      ;; From the end, because the last definition of a name is the one that counts.
      (let loop ((forms (reverse (parse-all (build-token-stream lines (scheme-tokenize-lines lines))))) (found '()))
        (if (null? forms)
            found
            (let ((function (made (car forms))))
              (loop (cdr forms) (if (and function (not (assoc (car function) found))) (cons function found) found))))))

    (define (scheme-undefined-spans lines)
      (let* ((tokenized (scheme-tokenize-lines lines))
             (stream (build-token-stream lines tokenized))
             (top-forms (parse-all stream))
             (spans '()))

        (define (record-undef! node env)
          (let ((name (atom-text node)))
            (set! spans
                  (cons (list (atom-row node)
                              (atom-col node)
                              (atom-len node)
                              name
                              (suggest-name name env))
                        spans))))

        (define (walk-body forms env)
          (let ((body-env (append (collect-defs forms) env)))
            (for-each (lambda (f) (walk-expr f body-env)) forms)))

        (define (walk-quasiquote node env depth)
          (cond
           ((quote-wrap? node)
            (let ((qk (cadr node))
                  (child (list-ref node 2)))
              (cond ((eq? qk 'quasiquote)
                     (walk-quasiquote child env (+ depth 1)))
                    ((or (eq? qk 'unquote) (eq? qk 'unquote-splicing))
                     (if (= depth 1)
                         (walk-expr child env)
                         (walk-quasiquote child env (- depth 1))))
                    (else
                     (walk-quasiquote child env depth)))))
           ((list-node? node)
            (let ((elems (list-elems node)))
              (if (and (pair? elems) (name-atom? (car elems)))
                  (let ((head (atom-text (car elems)))
                        (args (cdr elems)))
                    (cond
                     ((string=? head "quasiquote")
                      (for-each (lambda (a) (walk-quasiquote a env (+ depth 1))) args))
                     ((or (string=? head "unquote") (string=? head "unquote-splicing"))
                      (if (= depth 1)
                          (for-each (lambda (a) (walk-expr a env)) args)
                          (for-each (lambda (a) (walk-quasiquote a env (- depth 1))) args)))
                     (else
                      (for-each (lambda (e) (walk-quasiquote e env depth)) elems))))
                  (for-each (lambda (e) (walk-quasiquote e env depth)) elems))))
           ((vector-node? node)
            (for-each (lambda (e) (walk-quasiquote e env depth)) (cadr node)))
           (else #f)))

        (define (walk-let-bindings bindings init-env)
          (let loop ((bs bindings) (vars '()))
            (if (null? bs)
                vars
                (let ((b (car bs)))
                  (if (and (list-node? b) (pair? (list-elems b)))
                      (let ((belems (list-elems b)))
                        (for-each (lambda (e) (walk-expr e init-env)) (cdr belems))
                        (loop (cdr bs)
                              (if (name-atom? (car belems))
                                  (cons (atom-text (car belems)) vars)
                                  vars)))
                      (loop (cdr bs) vars))))))

        (define (walk-expr node env)
          (cond
           ((atom-node? node)
            (when (and (eq? (atom-kind node) 'ident)
                       (not (known-name? (atom-text node) env)))
              (record-undef! node env)))
           ((vector-node? node) #f)
           ((quote-wrap? node)
            (let ((qk (cadr node))
                  (child (list-ref node 2)))
              (cond ((eq? qk 'quote) #f)
                    ((eq? qk 'quasiquote) (walk-quasiquote child env 1))
                    (else (walk-expr child env)))))
           ((list-node? node)
            (let ((elems (list-elems node)))
              (when (pair? elems)
                (let ((head (car elems))
                      (args (cdr elems)))
                  (if (name-atom? head)
                      (let ((name (atom-text head)))
                        (cond
                         ((or (string=? name "quote")
                              (string=? name "define-syntax")
                              (string=? name "syntax-rules")
                              (string=? name "define-record-type")
                              (string=? name "import"))
                          #f)
                         ((string=? name "quasiquote")
                          (for-each (lambda (a) (walk-quasiquote a env 1)) args))
                         ((string=? name "define")
                          (when (pair? args)
                            (if (list-node? (car args))
                                (walk-body (cdr args) (append (define-formals (car args)) env))
                                (for-each (lambda (e) (walk-expr e env)) (cdr args)))))
                         ((string=? name "define-values")
                          (when (pair? args)
                            (for-each (lambda (e) (walk-expr e env)) (cdr args))))
                         ((string=? name "lambda")
                          (when (pair? args)
                            (walk-body (cdr args) (append (extract-formals (car args)) env))))
                         ((string=? name "let")
                          (cond
                           ((and (pair? args)
                                 (name-atom? (car args))
                                 (pair? (cdr args))
                                 (list-node? (cadr args)))
                            (let* ((loop-name (atom-text (car args)))
                                   (vars (walk-let-bindings (list-elems (cadr args)) env)))
                              (walk-body (cddr args) (cons loop-name (append vars env)))))
                           ((and (pair? args) (list-node? (car args)))
                            (let ((vars (walk-let-bindings (list-elems (car args)) env)))
                              (walk-body (cdr args) (append vars env))))
                           (else
                            (for-each (lambda (a) (walk-expr a env)) args))))
                         ((string=? name "let*")
                          (if (and (pair? args) (list-node? (car args)))
                              (let loop ((bs (list-elems (car args))) (cur-env env))
                                (if (null? bs)
                                    (walk-body (cdr args) cur-env)
                                    (let ((b (car bs)))
                                      (if (and (list-node? b) (pair? (list-elems b)))
                                          (let ((belems (list-elems b)))
                                            (for-each (lambda (e) (walk-expr e cur-env)) (cdr belems))
                                            (loop (cdr bs)
                                                  (if (name-atom? (car belems))
                                                      (cons (atom-text (car belems)) cur-env)
                                                      cur-env)))
                                          (loop (cdr bs) cur-env)))))
                              (for-each (lambda (a) (walk-expr a env)) args)))
                         ((or (string=? name "letrec") (string=? name "letrec*"))
                          (if (and (pair? args) (list-node? (car args)))
                              (let* ((bs (list-elems (car args)))
                                     (vars (let loop ((rest bs) (acc '()))
                                             (if (null? rest)
                                                 acc
                                                 (let ((b (car rest)))
                                                   (if (and (list-node? b)
                                                            (pair? (list-elems b))
                                                            (name-atom? (car (list-elems b))))
                                                       (loop (cdr rest) (cons (atom-text (car (list-elems b))) acc))
                                                       (loop (cdr rest) acc))))))
                                     (rec-env (append vars env)))
                                (for-each
                                 (lambda (b)
                                   (when (and (list-node? b) (pair? (list-elems b)))
                                     (for-each (lambda (e) (walk-expr e rec-env)) (cdr (list-elems b)))))
                                 bs)
                                (walk-body (cdr args) rec-env))
                              (for-each (lambda (a) (walk-expr a env)) args)))
                         ((or (string=? name "let-syntax") (string=? name "letrec-syntax"))
                          (if (and (pair? args) (list-node? (car args)))
                              (let* ((bs (list-elems (car args)))
                                     (names (let loop ((rest bs) (acc '()))
                                              (if (null? rest)
                                                  acc
                                                  (let ((b (car rest)))
                                                    (if (and (list-node? b)
                                                             (pair? (list-elems b))
                                                             (name-atom? (car (list-elems b))))
                                                        (loop (cdr rest) (cons (atom-text (car (list-elems b))) acc))
                                                        (loop (cdr rest) acc)))))))
                                (walk-body (cdr args) (append names env)))
                              (for-each (lambda (a) (walk-expr a env)) args)))
                         ((string=? name "do")
                          (if (and (pair? args) (list-node? (car args)))
                              (let* ((bs (list-elems (car args)))
                                     (vars (let loop ((rest bs) (acc '()))
                                             (if (null? rest)
                                                 acc
                                                 (let ((b (car rest)))
                                                   (if (and (list-node? b)
                                                            (pair? (list-elems b))
                                                            (name-atom? (car (list-elems b))))
                                                       (loop (cdr rest) (cons (atom-text (car (list-elems b))) acc))
                                                       (loop (cdr rest) acc))))))
                                     (do-env (append vars env)))
                                (for-each
                                 (lambda (b)
                                   (when (and (list-node? b) (pair? (list-elems b)))
                                     (let ((belems (list-elems b)))
                                       (when (pair? (cdr belems))
                                         (walk-expr (cadr belems) env))
                                       (when (pair? (cddr belems))
                                         (for-each (lambda (e) (walk-expr e do-env)) (cddr belems))))))
                                 bs)
                                (when (pair? (cdr args))
                                  (let ((test-clause (cadr args)))
                                    (if (list-node? test-clause)
                                        (for-each (lambda (e) (walk-expr e do-env)) (list-elems test-clause))
                                        (walk-expr test-clause do-env)))
                                  (walk-body (cddr args) do-env)))
                              (for-each (lambda (a) (walk-expr a env)) args)))
                         ((string=? name "case")
                          (when (pair? args)
                            (walk-expr (car args) env)
                            (for-each
                             (lambda (clause)
                               (when (and (list-node? clause) (pair? (list-elems clause)))
                                 (for-each (lambda (e) (walk-expr e env)) (cdr (list-elems clause)))))
                             (cdr args))))
                         ((string=? name "cond")
                          (for-each
                           (lambda (clause)
                             (if (list-node? clause)
                                 (for-each (lambda (e) (walk-expr e env)) (list-elems clause))
                                 (walk-expr clause env)))
                           args))
                         ((string=? name "guard")
                          (when (pair? args)
                            (let ((spec (car args))
                                  (body (cdr args)))
                              (when (and (list-node? spec) (pair? (list-elems spec)))
                                (let* ((var-node (car (list-elems spec)))
                                       (clauses (cdr (list-elems spec)))
                                       (g-env (if (name-atom? var-node)
                                                  (cons (atom-text var-node) env)
                                                  env)))
                                  (for-each
                                   (lambda (clause)
                                     (if (list-node? clause)
                                         (for-each (lambda (e) (walk-expr e g-env)) (list-elems clause))
                                         (walk-expr clause g-env)))
                                   clauses)))
                              (walk-body body env))))
                         ((string=? name "begin")
                          (walk-body args env))
                         (else
                          (walk-expr head env)
                          (for-each (lambda (a) (walk-expr a env)) args))))
                      (begin
                        (walk-expr head env)
                        (for-each (lambda (a) (walk-expr a env)) args)))))))))

        (walk-body top-forms '())
        (reverse spans)))

    ;; ── Colors and drawing helpers ───────────────────────────────────────────

    (define color-muted-ink (qb-palette-color 'muted-ink))
    (define color-ink (qb-palette-color 'ink))
    (define color-accent-plum (qb-palette-color 'accent-plum))
    (define color-accent-teal (qb-palette-color 'accent-teal))
    (define color-accent-terracotta (qb-palette-color 'accent-terracotta))
    (define color-accent-sky (qb-palette-color 'accent-sky))
    (define color-accent-ochre (qb-palette-color 'accent-ochre))
    (define squiggly-color '(196 64 58 255))

    (define (scheme-syntax-color kind)
      (case kind
        ((comment) color-muted-ink)
        ((keyword) color-accent-plum)
        ((builtin) color-accent-teal)
        ((string) color-accent-terracotta)
        ((char) color-accent-terracotta)
        ((number) color-accent-sky)
        ((boolean) color-accent-ochre)
        ((quote) color-accent-plum)
        ((paren) color-muted-ink)
        ((ident other) color-ink)
        (else color-ink)))

    (define (scheme-draw-highlighted-line text tokens x y skip cols scale)
      (let* ((text-len (string-length text))
             (vis-start (max 0 skip))
             (vis-end (min text-len (+ vis-start (max 0 cols))))
             (char-w (* 6 scale)))
        (when (and (< vis-start vis-end) (> scale 0))
          (for-each
           (lambda (tok)
             (let* ((col (car tok))
                    (len (cadr tok))
                    (kind (list-ref tok 2))
                    (s (max col vis-start))
                    (e (min (+ col len) vis-end)))
               (when (< s e)
                 (apply km/text
                        (string-copy text s e)
                        (+ x (* (- s vis-start) char-w))
                        y
                        scale
                        (scheme-syntax-color kind)))))
           tokens))))

    (define (scheme-draw-squiggly x y width)
      (when (> width 0)
        (let ((end-x (+ x width))
              (step 3.0)
              (amp 2.0))
          (let loop ((cx x) (up? #t))
            (when (< cx end-x)
              (let* ((nx (min end-x (+ cx step)))
                     (frac (/ (- nx cx) step))
                     (y0 (if up? (+ y amp) y))
                     (y1 (if up? (+ y (* amp (- 1.0 frac))) (+ y (* amp frac)))))
                (apply km/line cx y0 nx y1 1.5 squiggly-color)
                (loop nx (not up?))))))))))
