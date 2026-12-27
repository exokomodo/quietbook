;;; Tests for (quietbook scheme-syntax).
(import (scheme base)
        (scheme write)
        (quietbook komodo)
        (quietbook theme)
        (quietbook room-scheme)
        (quietbook blocks-compiler)
        (quietbook scheme-syntax))

(define (check name got want)
  (unless (equal? got want)
    (let ((out (open-output-string)))
      (write got out)
      (display ", not " out)
      (write want out)
      (error (string-append name ": got " (get-output-string out))))))

(define (split-lines text)
  (let loop ((chars (string->list text)) (cur '()) (lines '()))
    (cond ((null? chars) (reverse (cons (list->string (reverse cur)) lines)))
          ((char=? (car chars) #\newline)
           (loop (cdr chars) '() (cons (list->string (reverse cur)) lines)))
          (else (loop (cdr chars) (cons (car chars) cur) lines)))))

;;; Tokenizer: empty, whitespace, parens, line comments

(check "empty line list" (scheme-tokenize-lines '()) '())
(check "single empty line" (scheme-tokenize-lines '("")) '(()))
(check "whitespace only" (scheme-tokenize-lines '("   \t ")) '(()))
(check "parens and brackets"
       (scheme-tokenize-lines '("([)]"))
       '(((0 1 paren) (1 1 paren) (2 1 paren) (3 1 paren))))
(check "line comment"
       (scheme-tokenize-lines '("; hello"))
       '(((0 7 comment))))
(check "code and trailing comment"
       (scheme-tokenize-lines '("(fd 10) ; move"))
       '(((0 1 paren) (1 2 builtin) (4 2 number) (6 1 paren) (8 6 comment))))

;;; Tokenizer: block comments (single-line, multi-line, nested, unclosed)

(check "inline block comment"
       (scheme-tokenize-lines '("(fd #| dist |# 10)"))
       '(((0 1 paren) (1 2 builtin) (4 10 comment) (15 2 number) (17 1 paren))))
(check "nested block comment"
       (scheme-tokenize-lines '("#| a #| b |# c |# 42"))
       '(((0 17 comment) (18 2 number))))
(check "multi-line block comment with empty line"
       (scheme-tokenize-lines '("(fd #| start" "" "end |# 10)"))
       '(((0 1 paren) (1 2 builtin) (4 8 comment))
         ()
         ((0 6 comment) (7 2 number) (9 1 paren))))
(check "unclosed block comment"
       (scheme-tokenize-lines '("#| open" "still comment"))
       '(((0 7 comment)) ((0 13 comment))))
(check "datum comment token"
       (scheme-tokenize-lines '("#;(fd 10)"))
       '(((0 2 comment) (2 1 paren) (3 2 builtin) (6 2 number) (8 1 paren))))

;;; Tokenizer: strings and escapes

(check "plain string"
       (scheme-tokenize-lines '("\"hello\""))
       '(((0 7 string))))
(check "escaped quote and backslash"
       (scheme-tokenize-lines '("\"a\\\"b\" \"a\\\\\" \"a\\\\\\\"b\""))
       '(((0 6 string) (7 5 string) (13 8 string))))
(check "multi-line string with empty line"
       (scheme-tokenize-lines '("(\"line1" "" "line3\" 7)"))
       '(((0 1 paren) (1 6 string))
         ()
         ((0 6 string) (7 1 number) (8 1 paren))))
(check "unclosed string"
       (scheme-tokenize-lines '("\"unterminated" "continues"))
       '(((0 13 string)) ((0 9 string))))

;;; Tokenizer: character literals, booleans, numbers, quotes, vectors

(check "character literals"
       (scheme-tokenize-lines '("#\\a #\\space #\\newline #\\tab #\\( #\\) #\\\" #\\; #\\\\ #\\  #\\0 #\\x41 #\\"))
       '(((0 3 char) (4 7 char) (12 9 char) (22 5 char) (28 3 char) (32 3 char)
          (36 3 char) (40 3 char) (44 3 char) (48 3 char) (52 3 char) (56 5 char)
          (62 2 char))))
(check "booleans"
       (scheme-tokenize-lines '("#t #f #true #false #T #F"))
       '(((0 2 boolean) (3 2 boolean) (6 5 boolean) (12 6 boolean) (19 2 boolean) (22 2 boolean))))
(check "numbers"
       (scheme-tokenize-lines '("0 42 -7 +3 3.14 -0.5 .5 1/2 -3/4 1e5 2.5e-3 #x1f #b1010 #o77"))
       '(((0 1 number) (2 2 number) (5 2 number) (8 2 number) (11 4 number)
          (16 4 number) (21 2 number) (24 3 number) (28 4 number) (33 3 number)
          (37 6 number) (44 4 number) (49 6 number) (56 4 number))))
(check "operators and dot"
       (scheme-tokenize-lines '("+ - * / ."))
       '(((0 1 ident) (2 1 ident) (4 1 ident) (6 1 ident) (8 1 other))))
(check "quotes"
       (scheme-tokenize-lines '("'(a `b ,c ,@d)"))
       '(((0 1 quote) (1 1 paren) (2 1 ident) (4 1 quote) (5 1 ident)
          (7 1 quote) (8 1 ident) (10 2 quote) (12 1 ident) (13 1 paren))))
(check "vector prefix and lone hash"
       (scheme-tokenize-lines '("#(1 2) #"))
       '(((0 1 other) (1 1 paren) (2 1 number) (4 1 number) (5 1 paren) (7 1 other))))
(check "pipe-escaped identifier"
       (scheme-tokenize-lines '("|a b| |unclosed"))
       '(((0 5 ident) (6 1 other) (7 8 ident))))

;;; Tokenizer: all 27 keywords and all 31 sandbox builtins

(define all-keywords
  '("define" "define-syntax" "define-record-type" "lambda" "let" "let*"
    "letrec" "letrec*" "if" "cond" "else" "case" "when" "unless" "begin"
    "do" "set!" "and" "or" "quote" "quasiquote" "unquote"
    "unquote-splicing" "syntax-rules" "import" "guard" "=>"))

(define all-builtins
  '("fd" "forward" "bk" "backward" "rt" "right" "turn-right" "lt" "left" "turn-left" "color"
    "pen-up" "pu" "pen-down" "pd" "home" "goto" "dot" "circle" "clear"
    "note" "drum" "say" "gate-reset!" "gate-add" "gate-wire" "gate-set"
    "gate-tick" "gate-out" "gate-count" "repeat"))

(check "keyword count" (length all-keywords) 27)
(for-each
 (lambda (kw)
   (check (string-append "keyword " kw)
          (scheme-tokenize-lines (list kw))
          (list (list (list 0 (string-length kw) 'keyword)))))
 all-keywords)

(check "builtin count" (length all-builtins) 31)
(for-each
 (lambda (bi)
   (check (string-append "builtin " bi)
          (scheme-tokenize-lines (list bi))
          (list (list (list 0 (string-length bi) 'builtin)))))
 all-builtins)

;;; The functions a program makes

(check "defined functions, in order, with their arguments"
       (scheme-defined-functions
        '("(define size 4)" "(define (petal) (forward size))" "(define (box w . rest)" "  (define (inner) 1) (inner))"
          "(define hop (lambda (n) (forward n)))" "; (define (not-this) 1)" "'(define (nor-this) 1)"))
       '(("petal") ("box" "w" "rest") ("hop" "n")))
(check "the last definition counts"
       (scheme-defined-functions '("(define (f a) a) (define (g) 1) (define (f b c) b)"))
       '(("g") ("f" "b" "c")))
(check "unfinished programs"
       (map (lambda (line) (scheme-defined-functions (list line)))
            '("" "(define" "(define (" "(define ()" "(define (f" "(define f (lambda" "(define (f a) a"))
       '(() () () () () () (("f" "a"))))

;;; Undefined spans: detection and fuzzy suggestions

(check "typo foward -> forward"
       (scheme-undefined-spans '("(foward 50)"))
       '((0 1 6 "foward" "forward")))
;; A name close to an alias suggests the canonical name.
(for-each
 (lambda (typo+want)
   (let ((typo (car typo+want)))
     (check (string-append "typo " typo)
            (scheme-undefined-spans (list (string-append "(" typo " 90)")))
            (list (list 0 1 (string-length typo) typo (cdr typo+want))))))
 '(("rihgt" . "turn-right") ("lefft" . "turn-left") ("trun-right" . "turn-right") ("turn-lft" . "turn-left")
   ("fdd" . "forward") ("bkk" . "backward") ("penup" . "pen-up") ("pdd" . "pen-down")))
(check "a kid's own name is suggested as it is"
       (scheme-undefined-spans '("(define (right n) n)" "(rihgt 90)"))
       '((1 1 5 "rihgt" "right")))
(check "typo repaet -> repeat"
       (scheme-undefined-spans '("(repaet 4 (lambda () (fd 10)))"))
       '((0 1 6 "repaet" "repeat")))
(check "typo defien -> define"
       (scheme-undefined-spans '("(defien 1)"))
       '((0 1 6 "defien" "define")))
(check "local binding typo"
       (scheme-undefined-spans '("(define score 10)" "(+ scroe 1)"))
       '((1 3 5 "scroe" "score")))
(check "no close suggestion"
       (scheme-undefined-spans '("(totally-unknown-xyz 1)"))
       '((0 1 19 "totally-unknown-xyz" #f)))

;;; Undefined spans: scoping rules

(check "define var, fn, dotted, curried"
       (scheme-undefined-spans
        '("(define x 1)"
          "(define (fn a b) (+ a b x))"
          "(define (rest-fn a . rest) (cons a rest))"
          "(define ((adder a) b) (+ a b))"
          "(fn 1 2) (rest-fn 1 2) ((adder 3) 4)"))
       '())

(check "internal nested defines"
       (scheme-undefined-spans
        '("(define (outer n)"
          "  (define (helper k) (+ k n))"
          "  (helper 5))"))
       '())

(check "top-level forward refs and mutual recursion"
       (scheme-undefined-spans
        '("(define (run) (my-even? 4))"
          "(define (my-even? n) (if (= n 0) #t (my-odd? (- n 1))))"
          "(define (my-odd? n) (if (= n 0) #f (my-even? (- n 1))))"))
       '())

(check "define-syntax and define-record-type"
       (scheme-undefined-spans
        '("(define-syntax my-mac (syntax-rules () ((_ x) x)))"
          "(define-record-type <pt> (make-pt x y) pt? (x pt-x set-pt-x!) (y pt-y))"
          "(my-mac (let ((p (make-pt 1 2))) (if (pt? p) (begin (set-pt-x! p 3) (+ (pt-x p) (pt-y p))) 0)))"))
       '())

(check "lambda forms and scope leak"
       (scheme-undefined-spans
        '("(lambda (a b) (+ a b))"
          "(lambda xs (length xs))"
          "(lambda (a . rest) (cons a rest))"
          "zz-param"
          "(lambda (zz-param) zz-param)"))
       '((3 0 8 "zz-param" #f)))

(check "let init uses outer scope and body uses inner scope"
       (scheme-undefined-spans
        '("(let ((alpha-q 1) (beta-q alpha-q)) (+ alpha-q beta-q))"
          "alpha-q"))
       '((0 26 7 "alpha-q" #f)
         (1 0 7 "alpha-q" #f)))

(check "named let scope"
       (scheme-undefined-spans
        '("(let loopy ((i 0)) (if (= i 3) i (loopy (+ i 1))))"
          "(let loopy ((i loopy)) i)"
          "loopy"))
       '((1 15 5 "loopy" #f)
         (2 0 5 "loopy" #f)))

(check "let* sequential scoping"
       (scheme-undefined-spans
        '("(let* ((seq-first 1) (seq-second (+ seq-first 1))) seq-second)"
          "(let* ((seq-first seq-second) (seq-second 1)) seq-first)"))
       '((1 18 10 "seq-second" #f)))

(check "letrec and letrec*"
       (scheme-undefined-spans
        '("(letrec ((my-even? (lambda (n) (if (= n 0) #t (my-odd? (- n 1)))))"
          "         (my-odd? (lambda (n) (if (= n 0) #f (my-even? (- n 1))))))"
          "  (my-even? 4))"
          "(letrec* ((ra 1) (rb (+ ra 2))) rb)"))
       '())

(check "do scoping (init outer, step/test/body inner)"
       (scheme-undefined-spans
        '("(do ((do-index 0 (+ do-index 1)) (do-sum 0 (+ do-sum do-index))) ((= do-index 5) do-sum) (fd do-index))"
          "(do ((do-index 0 (+ do-index 1)) (do-other do-index (+ do-other 1))) ((= do-index 2) do-other))"))
       '((1 43 8 "do-index" #f)))

(check "case ignores datum lists and guard binds var in handler"
       (scheme-undefined-spans
        '("(case (color \"teal\") ((alpha beta) 1) (else 2))"
          "(guard (guard-err ((string? guard-err) guard-err) (else (error \"bad\" guard-err))) guard-err)"))
       '((1 82 9 "guard-err" #f)))

;;; Undefined spans: ignored constructs and malformed input

(check "quoted symbols and quote form ignored"
       (scheme-undefined-spans '("'foo '(a b c) (quote (x y z))"))
       '())

(check "quasiquote skips quoted and scans unquote/unquote-splicing"
       (scheme-undefined-spans
        '("`(ignored ,foward ,@badvar)"
          "`(a `(b ,still-quoted ,,evalme))"
          "(quasiquote (a (unquote foward)))"))
       '((0 11 6 "foward" "forward")
         (0 20 6 "badvar" #f)
         (1 24 6 "evalme" #f)
         (2 24 6 "foward" "forward")))

(check "comments, datum comments, strings, chars, numbers, booleans, vectors ignored"
       (scheme-undefined-spans
        '("; (nope)"
          "#| (nope-block)"
          "   (still-nope) |#"
          "#; (datum-ignored)"
          "\"(not-code)\""
          "\"multi"
          "  (not-code)\""
          "#\\a #\\space 42 3.14 1/2 #t #f #(foo bar)"))
       '())

(check "malformed and partial inputs never error"
       (scheme-undefined-spans
        '("(fd 10"
          ")))"
          "(let"
          "'"
          "#;"))
       '())

;;; Undefined spans: zero false positives on all room_scheme and blocks starters

(check "all scheme starters present"
       (map car scheme-starters)
       '("Spiral" "Rainbow Flower" "Melody" "Truth Table" "Factorial" "Half Adder" "Bouncing Ball"))
(for-each
 (lambda (starter)
   (check (string-append "scheme starter " (car starter))
          (scheme-undefined-spans (split-lines (cdr starter)))
          '()))
 scheme-starters)

(for-each
 (lambda (starter)
   (check (string-append "block starter " (car starter))
          (scheme-undefined-spans (split-lines (blocks->scheme-string (list-ref starter 2))))
          '()))
 (block-starters))

;;; Suggestions. A ^ in the text is the cursor.

(define (at-cursor text use)
  (let loop ((lines (split-lines text)) (row 0) (before '()))
    (let* ((line (car lines)) (n (string-length line))
           (col (let find ((i 0)) (cond ((= i n) #f) ((char=? #\^ (string-ref line i)) i) (else (find (+ i 1)))))))
      (if col
          (use (append (reverse before)
                       (list (string-append (string-copy line 0 col) (string-copy line (+ col 1) n)))
                       (cdr lines))
               row col)
          (loop (cdr lines) (+ row 1) (cons line before))))))
(define (suggest text . programs)
  (at-cursor text (lambda (lines row col) (apply scheme-suggestions lines row col programs))))
(define (names text) (map suggestion-name (suggest text)))
(define (first-name text) (let ((found (names text))) (and (pair? found) (car found))))
(define (offers? text name) (and (member name (names text)) #t))
(define (find-suggestion text name)
  (let loop ((rest (suggest text)))
    (cond ((null? rest) #f) ((string=? name (suggestion-name (car rest))) (car rest)) (else (loop (cdr rest))))))
(define (first-n n items) (if (or (= n 0) (null? items)) '() (cons (car items) (first-n (- n 1) (cdr items)))))

;; Sources
(check "from the catalog" (car (suggest "(forw^")) '("forward" function "(forward steps)"))
(check "standard names" (car (suggest "(sqr^")) '("sqrt" standard "(sqrt ...)"))
(check "a kid's function" (car (suggest "(define (petal size) (forward size))\n(pet^)"))
       '("petal" mine "(petal size)"))
(check "a kid's variable" (car (suggest "(define score 1)\n(+ sco^ 1)")) '("score" mine "you made this"))
(check "made further down" (first-name "(define (go) (pet^))\n(define (petal) 1)") "petal")
(check "made in another program" (map suggestion-name (suggest "(pet^" '("(define (petal) (fd 1") '("(define petunia 1)")))
       '("petal" "petunia" "pen-up" "pen-down" "peek-char"))
(check "a local name hides a function of the same name"
       (suggestion-hint (find-suggestion "(define (petal n) n) (lambda (petal) pet^)" "petal")) "you made this")

;; Scope
(define scoped "(define (box size) SIZ (let ((side 2)) SID) END)\nOUT")
(define (in-scoped place word)
  (let loop ((rest '("SIZ" "SID" "END" "OUT")) (text scoped))
    (if (null? rest)
        text
        (loop (cdr rest) (replace-first text (car rest) (if (string=? place (car rest)) word "1"))))))
(define (replace-first text part new)
  (let ((n (string-length part)))
    (let loop ((i 0))
      (if (string=? part (string-copy text i (+ i n)))
          (string-append (string-copy text 0 i) new (string-copy text (+ i n)))
          (loop (+ i 1))))))
(check "arguments" (map (lambda (place) (offers? (in-scoped place "siz^") "size")) '("SIZ" "SID" "END" "OUT")) '(#t #t #t #f))
(check "let" (map (lambda (place) (offers? (in-scoped place "sid^") "side")) '("SIZ" "SID" "END" "OUT")) '(#f #t #f #f))
(check "let values come from outside" (offers? "(let ((side 2) (b sid^)) 1)" "side") #f)
(check "let* values see the ones before" (offers? "(let* ((side 2) (b sid^)) 1)" "side") #t)
(check "lambda, named let, letrec, and do"
       (map (lambda (text) (offers? text "zebra"))
            '("(lambda (zebra) zeb^)" "(let zebra ((i 0)) (zeb^))" "(letrec ((zebra 1)) zeb^)" "(do ((zebra 0 1)) (#t zeb^))"
              "(lambda (zebra) 1) zeb^"))
       '(#t #t #t #t #f))
(check "a new name is the kid's to choose" (map names '("(define fo^" "(define (fo^" "(define (f fo^" "(lambda (fo^"))
       '(() () () ()))

;; Order
(check "own names, then the catalog, then the rest" (names "(define strum 1) (define store 2) (st^")
       '("store" "strum" "string?" "string" "string-length" "string-ref" "string-set!" "string=?" "string<?" "string>?"
         "string<=?" "string>=?" "string-append" "string-copy" "string->list" "string->number" "string->symbol"
         "string-upcase" "string-downcase" "string-for-each" "string-map"))
(check "the catalog before the rest" (first-n 3 (names "(ve^")) '("vector" "vector-ref" "vector?"))
(check "the whole name first" (first-name "(string^") "string")
(check "names that start with it before close spellings" (first-n 2 (names "(define sizzle 1) (define side 2) (define sid 3) (siz^"))
       '("sizzle" "sid"))
(check "own close spellings before the catalog" (first-n 2 (names "(define fog 1) (for^")) '("fog" "forward"))
(check "capitals" (first-name "(FORW^") "forward")
(for-each (lambda (typo+want) (check (car typo+want) (first-name (string-append "(" (car typo+want) "^")) (cdr typo+want)))
          '(("foward" . "forward") ("repaet" . "repeat") ("cirlce" . "circle") ("rihgt" . "turn-right")))
(check "no repeats" (names "(define size 1) (define (f size) siz^)") '("size" "sin"))

;; Another name gives the canonical one.
(for-each (lambda (alias+want)
            (check (car alias+want) (first-name (string-append "(" (car alias+want) "^)")) (cdr alias+want))
            (check "not the alias" (offers? (string-append "(" (car alias+want) "^)") (car alias+want)) #f))
          '(("fd" . "forward") ("bk" . "backward") ("rt" . "turn-right") ("left" . "turn-left") ("pu" . "pen-up")))

;; Argument values
(check "color" (car (suggest "(color ^)")) '("\"teal\"" value "(color \"teal\")"))
(check "in quotes" (map names '("(color \"te^" "(color \"te^\")" "(color 'te^)" "(drum 'ki^" "(drum \"ki^"))
       '(("\"teal\"" "\"terracotta\"") ("\"teal\"" "\"terracotta\"") ("'teal" "'terracotta") ("'kick") ("\"kick\"")))
(check "note" (first-n 3 (names "(note '^")) '("'c4" "'d4" "'e4"))
(check "an instrument is the third argument of note"
       (map names '("(note 'c4 1 'fl^)" "(note c4 (+ 1 1) \"steel^\")" "(note 'c4 1 'c5 'fl^)" "(note) 'c4 'fl^"))
       '(("'flute") ("\"steel-drum\"") () ()))
(check "and says so" (car (suggest "(note 'c4 1 'fl^)")) '("'flute" value "(note name beats 'flute)"))
(check "the new drums" (names "(drum 'cow^") '("'cowbell"))
(check "gate-add" (names "(gate-add \"a^") '("\"AND\""))
(check "a close spelling" (first-name "(drum 'bogno^") "'bongo")
(check "without a quote, then names" (first-n 2 (names "(define tent 1) (color te^")) '("\"teal\"" "\"terracotta\""))
(check "and those names" (offers? "(define tent 1) (color te^" "tent") #t)
(check "only the first argument" (map names '("(note 'c4 '^)" "(color \"teal\" \"te^\")" "(say \"te^\")" "(list 'te^)"))
       '(() () () ()))
(check "a kid's own color" (names "(define (color n) n) (color \"te^\")") '())

;; Unfinished code
(check "missing )" (first-name "(define (box size)\n  (repeat 4\n    (lambda ()\n      (forward si^") "size")
(check "missing ) after the arguments" (offers? "(define (box size\n  (circle siz^" "size") #t)
(check "missing ) after a binding" (list (first-name "(let ((size 4)\n  (siz^") (first-name "(let ((size 4)\n  (forw^"))
       '("size" "forward"))
(check "missing ) above" (offers? "(define (petal)\n  (fd 1)\n\n(define (leaf) 1)\n(pet^" "petal") #t)
(check "definitions below" (offers? "(repeat 4 (pet^\n\n(define (petal) 1)" "petal") #t)
(check "too many )" (first-name ")))\n(forw^") "forward")

;; No suggestions
(for-each (lambda (text) (check text (suggest text) '()))
          '("; forw^" "(fd 1) ; forw^" "#| forw^ |#" "#| a\nforw^\n|#" "#;(forw^)" "#;(color \"te^\")" "\"forw^\"" "(say \"forw^"
            "\"a\nforw^\"" "\"a\n^\"" "\"a\n^" "\"a\n^\nb" "'forw^" "'(forw^)" "42^" "#t^" "#\\a^" "#\\^" "(zzzzzz^"))
(check "after a comment" (first-name "#| a |# (forw^") "forward")
(check "at nothing, everything" (first-n 2 (names "(define a 1)\n^")) '("a" "forward"))

;; What gets replaced
(define (span text) (at-cursor text scheme-suggestion-span))
(check "spans" (map span '("(fo^" "(fo^rward 5)" "(^forward" "(color \"te^\")" "(color \"te^)" "(drum 'k^ick)" "(drum '^)" "; a^"))
       '((1 . 3) (1 . 8) (1 . 1) (7 . 11) (7 . 10) (6 . 11) (6 . 7) #f))

;;; Syntax colors

(check "color comment" (scheme-syntax-color 'comment) (qb-palette-color 'muted-ink))
(check "color keyword" (scheme-syntax-color 'keyword) (qb-palette-color 'accent-plum))
(check "color builtin" (scheme-syntax-color 'builtin) (qb-palette-color 'accent-teal))
(check "color string" (scheme-syntax-color 'string) (qb-palette-color 'accent-terracotta))
(check "color char" (scheme-syntax-color 'char) (qb-palette-color 'accent-terracotta))
(check "color number" (scheme-syntax-color 'number) (qb-palette-color 'accent-sky))
(check "color boolean" (scheme-syntax-color 'boolean) (qb-palette-color 'accent-ochre))
(check "color quote" (scheme-syntax-color 'quote) (qb-palette-color 'accent-plum))
(check "color paren" (scheme-syntax-color 'paren) (qb-palette-color 'muted-ink))
(check "color ident" (scheme-syntax-color 'ident) (qb-palette-color 'ink))
(check "color other" (scheme-syntax-color 'other) (qb-palette-color 'ink))

;;; Drawing helpers in a real headless frame

(define sample-line "(define (demo) (foward 42) \"hi\" #t ; note)")
(define sample-tokens (car (scheme-tokenize-lines (list sample-line))))

(define (km-draw)
  (apply km/clear (qb-palette-color 'canvas-bg))
  (scheme-draw-highlighted-line sample-line sample-tokens 16 20 0 80 2)
  (scheme-draw-highlighted-line sample-line sample-tokens 16 44 10 20 2)
  (scheme-draw-highlighted-line sample-line sample-tokens 16 68 5 0 2)
  (scheme-draw-highlighted-line "" '() 16 92 0 40 2)
  (scheme-draw-highlighted-line sample-line sample-tokens 16 116 3 15 1.5)
  (scheme-draw-squiggly 16 140 72)
  (scheme-draw-squiggly 16 152 1)
  (scheme-draw-squiggly 16 164 0)
  (scheme-draw-squiggly 16 176 -5)
  (scheme-draw-squiggly 16 188 17.5))
