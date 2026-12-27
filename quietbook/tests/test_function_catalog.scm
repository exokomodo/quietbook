;;; Tests for (quietbook function-catalog). qb_shell.test.c runs every example and compares the catalog with the sandbox.
(import (scheme base)
        (scheme write)
        (quietbook function-catalog)
        (quietbook host)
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
          ((char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse cur)) lines)))
          (else (loop (cdr chars) (cons (car chars) cur) lines)))))

(define (uses? line-tokens lines name)
  (let line-loop ((tokens line-tokens) (lines lines))
    (and (pair? lines)
         (or (let loop ((ts (car tokens)))
               (and (pair? ts)
                    (or (string=? name (string-copy (car lines) (car (car ts)) (+ (car (car ts)) (cadr (car ts)))))
                        (loop (cdr ts)))))
             (line-loop (cdr tokens) (cdr lines))))))

(define (names entries) (map function-name entries))

;;; Every entry is complete and fits the panel

(check "categories" function-categories
       '("Draw" "Sound" "Repeat and choose" "Numbers" "Words and lists" "Circuits"))
(for-each
 (lambda (entry)
   (let* ((name (function-name entry)) (about (function-about entry)) (lines (split-lines (function-example entry)))
          (stops (let loop ((chars (string->list about)) (n 0))
                   (if (null? chars) n (loop (cdr chars) (if (char=? (car chars) #\.) (+ n 1) n))))))
     (check (string-append name " has a category") (and (member (function-category entry) function-categories) #t) #t)
     (check (string-append name " is one short sentence")
            (list stops (string-ref about (- (string-length about) 1)) (<= (string-length about) 80))
            '(1 #\. #t))
     (check (string-append name " uses itself") (uses? (scheme-tokenize-lines lines) lines name) #t)
     (check (string-append name " knows every name") (scheme-undefined-spans lines) '())
     (check (string-append name " has a short example") (<= (length lines) 5) #t)))
 function-catalog)

(define all-names (apply append (map (lambda (e) (cons (function-name e) (function-aliases e))) function-catalog)))
(let loop ((rest all-names))
  (when (pair? rest)
    (check (string-append (car rest) " is there once") (member (car rest) (cdr rest)) #f)
    (loop (cdr rest))))
(for-each
 (lambda (name) (check (string-append name " is there") (and (member name all-names) #t) #t))
 '("repeat" "define" "set!" "if" "when" "unless" "cond" "let" "lambda" "and" "or" "not" "=" "<" ">" "<=" ">="
   "+" "-" "*" "/" "display" "list" "for-each" "map" "vector" "vector-ref"))

;;; Sounds come from the list that the host and Music use

(define (sounds-of name) (cddr (assoc name function-values)))
(check "drums" (sounds-of "drum") (qb/drums))
(check "instruments" (cddr instrument-values) (apply append (map cdr (qb/instruments))))

;;; Calls and search

(define (find name) (car (function-search function-catalog name)))
(check "call" (function-call (find "fd")) "(forward steps)")
(check "call with nothing in it" (function-call (find "pen-up")) "(pen-up)")
(check "call with a shape" (function-call (find "let")) "(let ((name value)) steps)")

(check "find" (map (lambda (name) (let ((e (function-find name))) (and e (function-name e)))) '("fd" "forward" "forw"))
       '("forward" "forward" #f))
(check "an alias" (names (function-search function-catalog "fd")) '("forward"))
(check "capitals" (names (function-search function-catalog "FD")) '("forward"))
(check "names that start with it come first" (names (function-search function-catalog "gate-c")) '("gate-count"))
(check "then the rest of a name, then what it does"
       (names (function-search function-catalog "count")) '("gate-count" "goto"))
(check "nothing" (function-search function-catalog "zzz") '())
(check "a kid's own function"
       (names (function-search (list (make-function-entry "Petal" '() "Mine" '() "You made this one." #f)) "pet"))
       '("Petal"))
