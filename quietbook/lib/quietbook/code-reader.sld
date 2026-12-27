;;; (quietbook code-reader): reads the text of a program without running it, and keeps its comments.
;;;
;;; (code->nodes text) returns a list of nodes, or a code error. A node is one of:
;;;   (atom value)  (list item ...)  (dotted item ... tail)  (vector item ...)  (bytes item ...)
;;;   (label n item ...)  (label-ref n)  (comment text)
;;; Items are nodes. Comments sit among them where they were written, so (label ...) and a quote's list hold one node
;;; that is not a comment, and maybe comments too. A quote mark is a list, as 'x is (quote x).
;;;
;;; With a second argument, it calls (note node start end) for every node, where start is its place in the text from 0,
;;; and end is the place just after it.
;;;
;;; It accepts what Scheme's own `read` accepts, which reads each atom.
(define-library (quietbook code-reader)
  (export code->nodes code-error? code-error-line code-error-column code-error-message)
  (import (scheme base) (scheme char) (scheme read))
  (begin
    ;; The first line is 1, and so is the first column.
    (define-record-type <code-error>
      (make-code-error line column message)
      code-error?
      (line code-error-line)
      (column code-error-column)
      (message code-error-message))

    (define max-depth 200) ; SUMMA_SCHEME_READ_MAX_DEPTH

    (define (comment? node) (eq? (car node) 'comment))

    ;; One comment per line of text.
    (define (comment-lines text)
      (let loop ((chars (string->list text)) (line '()) (done '()))
        (define (finish) (cons (list 'comment (list->string (reverse line))) done))
        (cond ((null? chars) (reverse (finish)))
              ((char=? (car chars) #\newline) (loop (cdr chars) '() (finish)))
              (else (loop (cdr chars) (cons (car chars) line) done)))))

    (define (byte-node? node)
      (or (comment? node)
          (and (eq? (car node) 'atom) (exact-integer? (cadr node)) (<= 0 (cadr node) 255))))

    (define (code->nodes text . note)
      (guard (e ((code-error? e) e))
        (read-nodes (string->vector text) (if (pair? note) (car note) (lambda (node start end) #f)))))

    (define (read-nodes chars note)
      (define end (vector-length chars))
      (define pos 0)
      (define fold? #f)
      (define labels '()) ; of the outermost form being read

      (define (peek n) (and (< (+ pos n) end) (vector-ref chars (+ pos n))))
      (define (at? n ch) (eqv? (peek n) ch))
      (define (skip! n) (set! pos (+ pos n)))
      (define (text-from start) (vector->string chars start (min pos end)))

      (define (fail start message)
        (let loop ((i 0) (line 1) (column 1))
          (cond ((= i start) (raise (make-code-error line column message)))
                ((char=? (vector-ref chars i) #\newline) (loop (+ i 1) (+ line 1) 1))
                (else (loop (+ i 1) line (+ column 1))))))

      (define (delimiter? ch) (or (not ch) (char-whitespace? ch) (memv ch '(#\( #\) #\" #\; #\|))))
      (define (skip-word!)
        (unless (delimiter? (peek 0)) (skip! 1) (skip-word!)))
      (define (skip-line!)
        (unless (or (>= pos end) (at? 0 #\newline)) (skip! 1) (skip-line!)))

      ;; Skips to just after `close`, which began at `start`.
      (define (skip-quoted! close start)
        (cond ((>= pos end)
               (fail start (if (char=? close #\") "This \" has no matching \"." "This | has no matching |.")))
              ((at? 0 #\\) (skip! 2) (skip-quoted! close start))
              ((at? 0 close) (skip! 1))
              (else (skip! 1) (skip-quoted! close start))))

      (define (skip-block! depth start)
        (cond ((= depth 0) #t)
              ((>= pos end) (fail start "This #| has no matching |#."))
              ((and (at? 0 #\#) (at? 1 #\|)) (skip! 2) (skip-block! (+ depth 1) start))
              ((and (at? 0 #\|) (at? 1 #\#)) (skip! 2) (skip-block! (- depth 1) start))
              (else (skip! 1) (skip-block! depth start))))

      ;; Turns #!fold-case on and off. Returns whether there was one.
      (define (skip-directive!)
        (let ((start pos))
          (skip-word!)
          (let ((word (string-downcase (text-from start))))
            (cond ((string=? word "#!fold-case") (set! fold? #t) #t)
                  ((string=? word "#!no-fold-case") (set! fold? #f) #t)
                  (else (set! pos start) #f)))))

      (define (noted node start) (note node start pos) node) ; call this right after reading it
      (define (noted-comments text start) ; last one first
        (reverse (map (lambda (node) (noted node start)) (comment-lines text))))

      ;; Moves to the next form, closing parenthesis, or end. Returns the comments on the way, last one first,
      ;; followed by `found`.
      (define (skip-space! depth found)
        (let ((start pos) (ch (peek 0)))
          (cond ((not ch) found)
                ((char-whitespace? ch) (skip! 1) (skip-space! depth found))
                ((char=? ch #\;)
                 (skip! 1)
                 (skip-line!)
                 (skip-space! depth (cons (noted (list 'comment (text-from (+ start 1))) start) found)))
                ((not (char=? ch #\#)) found)
                ((at? 1 #\|)
                 (skip! 2)
                 (skip-block! 1 start)
                 (skip-space! depth
                              (append (noted-comments (vector->string chars (+ start 2) (- pos 2)) start) found)))
                ((at? 1 #\;)
                 (skip! 2)
                 (read-one! (+ depth 1) start "This #; needs something after it to skip.")
                 (skip-space! depth (append (noted-comments (text-from start) start) found)))
                ((and (at? 1 #\!) (skip-directive!)) (skip-space! depth found))
                (else found))))

      ;; The next form and the comments before it, last one first.
      (define (read-one! depth start message)
        (let ((comments (skip-space! depth '())))
          (if (or (not (peek 0)) (at? 0 #\))) (fail start message))
          (cons (read-form! depth) comments)))

      (define (read-atom! start)
        (let ((word (text-from start)))
          (list 'atom
                (guard (e (#t (fail start (string-append "I don't know how to read " word))))
                  (read (open-input-string (if fold? (string-append "#!fold-case " word) word)))))))

      (define (dot?) (and (at? 0 #\.) (delimiter? (peek 1))))

      ;; Reads from an opening parenthesis to its partner. Returns a node of this type, or a dotted one.
      (define (read-items! type depth)
        (let ((open pos))
          (skip! 1)
          (let loop ((items '()))
            (let ((items (skip-space! depth items)))
              (cond ((>= pos end) (fail open "This ( has no matching )."))
                    ((at? 0 #\)) (skip! 1) (cons type (reverse items)))
                    ((and (dot?) (eq? type 'list))
                     (let ((dot pos) (message "This dot needs something before it, and one thing after it."))
                       (if (not (memv #f (map comment? items))) (fail dot message))
                       (skip! 1)
                       (let ((items (skip-space! depth (append (read-one! (+ depth 1) dot message) items))))
                         (cond ((>= pos end) (fail open "This ( has no matching )."))
                               ((at? 0 #\)) (skip! 1) (cons 'dotted (reverse items)))
                               (else (fail dot message))))))
                    (else (loop (cons (read-form! (+ depth 1)) items))))))))

      (define (read-quote! name marks depth start)
        (skip! marks)
        (append (list 'list (list 'atom name))
                (reverse (read-one! (+ depth 1) start "This quote mark needs something after it."))))

      ;; #1=(a b) names a form, and #1# is that form again.
      (define (read-label! depth start)
        (skip! 1)
        (let loop () (when (and (peek 0) (char<=? #\0 (peek 0) #\9)) (skip! 1) (loop)))
        (let ((n (string->number (vector->string chars (+ start 1) pos))))
          (cond ((at? 0 #\=)
                 (if (memv n labels) (fail start "This label is already taken."))
                 (skip! 1)
                 (set! labels (cons n labels))
                 (let ((node (read-one! (+ depth 1) start "This label needs something after it.")))
                   (if (equal? (car node) (list 'label-ref n)) (fail start "This label only names itself."))
                   (append (list 'label n) (reverse node))))
                ((and (at? 0 #\#) (delimiter? (peek 1)))
                 (if (not (memv n labels)) (fail start "This label does not name anything yet."))
                 (skip! 1)
                 (list 'label-ref n))
                (else (skip-word!) (read-atom! start)))))

      ;; Reads the form that starts here.
      (define (read-form! depth) (let ((start pos)) (noted (read-any! depth) start)))

      (define (read-any! depth)
        (let ((start pos) (ch (peek 0)))
          (if (> depth max-depth) (fail start "There are too many parentheses inside each other here."))
          (case ch
            ((#\() (read-items! 'list depth))
            ((#\') (read-quote! 'quote 1 depth start))
            ((#\`) (read-quote! 'quasiquote 1 depth start))
            ((#\,) (if (at? 1 #\@)
                       (read-quote! 'unquote-splicing 2 depth start)
                       (read-quote! 'unquote 1 depth start)))
            ((#\" #\|) (skip! 1) (skip-quoted! ch start) (read-atom! start))
            ((#\#)
             (let ((next (peek 1)))
               (cond ((eqv? next #\() (skip! 1) (read-items! 'vector depth))
                     ((and (memv next '(#\u #\U)) (at? 2 #\8) (at? 3 #\())
                      (skip! 3)
                      (let* ((open pos) (node (read-items! 'bytes depth)))
                        (if (memv #f (map byte-node? (cdr node)))
                            (fail open "Only whole numbers from 0 to 255 can go in here."))
                        node))
                     ((and next (char<=? #\0 next #\9)) (read-label! depth start))
                     ((eqv? next #\\)
                      (skip! 2)
                      (if (peek 0) (skip! 1)) ; the character may itself be a delimiter, as in #\(
                      (skip-word!)
                      (read-atom! start))
                     (else (skip-word!) (read-atom! start)))))
            (else (skip-word!) (read-atom! start)))))

      (let loop ((nodes '()))
        (set! labels '())
        (let ((nodes (skip-space! 0 nodes)))
          (cond ((>= pos end) (reverse nodes))
                ((at? 0 #\)) (fail pos "This ) has no matching (."))
                (else (loop (cons (read-form! 0) nodes)))))))))
