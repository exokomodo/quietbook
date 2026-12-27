;;; (quietbook blocks-compiler): turns a program's blocks, which are plain lists, into Scheme code and back.
;;;
;;; A block is (type slot-or-body ...). A slot holds a number, text, a boolean, a character, a name (a symbol), or an
;;; expression, which is itself a block. A body is a list of blocks. These blocks have bodies:
;;;   (repeat N BODY)  (if-gate ID THEN ELSE)  (if TEST THEN)  (if TEST THEN ELSE)  (when TEST BODY)
;;;   (unless TEST BODY)  (cond TEST BODY TEST BODY ...)  (define-function (form NAME PARAMETER ...) BODY)  (begin BODY)
;;;   (draw BODY)  is (define (draw) ...), which the host calls again and again. It only works at the top.
;;; An empty body stands for #f. The last TEST of a cond may be the name else.
;;;
;;; (set-var NAME SLOT) is a definition at the top and a set! inside a body. Loaded code uses it only at the top, and
;;; has (define NAME SLOT) and (set! NAME SLOT) elsewhere.
;;;
;;; (change-by NAME SLOT) adds to a variable. Loaded code uses it only for a name that the program has already defined
;;; at the top. If neither of these two has a definition before it, the code begins with (define NAME 0).
;;;
;;; These hold whatever has no block of its own, so that every program that can be read has blocks:
;;;   (form HEAD SLOT ...)      any other list, or () as (form)
;;;   (dotted SLOT ... TAIL)    a list with a dot before its tail
;;;   (vector SLOT ...)         #(...)
;;;   (label N SLOT)            #N=..., which (label-ref N) repeats as #N#
;;;   (value SLOT)              a plain value or name where a block belongs
;;;   (comment TEXT)            the rest of a line after its first semicolon
;;;
;;; Every editor takes an index that is either a row of (block-flatten blocks) or a path. A path is
;;; (position), or (position body position ...) inside a holder, where body counts that block's bodies from 0.
;;; Only a path can name the end of a body, or an empty one, for blocks-insert.
;;;
;;; A slot is named by its block's index and a slot path: its position in the block, then its position in the expression
;;; there, and so on. In (if (form > step 10) ()), (1) is the question and (1 3) is the 10.
;;;
;;; Nothing here changes its arguments. An index that names no block leaves the program as it was, except that
;;; blocks-insert then adds at the nearest end.
(define-library (quietbook blocks-compiler)
  (export
    blocks->scheme-string
    scheme-string->blocks
    compile-blocks
    text-spans
    spans-row-at
    spans-path-at
    (rename code-error? blocks-error?)
    (rename code-error-line blocks-error-line)
    (rename code-error-column blocks-error-column)
    (rename code-error-message blocks-error-message)
    block-palette-categories
    block-default-node
    block-category
    block-category-colors
    block-palette-label
    block-function
    block-slot-kind
    block-slot-spec
    block-parts
    slot-parts
    block-label
    block-display-label
    blocks-gate-table
    blocks-variables
    block-bodies
    block-height
    block-at-path
    block-flatten
    blocks-insert
    blocks-delete
    blocks-move-up
    blocks-move-down
    blocks-move-to
    path-prefix?
    adjust-path-after-remove
    blocks-tweak-param
    blocks-slot-ref
    blocks-set-slot
    blocks-clear-slot
    blocks-tweak-slot
    block-starters)

  (import (scheme base)
          (scheme write)
          (quietbook code-reader)
          (quietbook host)
          (only (quietbook scheme-syntax) scheme-builtin-aliases))

  (begin
    ;; ── Block types ──────────────────────────────────────────────────────────

    (define categories
      '((motion "Motion / Art" "#3d6b66")
        (music "Music / Sound" "#c46d45")
        (control "Control" "#b8892c")
        (questions "Questions" "#4a6f9c")
        (numbers "Numbers" "#9a5269")))

    ;; Gates belong to the Logic room, so the palette does not offer them. Code that uses them still has blocks.
    (define hidden-categories '((logic "Logic Gates" "#6c5b7b")))

    ;; (type default-node category sandbox-name tweak), in palette order. A tweak names the argument that
    ;; blocks-tweak-param changes: (position range step low high) or (position choices value ...).
    (define block-types
      `((forward (forward 60) motion forward (1 range 10 10 300))
        (backward (backward 60) motion backward (1 range 10 10 300))
        (turn-right (turn-right 90) motion turn-right (1 range 15 15 180))
        (turn-left (turn-left 90) motion turn-left (1 range 15 15 180))
        (color (color "teal") motion color
               (1 choices "teal" "terracotta" "plum" "ochre" "sage" "sky" "coral" "gold" "indigo" "ink"))
        (pen-down (pen-down) motion pen-down #f)
        (pen-up (pen-up) motion pen-up #f)
        (dot (dot 10) motion dot (1 range 2 2 60))
        (circle (circle 36) motion circle (1 range 6 6 160))
        (clear (clear) motion clear #f)
        (note (note "c4") music note (1 choices "c4" "d4" "e4" "g4" "a4" "c5" "d5" "e5"))
        (drum (drum "bongo") music drum (1 choices ,@(qb/drums)))
        (say (say "hello") music say (1 choices "hello" "quietbook" "ta-da" "star" "beep" "wow"))
        (repeat (repeat 4 ()) control repeat (1 range 1 1 24))
        (if (if #t ()) control if (1 choices #t #f))
        (if-else (if #t () ()) control if (1 choices #t #f))
        (unless (unless #t ()) control unless (1 choices #t #f))
        (set-var (set-var step 20) control define (2 range 5 0 300))
        (change-by (change-by step 5) control set! (2 range 5 -100 100))
        (draw (draw ()) control define #f)
        ;; These go in slots, so their "nodes" are what a slot holds.
        (= (form = 1 1) questions = #f)
        (< (form < 1 1) questions < #f)
        (> (form > 1 1) questions > #f)
        (and (form and #t #t) questions and #f)
        (or (form or #t #t) questions or #f)
        (not (form not #t) questions not #f)
        (true #t questions #f #f)
        (false #f questions #f #f)
        (+ (form + 1 1) numbers + #f)
        (- (form - 1 1) numbers - #f)
        (* (form * 1 1) numbers * #f)
        (/ (form / 1 1) numbers / #f)
        (random (form random-between 1 10) numbers random-between #f)))

    ;; Blocks that only come from code; the palette does not offer them.
    (define code-types
      '((if-gate (if-gate 0 () ()) control if (1 range 1 0 127)) ; the sandbox holds 128 gates
        (gate-reset (gate-reset) logic gate-reset! #f)
        (gate-add (gate-add "AND" 0 0) logic gate-add
                  (1 choices "INPUT" "OUTPUT" "NOT" "AND" "OR" "XOR" "NAND"))
        (gate-wire (gate-wire 0 1 0) logic gate-wire (3 choices 0 1))
        (gate-set (gate-set 0 #t) logic gate-set (2 choices #t #f))
        (gate-tick (gate-tick 1) logic gate-tick (1 range 1 1 16))
        (home (home) motion home #f)
        (goto (goto 0 0) motion goto #f)
        (when (when #t ()) control when (1 choices #t #f))
        (cond (cond else ()) control cond #f)
        (define (define x 0) control define (2 range 5 0 300))
        (define-function (define-function (form f) ()) control define #f)
        (set! (set! x 0) control set! (2 range 5 0 300))
        (begin (begin ()) control begin #f)
        (value (value 0) control #f #f)
        (comment (comment "") control #f #f)
        (form (form) control #f #f)
        (dotted (dotted 0 0) control #f #f)
        (vector (vector) control #f #f)
        (label (label 0 0) control #f #f)
        (label-ref (label-ref 0) control #f #f)))

    (define all-types (append block-types code-types))

    (define (find-type type)
      (or (assq type all-types) (error "There is no block of this type" type)))

    ;; Besides the types above, the palette offers (variable NAME) for each variable.
    (define (variable? type) (pair? type))

    ;; What a new block of this type is: a node, or what a slot holds for the types that go in slots.
    (define (block-default-node type) (if (variable? type) (cadr type) (list-ref (find-type type) 1)))
    (define (block-category type) (if (variable? type) 'numbers (list-ref (find-type type) 2)))
    (define (sandbox-name type) (list-ref (find-type type) 3))
    (define (type-tweak type) (list-ref (find-type type) 4))

    ;; The kind of slot that a palette type goes in, `condition` or `value`, or #f for a block that stands on its own.
    (define (block-slot-kind type)
      (case (block-category type) ((questions) 'condition) ((numbers) 'value) (else #f)))

    ;; A list of (category label color-hex types).
    (define (block-palette-categories)
      (map (lambda (category)
             (append category
                     (list (let loop ((rest block-types))
                             (cond ((null? rest) '())
                                   ((eq? (car category) (block-category (car (car rest))))
                                    (cons (car (car rest)) (loop (cdr rest))))
                                   (else (loop (cdr rest))))))))
           categories))

    ;; (category . color-hex) for every category that a block can have.
    (define (block-category-colors)
      (map (lambda (category) (cons (car category) (list-ref category 2))) (append categories hidden-categories)))

    ;; Where in the node its body number n is, or #f.
    (define (body-place node n)
      (let ((place (case (car node)
                     ((repeat if-gate if when unless define-function) (+ n 2))
                     ((begin draw) (+ n 1))
                     ((cond) (* 2 (+ n 1)))
                     (else #f))))
        (and place (>= n 0) (< place (length node)) place)))

    (define (node-body node n)
      (let ((place (body-place node n))) (and place (list-ref node place))))

    (define (block-bodies node)
      (let loop ((n 0) (bodies '()))
        (let ((body (node-body node n)))
          (if body (loop (+ n 1) (cons body bodies)) (reverse bodies)))))

    (define (comment? node) (and (pair? node) (eq? (car node) 'comment)))

    (define (->text value)
      (let ((out (open-output-string)))
        (display value out)
        (get-output-string out)))

    ;; A slot as code: text without its quotes, and an expression unless that is long.
    (define (slot-label slot)
      (if (pair? slot) (or (flat slot 40) "...") (->text slot)))

    ;; What a block says: a list of strings and (position kind) slots, where kind is `condition` or `value`, or for slots
    ;; that take no palette block, `choice` or `text`. Only slots that can be edited are there; the rest is text.
    (define (block-parts node)
      (define (text) (->text (car node)))
      (define (all-values)
        (let loop ((rest (cdr node)) (position 1))
          (if (null? rest) '() (cons (list position 'value) (loop (cdr rest) (+ position 1))))))
      (case (car node)
        ((repeat) '("repeat" (1 value) "times"))
        ((if) '("if" (1 condition) "then"))
        ((when unless) (list (text) '(1 condition)))
        ((set-var define set!) (list "set" (->text (cadr node)) "to" '(2 value)))
        ((change-by) (list "change" (->text (cadr node)) "by" '(2 value)))
        ((forward backward turn-right turn-left dot circle goto) (cons (text) (all-values)))
        ((note) (append (list (text) '(1 choice)) (cdr (all-values))))
        ((color drum say) ; (color 255 136 0) is only text
         (cons (text)
               (if (= (length node) 2)
                   (list (list 1 (if (eq? (car node) 'say) 'text 'choice)))
                   (map slot-label (cdr node)))))
        (else
         (list
          (case (car node)
            ((if-gate gate-add cond) (string-append (text) " " (slot-label (cadr node))))
            ((define-function) (string-append "define " (slot-label (cadr node))))
            ((begin) (text))
            ((draw) "again and again")
            ((value) (slot-label (cadr node)))
            ((comment) (string-append ";" (cadr node)))
            ((form dotted vector label label-ref) (slot-label node))
            (else
             (apply string-append (text)
                    (map (lambda (slot) (string-append " " (slot-label slot))) (cdr node)))))))))

    ;; The kind of slots that an operator takes, or #f for one that has no block.
    (define (operand-kind name)
      (case name
        ((and or not) 'condition)
        ((= < > <= >= + - * / random-between) 'value)
        (else #f)))

    ;; What a slot says, in the same way. Positions count from the start of the expression.
    (define (slot-parts slot)
      (let* ((name (and (pair? slot) (eq? (car slot) 'form) (pair? (cdr slot)) (cadr slot)))
             (kind (operand-kind name))
             (count (if kind (- (length slot) 2) 0)))
        (define sign (case name ((*) "x") ((random-between) "random") (else (->text name))))
        (define (between word)
          (let loop ((position 3) (parts (list (list 2 kind))))
            (if (> position (+ count 1))
                (reverse parts)
                (loop (+ position 1) (cons (list position kind) (cons word parts))))))
        (cond ((boolean? slot) (list (if slot "true" "false")))
              ((or (= count 0) (not (flat slot 160))) (list (slot-label slot)))
              ((eq? name 'random-between) (if (= count 2) (cons sign (between "to")) (list (slot-label slot))))
              ((= count 1) (list sign (list 2 kind)))
              ((eq? name 'not) (list (slot-label slot)))
              (else (between sign)))))

    ;; Joins the parts of a node or expression with spaces.
    (define (parts->text parts node)
      (define (slot-text slot)
        (let ((text (parts->text (slot-parts slot) slot)))
          ;; Only an expression inside another one needs parentheses.
          (if (and (pair? slot) (eq? (car node) 'form) (pair? (cdr (slot-parts slot))))
              (string-append "(" text ")")
              text)))
      (let loop ((parts parts) (text "") (space ""))
        (if (null? parts)
            text
            (let ((part (car parts)))
              (loop (cdr parts)
                    (string-append text space (if (string? part) part (slot-text (list-ref node (car part)))))
                    " ")))))

    (define (block-label node) (parts->text (block-parts node) node))

    (define (block-palette-label type)
      (cond ((variable? type) (->text (cadr type)))
            ((block-slot-kind type) (if (eq? type '*) "x" (->text type)))
            (else (case type
                    ((repeat if unless) (->text type))
                    ((if-else) "if / else")
                    ((set-var) "set")
                    ((change-by) "change by")
                    (else (block-label (block-default-node type)))))))

    ;; The name in (quietbook function-catalog) of what a block or palette type does, or #f. `node` is only for a block.
    (define (block-function type . node)
      (cond ((variable? type) #f)
            ((eq? type 'draw) "draw")
            ((and (eq? type 'form) (pair? node) (pair? (cdr (car node))) (symbol? (cadr (car node))))
             (symbol->string (cadr (car node))))
            (else (let ((name (sandbox-name type))) (and name (symbol->string name))))))

    ;; ── Gate table & display labels ──────────────────────────────────────────

    (define (gate-table-entry table key)
      (and (pair? table) (let ((entry (assq key table))) (and (pair? entry) (cdr entry)))))

    (define (gate-table-paths table) (or (gate-table-entry table 'paths) '()))
    (define (gate-table-kinds table) (or (gate-table-entry table 'kinds) '()))

    ;; Walks the program in execution order, assigning IDs 0, 1, ... to gate-add blocks
    ;; and resetting the counter/kind map at each gate-reset. Previous path->id entries
    ;; are retained so earlier gate-add blocks keep their assigned label.
    ;; ponytail: does not count gates that a slot or a general block adds, so labels after those are too low.
    (define (blocks-gate-table blocks)
      (let loop ((rows (block-flatten blocks)) (next-id 0) (paths '()) (kinds '()))
        (if (null? rows)
            (list (cons 'paths (reverse paths))
                  (cons 'kinds (reverse kinds)))
            (let* ((entry (car rows))
                   (path (car entry))
                   (node (list-ref entry 2)))
              (case (car node)
                ((gate-reset) (loop (cdr rows) 0 paths '()))
                ((gate-add)
                 (loop (cdr rows)
                       (+ next-id 1)
                       (cons (cons path next-id) paths)
                       (cons (cons next-id (cadr node)) kinds)))
                (else (loop (cdr rows) next-id paths kinds)))))))

    (define (gate-ref-label id gate-table)
      (let ((entry (assv id (gate-table-kinds gate-table))))
        (if entry
            (string-append "#" (->text id) " " (->text (cdr entry)))
            (string-append "#" (->text id)))))

    (define (pin-name pin)
      (cond ((equal? pin 0) "pin A")
            ((equal? pin 1) "pin B")
            (else (string-append "pin " (->text pin)))))

    (define (block-display-label node path gate-table)
      (case (car node)
        ((gate-add)
         (let ((entry (and path (assoc path (gate-table-paths gate-table)))))
           (if entry
               (string-append "Add #" (->text (cdr entry)) " " (->text (cadr node)))
               (string-append "Add " (->text (cadr node))))))
        ((gate-wire)
         (string-append "Wire "
                        (gate-ref-label (list-ref node 1) gate-table)
                        " -> "
                        (gate-ref-label (list-ref node 2) gate-table)
                        " (" (pin-name (list-ref node 3)) ")"))
        ((gate-set)
         (let ((val (list-ref node 2)))
           (string-append "Set "
                          (gate-ref-label (list-ref node 1) gate-table)
                          " = "
                          (if (and val (not (equal? val 0))) "ON" "OFF"))))
        ((if-gate)
         (string-append "If " (gate-ref-label (list-ref node 1) gate-table) " is ON"))
        (else (block-label node))))

    ;; ── Blocks to code ───────────────────────────────────────────────────────

    (define (escape text)
      (let ((out (open-output-string)))
        (write-char #\" out)
        (string-for-each
         (lambda (c)
           (case c
             ((#\" #\\) (write-char #\\ out) (write-char c out))
             ((#\newline) (write-string "\\n" out))
             ((#\return) (write-string "\\r" out))
             ((#\tab) (write-string "\\t" out))
             (else (write-char c out))))
         text)
        (write-char #\" out)
        (get-output-string out)))

    (define (literal value)
      (if (string? value)
          (escape value)
          (let ((out (open-output-string)))
            (write value out)
            (get-output-string out))))

    ;; A body with the #f that stands for no code at all.
    (define (full-body blocks)
      (if (memv #f (map comment? blocks)) blocks (append blocks '((value #f)))))

    ;; Whether a branch of an if needs (begin ...) around it. A begin block that is alone in a branch gets a second
    ;; begin when it could be mistaken for the branch itself.
    (define (needs-begin? body)
      (and (pair? body)
           (or (pair? (cdr body))
               (comment? (car body))
               (and (eq? (car (car body)) 'begin) (needs-begin? (cadr (car body)))))))

    ;; A branch of an if as one block.
    (define (branch-node body)
      (cond ((null? body) '(value #f))
            ((needs-begin? body) (list 'begin body))
            (else (car body))))

    ;; What goes between the block's parentheses: names, slots, and blocks.
    (define (node-parts node)
      (case (car node)
        ((form) (cdr node))
        ((repeat) (list 'repeat (cadr node) (append '(form lambda (form)) (full-body (list-ref node 2)))))
        ((if) (append (list 'if (cadr node)) (map branch-node (cddr node))))
        ((if-gate)
         (append (list 'if (list 'form 'gate-out (cadr node))) (map (lambda (body) (list 'begin body)) (cddr node))))
        ((when unless) (append (list (car node) (cadr node)) (full-body (list-ref node 2))))
        ((define-function) (append (list 'define (cadr node)) (full-body (list-ref node 2))))
        ((draw) (append '(define (form draw)) (full-body (cadr node))))
        ((begin) (cons 'begin (full-body (cadr node))))
        ((cond)
         (let loop ((rest (cdr node)) (clauses '(cond)))
           (if (null? rest)
               (reverse clauses)
               (loop (cddr rest) (cons (append (list 'form (car rest)) (full-body (cadr rest))) clauses)))))
        ;; A definition may not follow expressions in a body; hoisted-names defines these names instead.
        ((set-var) (cons 'set! (cdr node)))
        ((change-by) (list 'set! (cadr node) (list 'form '+ (cadr node) (list-ref node 2))))
        (else (cons (sandbox-name (car node)) (cdr node)))))

    ;; A dotted list's slots, with the dot as a part of its own.
    (define (dotted-parts node)
      (let ((slots (reverse (cdr node))))
        (reverse (cons (car slots) (cons '(tail-dot) (cdr slots))))))

    ;; The mark for (quote x) and its relatives, or #f. The space keeps , and a name such as @a from becoming ,@
    (define (quote-mark node)
      (and (eq? (car node) 'form)
           (= (length node) 3)
           (case (cadr node)
             ((quote) "'")
             ((quasiquote) "`")
             ((unquote)
              (let ((slot (list-ref node 2)))
                (if (and (symbol? slot) (char=? (string-ref (literal slot) 0) #\@)) ", " ",")))
             ((unquote-splicing) ",@")
             (else #f))))

    (define (label-mark node) (string-append "#" (->text (cadr node)) "="))

    ;; The code for a slot or block on one line, or #f when that takes more than `room` characters or has a comment.
    (define (flat node room)
      (define (after mark node)
        (let ((text (flat node (- room (string-length mark))))) (and text (string-append mark text))))
      (define (parts open parts)
        (let loop ((text open) (space "") (parts parts))
          (if (null? parts)
              (fit (string-append text ")"))
              (let* ((text (string-append text space)) (part (flat (car parts) (- room (string-length text)))))
                (and part (loop (string-append text part) " " (cdr parts)))))))
      (define (fit text) (and (<= (string-length text) room) text))
      (cond ((<= room 0) #f)
            ((not (pair? node)) (fit (literal node)))
            (else
             (case (car node)
               ((comment) #f)
               ((tail-dot) ".")
               ((value) (flat (cadr node) room))
               ((label) (after (label-mark node) (list-ref node 2)))
               ((label-ref) (fit (string-append "#" (->text (cadr node)) "#")))
               ((vector) (parts "#(" (cdr node)))
               ((dotted) (parts "(" (dotted-parts node)))
               (else
                (let ((mark (quote-mark node)))
                  (if mark (after mark (list-ref node 2)) (parts "(" (node-parts node)))))))))

    (define line-width 78)

    ;; Writes a slot or block that starts in this column, over several lines if it does not fit on one.
    (define (put-slot node column out)
      (let ((text (flat node (- line-width column))))
        (cond (text (write-string text out))
              ((pair? node) (put-block node column out))
              (else (write-string (literal node) out)))))

    (define (new-line column out)
      (write-char #\newline out)
      (write-string (make-string column #\space) out))

    ;; Writes each part on a line of its own.
    (define (put-lines nodes column out)
      (for-each (lambda (node) (new-line column out) (put-slot node column out)) nodes))

    ;; Writes a body and `close`, which must not land in a comment.
    (define (put-body body column close out)
      (let ((body (full-body body)))
        (for-each (lambda (node) (new-line column out) (put-block node column out)) body)
        (if (comment? (list-ref body (- (length body) 1))) (new-line column out))
        (write-string close out)))

    (define (put-comment text column out)
      (write-char #\; out)
      (string-for-each
       (lambda (c)
         (cond ((char=? c #\newline) (new-line column out) (write-char #\; out))
               (else (write-char c out))))
       text))

    ;; Writes a block that starts in this column. Bodies always get their own lines.
    (define (put-block node column out)
      (define inner (+ column 2))
      (define (put text) (write-string text out))
      ;; Writes (name slot, and leaves the parenthesis open.
      (define (put-start name slot)
        (put "(") (put name) (put " ")
        (put-slot slot (+ column (string-length name) 2) out))
      (define (put-mark mark slot)
        (put mark)
        (put-slot slot (+ column (string-length mark)) out))
      (define (put-parts open parts)
        (put open)
        (cond ((null? parts) #t)
              ((and (symbol? (car parts)) (pair? (cdr parts)))
               (let ((name (literal (car parts))))
                 (put name) (put " ")
                 (put-slot (cadr parts) (+ column (string-length open) (string-length name) 1) out)
                 (put-lines (cddr parts) inner out)))
              (else
               (let ((column (+ column (string-length open))))
                 (put-slot (car parts) column out)
                 (put-lines (cdr parts) column out))))
        (put ")"))
      (case (car node)
        ((comment) (put-comment (cadr node) column out))
        ((repeat)
         (put-start "repeat" (cadr node))
         (put " (lambda ()")
         (put-body (list-ref node 2) inner "))" out))
        ((when unless)
         (put-start (->text (car node)) (cadr node))
         (put-body (list-ref node 2) inner ")" out))
        ((define-function)
         (put-start "define" (cadr node))
         (put-body (list-ref node 2) inner ")" out))
        ((draw)
         (put "(define (draw)")
         (put-body (cadr node) inner ")" out))
        ((begin)
         (put "(begin")
         (put-body (cadr node) inner ")" out))
        ((if-gate)
         (put-start "if" (list 'form 'gate-out (cadr node)))
         (for-each (lambda (body) (new-line inner out) (put-block (list 'begin body) inner out)) (cddr node))
         (put ")"))
        ((cond)
         (put "(cond")
         (let loop ((rest (cdr node)))
           (unless (null? rest)
             (new-line inner out)
             (put "(")
             (put-slot (car rest) (+ inner 1) out)
             (put-body (cadr rest) (+ inner 2) ")" out)
             (loop (cddr rest))))
         (put ")"))
        (else
         (let ((text (flat node (- line-width column))) (mark (quote-mark node)))
           (cond (text (put text))
                 (mark (put-mark mark (list-ref node 2)))
                 (else
                  (case (car node)
                    ((value) (put-slot (cadr node) column out))
                    ((label) (put-mark (label-mark node) (list-ref node 2)))
                    ((vector) (put-parts "#(" (cdr node)))
                    ((dotted) (put-parts "(" (dotted-parts node)))
                    ((if)
                     (put-start "if" (cadr node))
                     (for-each (lambda (body) (new-line inner out) (put-block (branch-node body) inner out))
                               (cddr node))
                     (put ")"))
                    (else (put-parts "(" (node-parts node))))))))))

    ;; Variables that a set-var inside a body, or a change-by, uses with no top-level set-var before it, in order.
    (define (hoisted-names blocks)
      (let loop ((rows (block-flatten blocks)) (defined '()) (hoisted '()))
        (if (null? rows)
            (reverse hoisted)
            (let ((depth (cadr (car rows))) (node (list-ref (car rows) 2)))
              (cond ((or (not (memq (car node) '(set-var change-by))) (member (cadr node) defined))
                     (loop (cdr rows) defined hoisted))
                    ((and (= depth 0) (eq? (car node) 'set-var))
                     (loop (cdr rows) (cons (cadr node) defined) hoisted))
                    (else (loop (cdr rows) (cons (cadr node) defined) (cons (cadr node) hoisted))))))))

    ;; The names of the variables that the program sets, in order, without those that only a function defines.
    (define (blocks-variables blocks)
      (let loop ((rows (block-flatten blocks)) (names '()))
        (if (null? rows)
            (reverse names)
            (let ((node (list-ref (car rows) 2)))
              (loop (cdr rows)
                    (if (and (memq (car node) '(set-var change-by set!)) (not (memq (cadr node) names)))
                        (cons (cadr node) names)
                        names))))))

    (define empty-program '(comment "; Add a block to begin!"))

    (define (blocks->scheme-string blocks)
      (let ((out (open-output-string)))
        (for-each
         (lambda (node)
           (put-block (if (eq? (car node) 'set-var) (cons 'define (cdr node)) node) 0 out)
           (newline out))
         (append (map (lambda (name) (list 'define name 0)) (hoisted-names blocks))
                 (if (null? blocks) (list empty-program) blocks)))
        (get-output-string out)))

    ;; ── Code to blocks ───────────────────────────────────────────────────────

    (define aliases
      (map (lambda (pair) (cons (string->symbol (car pair)) (string->symbol (cdr pair)))) scheme-builtin-aliases))

    ;; What the parts of a form mean. A shape is one of:
    ;;   0            code
    ;;   1, 2, ...    data inside that many quasiquotes
    ;;   quote        data
    ;;   bind         names that the form gives a meaning to, and their patterns
    ;;   (shape ...)  a list whose items have these shapes; the last one is for all the rest
    ;; Each entry is a form's name and the shapes of what follows it. Every other form holds code.
    (define form-shapes
      '((quote quote)
        (quasiquote 1)
        (lambda bind 0)
        (define bind 0)
        (define-values bind 0)
        (define-syntax bind 0)
        (define-record-type bind)
        (set! bind 0)
        (let ((bind 0)) 0)
        (let* ((bind 0)) 0)
        (letrec ((bind 0)) 0)
        (letrec* ((bind 0)) 0)
        (let-values ((bind 0)) 0)
        (let*-values ((bind 0)) 0)
        (let-syntax ((bind 0)) 0)
        (letrec-syntax ((bind 0)) 0)
        (parameterize ((bind 0)) 0)
        (do ((bind 0)) (0) 0)
        (case 0 (quote 0))
        (cond (0))
        (case-lambda (bind 0))
        (guard (bind (0)) 0)
        (syntax-rules quote)
        (import quote)
        (define-library quote)
        (cond-expand quote)))

    (define (forms items)
      (let loop ((items items) (done '()))
        (cond ((null? items) (reverse done))
              ((comment? (car items)) (loop (cdr items) done))
              (else (loop (cdr items) (cons (car items) done))))))

    (define (name-node? node) (and (eq? (car node) 'atom) (symbol? (cadr node))))
    (define (list-node? node) (eq? (car node) 'list))

    ;; The name that a list starts with, or #f.
    (define (head-name node)
      (let ((parts (if (list-node? node) (forms (cdr node)) '())))
        (and (pair? parts) (name-node? (car parts)) (cadr (car parts)))))

    (define (id-node? node) (and (eq? (car node) 'atom) (exact-integer? (cadr node)) (>= (cadr node) 0)))

    ;; The id in (gate-out id) when it is a plain number, or else #f.
    (define (gate-out-id node)
      (and (eq? (head-name node) 'gate-out)
           (let ((parts (forms (cdr node))))
             (and (= (length parts) 2) (id-node? (cadr parts)) (cadr (cadr parts))))))

    ;; Whether these are exactly the arguments that the palette's gate block of this type has.
    (define (gate-arguments? type parts)
      (let ((values (map (lambda (part) (and (eq? (car part) 'atom) (cadr part))) parts)))
        (and (= (length parts) (length (cdr (block-default-node type))))
             (case type
               ((gate-add)
                (and (member (car values) (cddr (type-tweak type)))
                     (exact-integer? (cadr values))
                     (exact-integer? (list-ref values 2))))
               ((gate-wire) (and (id-node? (car parts)) (id-node? (cadr parts)) (memv (list-ref values 2) '(0 1))))
               ((gate-set) (and (id-node? (car parts)) (eq? (car (cadr parts)) 'atom) (boolean? (cadr values))))
               ((gate-tick) (id-node? (car parts)))
               (else #t)))))

    ;; The type of the turtle, sound, or gate block for a call to `name`, or #f.
    (define (call-type name parts)
      (let ((type (if (eq? name 'gate-reset!) 'gate-reset name)))
        (cond ((memq type '(gate-reset gate-add gate-wire gate-set gate-tick))
               (and (not (eq? name 'gate-reset)) (gate-arguments? type parts) type))
              ((memq type '(forward backward turn-right turn-left color pen-down pen-up dot circle clear home goto
                            note drum say))
               (and (>= (length parts) (length (cdr (block-default-node type)))) type))
              (else #f))))

    ;; Turns nodes from (quietbook code-reader) into (blocks . names-the-program-binds). An alias stays as it is when
    ;; it, or the name it stands for, is one of `bound`.
    ;; Calls (made block origin) for each block that is not a comment, where origin is its node, or a block made earlier.
    ;; ponytail: a program's own macros are not expanded, so a name that only such a macro binds is not found.
    (define (convert nodes bound made)
      (define floating '()) ; comments to go before the block being made, last one first
      (define names '())
      (define variables '()) ; defined at the top so far

      (define (float! node) (set! floating (cons node floating)))
      (define (float-comments! items) (for-each (lambda (item) (if (comment? item) (float! item))) items))

      ;; The items after the first n forms. The comments among those forms float.
      (define (after items n)
        (cond ((= n 0) items)
              ((comment? (car items)) (float! (car items)) (after (cdr items) n))
              (else (after (cdr items) (- n 1)))))

      (define (canonical name)
        (let ((alias (assq name aliases)))
          (if (and alias (not (memq name bound)) (not (memq (cdr alias) bound))) (cdr alias) name)))

      (define (slots items shapes)
        (let loop ((items items) (shapes shapes) (done '()))
          (cond ((null? items) (reverse done))
                ((comment? (car items)) (float! (car items)) (loop (cdr items) shapes done))
                (else
                 (let ((slot (slot (car items) (car shapes))))
                   (loop (cdr items) (if (null? (cdr shapes)) shapes (cdr shapes)) (cons slot done)))))))

      (define (slot node shape)
        (define (all type shape) (cons type (slots (cdr node) (list shape))))
        (case (car node)
          ((atom)
           (let ((value (cadr node)))
             (if (and (eq? shape 'bind) (symbol? value)) (set! names (cons value names)))
             (if (pair? value) (cons 'form value) value))) ; #:name reads as (quote #:name)
          ((list)
           (cond ((pair? shape) (cons 'form (slots (cdr node) shape)))
                 ((eqv? shape 0) (code node))
                 ((integer? shape) (quasi node shape))
                 (else (all 'form shape))))
          ((dotted) (all 'dotted (if (or (pair? shape) (eqv? shape 0)) 'bind shape)))
          ((vector) (all 'vector (if (or (pair? shape) (eqv? shape 0)) 'quote shape)))
          ((bytes) (apply bytevector (slots (cdr node) '(quote))))
          ((label) (append (list 'label (cadr node)) (slots (cddr node) (list shape))))
          (else node))) ; label-ref

      (define (quasi node level)
        (let ((level (if (= (length (forms (cdr node))) 2)
                         (case (head-name node)
                           ((unquote unquote-splicing) (- level 1))
                           ((quasiquote) (+ level 1))
                           (else level))
                         level)))
          (cons 'form (slots (cdr node) (list 'quote level)))))

      ;; A block, or one or more with comments first.
      (define (statement node)
        (if (comment? node)
            (list node)
            (let ((outer floating))
              (set! floating '())
              (let* ((block (as-block node))
                     (blocks (reverse (cons block floating))))
                (set! floating outer)
                blocks))))

      (define (as-block node)
        (let* ((slot (slot node 0)) (block (if (pair? slot) slot (list 'value slot))))
          (made block node)
          block))

      (define (statements items)
        (let loop ((items items) (done '()))
          (if (null? items)
              (reverse done)
              (loop (cdr items) (append (reverse (statement (car items))) done)))))

      (define (body items)
        (let ((blocks (statements items)))
          (if (equal? (forms blocks) '((value #f)))
              (let loop ((rest blocks) (done '()))
                (cond ((null? rest) (reverse done))
                      ((comment? (car rest)) (loop (cdr rest) (cons (car rest) done)))
                      (else (loop (cdr rest) done))))
              blocks)))

      ;; A branch of an if. Undoes branch-node.
      (define (branch node)
        (let ((block (as-block node)))
          (cond ((equal? block '(value #f)) '())
                ((and (eq? (car block) 'begin) (needs-begin? (cadr block))) (cadr block))
                (else (list block)))))

      (define (code node)
        (let* ((items (cdr node)) (parts (forms items)) (count (length parts)) (head (head-name node)))
          (define (part n) (list-ref parts n))
          (define (thunk? node)
            (and (eq? (head-name node) 'lambda)
                 (let ((parts (forms (cdr node))))
                   (and (>= (length parts) 3) (list-node? (cadr parts)) (null? (forms (cdr (cadr parts))))))))
          (define (clause? node)
            (and (list-node? node)
                 (let ((parts (forms (cdr node)))) (and (>= (length parts) 2) (not (equal? (cadr parts) '(atom =>)))))))
          (define (general)
            (let ((name (canonical head))
                  (shapes (cond ((assq head form-shapes) => cdr) (else '(0)))))
              (append (list 'form name)
                      (slots (after items 1)
                             ;; (let name bindings body ...)
                             (if (and (eq? head 'let) (> count 1) (name-node? (part 1))) (cons 'bind shapes) shapes)))))
          (if (not head)
              (cons 'form (slots items '(0)))
              (case head
                ((repeat)
                 (if (and (= count 3) (thunk? (part 2)))
                     (let ((times (slot (part 1) 0)) (thunk (cdr (part 2))))
                       (float-comments! items)
                       (let ((rest (after thunk 2)))
                         (float-comments! (cdr (cadr (forms thunk))))
                         (list 'repeat times (body rest))))
                     (general)))
                ((if)
                 (cond ((not (<= 3 count 4)) (general))
                       ((and (= count 4)
                             (gate-out-id (part 1))
                             (gate-branch? (part 2))
                             (gate-branch? (part 3)))
                        (float-comments! items)
                        (float-comments! (cdr (part 1)))
                        (let* ((yes (body (after (cdr (part 2)) 1))) (no (body (after (cdr (part 3)) 1))))
                          (list 'if-gate (gate-out-id (part 1)) yes no)))
                       (else
                        (float-comments! items)
                        (let* ((test (slot (part 1) 0)) (yes (branch (part 2))))
                          (append (list 'if test yes) (if (= count 4) (list (branch (part 3))) '()))))))
                ((when unless)
                 (if (>= count 3)
                     (let* ((rest (after items 2)) (test (slot (part 1) 0)))
                       (list head test (body rest)))
                     (general)))
                ((begin) (if (>= count 2) (list 'begin (body (after items 1))) (general)))
                ((cond)
                 (if (and (>= count 2) (not (memv #f (map clause? (cdr parts)))))
                     (let loop ((clauses (cdr parts)) (done '(cond)))
                       (if (null? clauses)
                           (begin (float-comments! items) (reverse done))
                           (let* ((clause (cdr (car clauses)))
                                  (rest (after clause 1))
                                  (test (slot (car (forms clause)) 0)))
                             (loop (cdr clauses) (cons (body rest) (cons test done))))))
                     (general)))
                ((define)
                 (cond ((and (= count 3) (name-node? (part 1))) (cons 'define (slots (after items 1) '(bind 0))))
                       ((and (>= count 3) (memq (car (part 1)) '(list dotted)) (pair? (forms (cdr (part 1)))))
                        (let* ((rest (after items 2)) (signature (slot (part 1) 'bind)))
                          (if (equal? signature '(form draw))
                              (list 'draw (body rest))
                              (list 'define-function signature (body rest)))))
                       (else (general))))
                ((set!)
                 (if (and (= count 3) (name-node? (part 1)))
                     (let* ((slots (slots (after items 1) '(bind 0))) (name (car slots)) (value (cadr slots)))
                       (if (and (memq name variables)
                                (pair? value)
                                (= (length value) 4)
                                (equal? (list-tail (reverse value) 1) (list name '+ 'form)))
                           (list 'change-by name (list-ref value 3))
                           (cons 'set! slots)))
                     (general)))
                (else
                 (let ((type (call-type (canonical head) (cdr parts))))
                   (if type (cons type (slots (after items 1) '(0))) (general))))))))

      (define (gate-branch? node)
        (and (eq? (head-name node) 'begin) (pair? (cdr (forms (cdr node))))))

      (define (top-level block)
        (cond ((eq? (car block) 'define)
               (set! variables (cons (cadr block) variables))
               (let ((new (cons 'set-var (cdr block))))
                 (made new block)
                 new))
              (else block)))

      (let loop ((nodes nodes) (blocks '()))
        (if (null? nodes)
            (cons (reverse blocks) names)
            (loop (cdr nodes) (append (reverse (map top-level (statement (car nodes)))) blocks)))))

    ;; The blocks for a program's text, or an error; see blocks-error?. Its line and column count from 1. Never runs the
    ;; text.
    (define (scheme-string->blocks text)
      (let ((nodes (code->nodes text)))
        (if (code-error? nodes)
            nodes
            (let ((blocks (nodes->blocks nodes (lambda (block origin) #f))))
              (if (equal? blocks (list empty-program)) '() blocks)))))

    (define (nodes->blocks nodes made)
      (car (convert nodes (cdr (convert nodes '() (lambda (block origin) #f))) made)))

    ;; Where each block starts and ends in a program's text, as (start . end), counting characters from 0, in the order
    ;; of block-flatten. '() when the text cannot be read.
    (define (block-places text)
      (define places '()) ; (node start . end)
      (define origins '()) ; (block . origin)
      (let ((nodes (code->nodes text (lambda (node start end) (set! places (cons (cons node (cons start end)) places))))))
        (define (origin block)
          (let ((entry (assq block origins))) (if entry (origin (cdr entry)) block)))
        (if (code-error? nodes)
            '()
            (let ((blocks (nodes->blocks nodes
                                         (lambda (block from)
                                           (unless (eq? block from) (set! origins (cons (cons block from) origins)))))))
              (map (lambda (row) (cdr (assq (origin (list-ref row 2)) places))) (block-flatten blocks))))))

    ;; Which part of its text each block of a program is, as (path start end), in the order of block-flatten. `text` is
    ;; what the blocks came from, or what blocks->scheme-string made of them. That can begin with lines that have no
    ;; block, for the variables it defines, or for a program with no blocks.
    (define (text-spans text blocks)
      (let* ((places (block-places text)) (rows (block-flatten blocks)) (extra (- (length places) (length rows))))
        (if (< extra 0)
            '()
            (map (lambda (row place) (list (car row) (car place) (cdr place))) rows (list-tail places extra)))))

    ;; Returns two values: the code for a program, and which part of it each block is, as in text-spans.
    (define (compile-blocks blocks)
      (let ((code (blocks->scheme-string blocks))) (values code (text-spans code blocks))))

    ;; The row of the last block to start at or before `index`, or 0.
    (define (spans-row-at spans index)
      (let loop ((rest spans) (row 0) (best 0) (best-start -1))
        (cond ((null? rest) best)
              ((<= best-start (cadr (car rest)) index) (loop (cdr rest) (+ row 1) row (cadr (car rest))))
              (else (loop (cdr rest) (+ row 1) best best-start)))))

    ;; The path of the innermost block that holds the text from `start` to `end`, or #f.
    (define (spans-path-at spans start end)
      (let loop ((rest spans) (path #f)) ; what is inside a block comes after it
        (cond ((null? rest) path)
              ((<= (cadr (car rest)) start end (list-ref (car rest) 2)) (loop (cdr rest) (car (car rest))))
              (else (loop (cdr rest) path)))))

    ;; ── Editors ──────────────────────────────────────────────────────────────

    ;; One (path depth node) per block, in the order they appear on screen.
    (define (block-flatten blocks)
      (define rows '()) ; last one first
      (let walk ((blocks blocks) (prefix '()) (depth 0))
        (let loop ((rest blocks) (position 0))
          (unless (null? rest)
            (let ((node (car rest)) (path (append prefix (list position))))
              (set! rows (cons (list path depth node) rows))
              (let body-loop ((bodies (block-bodies node)) (body 0))
                (unless (null? bodies)
                  (walk (car bodies) (append path (list body)) (+ depth 1))
                  (body-loop (cdr bodies) (+ body 1))))
              (loop (cdr rest) (+ position 1))))))
      (reverse rows))

    (define (index->path blocks index)
      (if (pair? index)
          index
          (let ((rows (block-flatten blocks)))
            (cond ((< index 0) (list index))
                  ((< index (length rows)) (car (list-ref rows index)))
                  (else (list (length blocks)))))))

    ;; Replaces item i with (change item); any other i changes nothing.
    (define (update-nth items i change)
      (cond ((null? items) '())
            ((= i 0) (cons (change (car items)) (cdr items)))
            (else (cons (car items) (update-nth (cdr items) (- i 1) change)))))

    ;; Replaces the body that the path ends in with (change body position).
    (define (edit blocks index change)
      (let walk ((blocks blocks) (path (index->path blocks index)))
        (if (null? (cdr path))
            (change blocks (car path))
            (update-nth
             blocks
             (car path)
             (lambda (node)
               (let ((place (body-place node (cadr path))))
                 (if place
                     (update-nth node place (lambda (body) (walk body (cddr path))))
                     node)))))))

    (define (blocks-insert blocks index node)
      (edit blocks index
            (lambda (body i)
              (let loop ((rest body) (i i))
                (if (or (null? rest) (<= i 0))
                    (cons node rest)
                    (cons (car rest) (loop (cdr rest) (- i 1))))))))

    (define (blocks-delete blocks index)
      (edit blocks index
            (lambda (body i)
              (let loop ((rest body) (i i))
                (cond ((null? rest) '())
                      ((= i 0) (cdr rest))
                      (else (cons (car rest) (loop (cdr rest) (- i 1)))))))))

    ;; Swaps items i and i + 1 when both exist.
    (define (swap-next body i)
      (cond ((or (null? body) (null? (cdr body))) body)
            ((= i 0) (cons (cadr body) (cons (car body) (cddr body))))
            (else (cons (car body) (swap-next (cdr body) (- i 1))))))

    ;; Blocks move among their neighbors and stay inside the body that holds them.
    (define (blocks-move-up blocks index)
      (edit blocks index (lambda (body i) (swap-next body (- i 1)))))

    (define (blocks-move-down blocks index)
      (edit blocks index swap-next))

    (define max-move-depth 8)

    (define (valid-path-shape? path)
      (and (pair? path)
           (odd? (length path))
           (let loop ((rest path))
             (cond ((null? rest) #t)
                   ((and (exact-integer? (car rest)) (>= (car rest) 0)) (loop (cdr rest)))
                   (else #f)))))

    (define (block-at-path blocks path)
      (and (valid-path-shape? path)
           (let walk ((bs blocks) (p path))
             (let ((i (car p)))
               (cond ((>= i (length bs)) #f)
                     ((null? (cdr p)) (list-ref bs i))
                     (else
                      (let ((body (node-body (list-ref bs i) (cadr p))))
                        (and body (walk body (cddr p))))))))))

    (define (valid-insert-path? blocks path)
      (and (valid-path-shape? path)
           (let walk ((bs blocks) (p path))
             (let ((i (car p)))
               (cond ((null? (cdr p)) (<= i (length bs)))
                     ((>= i (length bs)) #f)
                     (else
                      (let ((body (node-body (list-ref bs i) (cadr p))))
                        (and body (walk body (cddr p))))))))))

    (define (path-prefix? prefix path)
      (cond ((null? prefix) #t)
            ((null? path) #f)
            ((equal? (car prefix) (car path)) (path-prefix? (cdr prefix) (cdr path)))
            (else #f)))

    (define (list-prefix-n? a b n)
      (cond ((<= n 0) #t)
            ((or (null? a) (null? b)) #f)
            ((equal? (car a) (car b)) (list-prefix-n? (cdr a) (cdr b) (- n 1)))
            (else #f)))

    ;; How many levels of blocks a block holds.
    (define (block-height node)
      (let body-loop ((bodies (block-bodies node)) (best 0))
        (if (null? bodies)
            best
            (let child-loop ((children (car bodies)) (best best))
              (if (null? children)
                  (body-loop (cdr bodies) best)
                  (child-loop (cdr children)
                              (max best (+ 1 (block-height (car children))))))))))

    ;; When removing `from`, any path sharing the same parent whose sibling index at that
    ;; level is strictly greater than `from`'s sibling index shifts down by 1.
    (define (adjust-path-after-remove from to)
      (let ((parent-len (- (length from) 1)))
        (if (and (>= (length to) (length from))
                 (list-prefix-n? from to parent-len))
            (let ((from-idx (list-ref from parent-len))
                  (to-idx (list-ref to parent-len)))
              (if (> to-idx from-idx)
                  (update-nth to parent-len (lambda (v) (- v 1)))
                  to))
            to)))

    ;; Moves the block (and subtree) at from-path to insertion path to-path in one pure
    ;; operation, refusing moves into itself/its own descendants or exceeding max depth.
    (define (blocks-move-to blocks from-path to-path . opt-max-depth)
      (let* ((limit (if (pair? opt-max-depth) (car opt-max-depth) max-move-depth))
             (from (index->path blocks from-path))
             (to (index->path blocks to-path))
             (node (block-at-path blocks from)))
        (if (or (not node)
                (not (valid-insert-path? blocks to))
                (path-prefix? from to))
            blocks
            (let* ((adjusted-to (adjust-path-after-remove from to))
                   (target-depth (quotient (- (length adjusted-to) 1) 2)))
              (if (> (+ target-depth (block-height node)) limit)
                  blocks
                  (blocks-insert (blocks-delete blocks from) adjusted-to node))))))

    (define (cycle choices value dir)
      (let* ((count (length choices))
             (found (member value choices)))
        (list-ref choices
                  (cond (found (modulo (+ (- count (length found)) dir) count))
                        ((> dir 0) 0)
                        (else (- count 1))))))

    (define (apply-tweak node tweak dir)
      (if (not tweak)
          node
          (update-nth
           node
           (car tweak)
           (lambda (value)
             (let ((spec (cddr tweak)))
               (cond ((or (pair? value) (symbol? value)) value) ; an expression or a name
                     ((eq? (cadr tweak) 'choices) (cycle spec value dir))
                     ((number? value)
                      (max (list-ref spec 1) (min (list-ref spec 2) (+ value (* dir (car spec))))))
                     (else value)))))))

    (define (tweak-node node dir)
      (apply-tweak node (type-tweak (car node)) dir))

    ;; Changes a block's main argument one step up (dir 1) or down (dir -1).
    (define (blocks-tweak-param blocks index dir)
      (edit blocks index
            (lambda (body i) (update-nth body i (lambda (node) (tweak-node node dir))))))

    ;; Whether a slot path leads somewhere in a node or expression.
    (define (slot-there? node slot-path)
      (or (null? slot-path)
          (and (pair? node)
               (< 0 (car slot-path) (length node))
               (slot-there? (list-ref node (car slot-path)) (cdr slot-path)))))

    ;; What a slot holds, or #f when it does not exist.
    (define (blocks-slot-ref blocks index slot-path)
      (let ((node (block-at-path blocks (index->path blocks index))))
        (and (slot-there? node slot-path)
             (let loop ((slot node) (path slot-path))
               (if (null? path) slot (loop (list-ref slot (car path)) (cdr path)))))))

    ;; Replaces what a slot holds with (change block-type contents).
    (define (edit-slot blocks index slot-path change)
      (edit blocks index
            (lambda (body i)
              (update-nth body i
                          (lambda (node)
                            (if (slot-there? node slot-path)
                                (let walk ((slot node) (path slot-path))
                                  (if (null? path)
                                      (change node slot)
                                      (update-nth slot (car path) (lambda (inner) (walk inner (cdr path))))))
                                node))))))

    (define (blocks-set-slot blocks index slot-path value)
      (edit-slot blocks index slot-path (lambda (node old) value)))

    ;; Puts back what a new block has in the slot. In an expression that is true for a question, and 1 for a number.
    (define (blocks-clear-slot blocks index slot-path)
      (edit-slot blocks index slot-path
                 (lambda (node old)
                   (if (null? (cdr slot-path))
                       (list-ref (block-default-node (car node)) (car slot-path))
                       (let ((expression (slot-holder node slot-path)))
                         (if (eq? (operand-kind (cadr expression)) 'condition) #t 1))))))

    ;; The expression that holds the slot at this path.
    (define (slot-holder node slot-path)
      (if (null? (cdr slot-path)) node (slot-holder (list-ref node (car slot-path)) (cdr slot-path))))

    ;; What a slot of a block takes, (range step low high) or (choices value ...), or #f when nothing limits it.
    (define (block-slot-spec node slot-path)
      (let ((tweak (type-tweak (car node))))
        (and tweak (equal? slot-path (list (car tweak))) (cdr tweak))))

    ;; Changes a number, a true or false, or one of a few choices in a slot one step up (dir 1) or down (dir -1), and
    ;; nothing else.
    (define (blocks-tweak-slot blocks index slot-path dir)
      (edit-slot blocks index slot-path
                 (lambda (node old)
                   (cond ((boolean? old) (not old))
                         ((block-slot-spec node slot-path) (list-ref (tweak-node node dir) (car slot-path)))
                         ((number? old) (+ old dir))
                         (else old)))))

    ;; ── Starters ─────────────────────────────────────────────────────────────

    ;; A list of (name description blocks).
    (define (block-starters)
      '(("Square" "Draw four equal sides."
         ((clear)
          (color "teal")
          (repeat 4 ((forward 80) (turn-right 90)))))
        ("Rainbow Star" "Draw a star with five colors."
         ((clear)
          (color "coral") (forward 120) (turn-right 144)
          (color "gold") (forward 120) (turn-right 144)
          (color "sage") (forward 120) (turn-right 144)
          (color "sky") (forward 120) (turn-right 144)
          (color "plum") (forward 120) (turn-right 144)))
        ("Drum & Melody" "Play a small song twice."
         ((repeat 2 ((drum "bongo") (note "c4") (note "e4") (note "g4") (say "yay")))))
        ("Two Colors" "Change color halfway around."
         ((clear)
          (set-var step 0)
          (repeat 12
                  ((if (form > step 5) ((color "coral")) ((color "teal")))
                   (forward 40)
                   (turn-right 30)
                   (change-by step 1)))))
        ("Spiral" "Spin colored arcs and circles around the middle."
         ((clear)
          (repeat 6
                  ((color "indigo")
                   (repeat 6 ((forward 30) (turn-right 30)))
                   (color "coral")
                   (circle 24)
                   (color "gold")
                   (dot 6)
                   (turn-left 120)))))
        ("Merry-Go-Round" "Turn a ring of dots again and again."
         ((set-var turned 0)
          (draw ((change-by turned 3)
                 (turn-right turned)
                 (pen-up)
                 (repeat 6
                         ((forward 80)
                          (color "coral")
                          (dot 14)
                          (backward 80)
                          (turn-right 60)))))))))))
