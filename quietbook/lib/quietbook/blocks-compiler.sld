;;; (quietbook blocks-compiler): visual blocks as plain lists, and their translation to Scheme.
;;;
;;; A block is (type argument ...). Two types hold other blocks in bodies:
;;;   (repeat N (block ...))  and  (if-gate ID (then-block ...) (else-block ...))
;;;
;;; Every editor takes an index that is either a row of (block-flatten blocks) or a path. A path is
;;; (position), or (position body position ...) inside a holder, where body is 0, or 1 for an else branch.
;;; Only a path can name the end of a body, or an empty one, for blocks-insert.
;;;
;;; Nothing here changes its arguments. An index that names no block leaves the program as it was, except that
;;; blocks-insert then adds at the nearest end.
(define-library (quietbook blocks-compiler)
  (export
    blocks->scheme-string
    block-palette-categories
    block-default-node
    block-category
    block-label
    block-display-label
    blocks-gate-table
    block-flatten
    blocks-insert
    blocks-delete
    blocks-move-up
    blocks-move-down
    blocks-move-to
    blocks-tweak-param
    blocks-tweak-arg
    block-starters)

  (import (scheme base)
          (scheme write))

  (begin
    ;; ── Block types ──────────────────────────────────────────────────────────

    (define categories
      '((motion "Motion / Art" "#3d6b66")
        (music "Music / Sound" "#c46d45")
        (control "Control" "#b8892c")
        (logic "Logic Gates" "#6c5b7b")))

    ;; (default-node category sandbox-name tweak), in palette order. A tweak names the argument that
    ;; blocks-tweak-param changes: (position range step low high) or (position choices value ...).
    (define block-types
      '(((forward 60) motion forward (1 range 10 10 300))
        ((backward 60) motion backward (1 range 10 10 300))
        ((turn-right 90) motion turn-right (1 range 15 15 180))
        ((turn-left 90) motion turn-left (1 range 15 15 180))
        ((color "teal") motion color
         (1 choices "teal" "terracotta" "plum" "ochre" "sage" "sky" "coral" "gold" "indigo" "ink"))
        ((pen-down) motion pen-down #f)
        ((pen-up) motion pen-up #f)
        ((dot 10) motion dot (1 range 2 2 60))
        ((circle 36) motion circle (1 range 6 6 160))
        ((clear) motion clear #f)
        ((note "c4") music note (1 choices "c4" "d4" "e4" "g4" "a4" "c5" "d5" "e5"))
        ((drum "bongo") music drum (1 choices "kick" "snare" "hihat" "bongo" "woodblock" "chime"))
        ((say "hello") music say (1 choices "hello" "quietbook" "ta-da" "star" "beep" "wow"))
        ((repeat 4 ()) control repeat (1 range 1 1 24))
        ((if-gate 0 () ()) control if (1 range 1 0 127)) ; the sandbox holds 128 gates
        ((set-var step 20) control define (2 range 5 0 300))
        ((gate-reset) logic gate-reset! #f)
        ((gate-add "AND" 0 0) logic gate-add (1 choices "INPUT" "OUTPUT" "NOT" "AND" "OR" "XOR" "NAND"))
        ((gate-wire 0 1 0) logic gate-wire (3 choices 0 1))
        ((gate-set 0 #t) logic gate-set (2 choices #t #f))
        ((gate-tick 1) logic gate-tick (1 range 1 1 16))))

    (define (find-type type)
      (let loop ((rest block-types))
        (cond ((null? rest) (error "There is no block of this type" type))
              ((eq? type (car (car (car rest)))) (car rest))
              (else (loop (cdr rest))))))

    (define (block-default-node type) (car (find-type type)))
    (define (block-category type) (list-ref (find-type type) 1))
    (define (sandbox-name type) (list-ref (find-type type) 2))
    (define (type-tweak type) (list-ref (find-type type) 3))

    ;; A list of (category label color-hex block-types).
    (define (block-palette-categories)
      (map (lambda (category)
             (append category
                     (list (let loop ((rest block-types))
                             (cond ((null? rest) '())
                                   ((eq? (car category) (list-ref (car rest) 1))
                                    (cons (car (car (car rest))) (loop (cdr rest))))
                                   (else (loop (cdr rest))))))))
           categories))

    (define (holder? node) (memq (car node) '(repeat if-gate)))
    (define (block-bodies node) (if (holder? node) (cddr node) '()))

    (define (->text value)
      (let ((out (open-output-string)))
        (display value out)
        (get-output-string out)))

    (define (block-label node)
      (case (car node)
        ((repeat) (string-append "repeat " (->text (cadr node)) "x"))
        ((if-gate gate-add) (string-append (->text (car node)) " " (->text (cadr node))))
        (else
         (let loop ((label (->text (car node))) (args (cdr node)))
           (if (null? args)
               label
               (loop (string-append label " " (->text (car args))) (cdr args)))))))

    ;; ── Gate table & display labels ──────────────────────────────────────────

    (define (gate-table-entry table key)
      (and (pair? table) (let ((entry (assq key table))) (and (pair? entry) (cdr entry)))))

    (define (gate-table-paths table) (or (gate-table-entry table 'paths) '()))
    (define (gate-table-kinds table) (or (gate-table-entry table 'kinds) '()))

    ;; Walks the program in execution order, assigning IDs 0, 1, ... to gate-add blocks
    ;; and resetting the counter/kind map at each gate-reset. Previous path->id entries
    ;; are retained so earlier gate-add blocks keep their assigned label.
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

    ;; ── Compiler ─────────────────────────────────────────────────────────────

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

    (define (call name args)
      (let loop ((text (string-append "(" (->text name))) (args args))
        (if (null? args)
            (string-append text ")")
            (loop (string-append text " " (literal (car args))) (cdr args)))))

    (define (compile-body blocks indent)
      (if (null? blocks)
          (string-append indent "#f")
          (let loop ((text (compile-block (car blocks) indent)) (rest (cdr blocks)))
            (if (null? rest)
                text
                (loop (string-append text "\n" (compile-block (car rest) indent)) (cdr rest))))))

    (define (compile-block node indent)
      (let ((type (car node))
            (inner (string-append indent "  ")))
        (string-append
         indent
         (case type
           ((repeat)
            (string-append "(repeat " (literal (cadr node)) " (lambda ()\n"
                           (compile-body (list-ref node 2) inner) "))"))
           ((if-gate)
            (let ((branch (lambda (blocks)
                            (string-append "\n" inner "(begin\n"
                                           (compile-body blocks (string-append inner "  ")) ")"))))
              (string-append "(if " (call 'gate-out (list (cadr node)))
                             (branch (list-ref node 2)) (branch (list-ref node 3)) ")")))
           ;; A definition may not follow expressions in a body; hoisted-names defines these names instead.
           ((set-var) (call (if (string=? indent "") 'define 'set!) (cdr node)))
           (else (call (sandbox-name type) (cdr node)))))))

    ;; Variables set inside a body with no top-level set-var before them, in order.
    (define (hoisted-names blocks)
      (let loop ((rows (block-flatten blocks)) (defined '()) (hoisted '()))
        (if (null? rows)
            (reverse hoisted)
            (let ((depth (cadr (car rows))) (node (list-ref (car rows) 2)))
              (cond ((or (not (eq? (car node) 'set-var)) (member (cadr node) defined))
                     (loop (cdr rows) defined hoisted))
                    ((= depth 0) (loop (cdr rows) (cons (cadr node) defined) hoisted))
                    (else (loop (cdr rows) (cons (cadr node) defined) (cons (cadr node) hoisted))))))))

    (define (blocks->scheme-string blocks)
      (if (null? blocks)
          ";; Add a block to begin!\n"
          (string-append
           (apply string-append
                  (map (lambda (name) (string-append (call 'define (list name 0)) "\n")) (hoisted-names blocks)))
           (compile-body blocks "")
           "\n")))

    ;; ── Editors ──────────────────────────────────────────────────────────────

    ;; One (path depth node) per block, in the order they appear on screen.
    (define (block-flatten blocks)
      (let walk ((blocks blocks) (prefix '()) (depth 0))
        (let loop ((rest blocks) (position 0))
          (if (null? rest)
              '()
              (let ((node (car rest)) (path (append prefix (list position))))
                (append
                 (list (list path depth node))
                 (let body-loop ((bodies (block-bodies node)) (body 0))
                   (if (null? bodies)
                       '()
                       (append (walk (car bodies) (append path (list body)) (+ depth 1))
                               (body-loop (cdr bodies) (+ body 1)))))
                 (loop (cdr rest) (+ position 1))))))))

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
               (if (holder? node)
                   (cons (car node)
                         (cons (cadr node)
                               (update-nth (cddr node) (cadr path) (lambda (body) (walk body (cddr path))))))
                   node))))))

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

    ;; Blocks move among their neighbors and stay inside the repeat or if-gate that holds them.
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
                      (let ((node (list-ref bs i))
                            (body-idx (cadr p)))
                        (and (holder? node)
                             (< body-idx (length (cddr node)))
                             (walk (list-ref (cddr node) body-idx) (cddr p))))))))))

    (define (valid-insert-path? blocks path)
      (and (valid-path-shape? path)
           (let walk ((bs blocks) (p path))
             (let ((i (car p)))
               (cond ((null? (cdr p)) (<= i (length bs)))
                     ((>= i (length bs)) #f)
                     (else
                      (let ((node (list-ref bs i))
                            (body-idx (cadr p)))
                        (and (holder? node)
                             (< body-idx (length (cddr node)))
                             (walk (list-ref (cddr node) body-idx) (cddr p))))))))))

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

    (define (subtree-height node)
      (if (not (holder? node))
          0
          (let body-loop ((bodies (block-bodies node)) (best 0))
            (if (null? bodies)
                best
                (let child-loop ((children (car bodies)) (best best))
                  (if (null? children)
                      (body-loop (cdr bodies) best)
                      (child-loop (cdr children)
                                  (max best (+ 1 (subtree-height (car children)))))))))))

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
              (if (> (+ target-depth (subtree-height node)) limit)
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
               (cond ((eq? (cadr tweak) 'choices) (cycle spec value dir))
                     ((number? value)
                      (max (list-ref spec 1) (min (list-ref spec 2) (+ value (* dir (car spec))))))
                     (else value))))))) ; a variable name

    (define (tweak-spec-for type arg-pos)
      (case type
        ((gate-wire)
         (case arg-pos
           ((1) '(1 range 1 0 127))
           ((2) '(2 range 1 0 127))
           ((3) '(3 choices 0 1))
           (else #f)))
        ((gate-set)
         (case arg-pos
           ((1) '(1 range 1 0 127))
           ((2) '(2 choices #t #f))
           (else #f)))
        ((if-gate)
         (if (= arg-pos 1) '(1 range 1 0 127) #f))
        (else
         (let ((tweak (type-tweak type)))
           (and tweak (= (car tweak) arg-pos) tweak)))))

    (define (tweak-node node dir)
      (apply-tweak node (type-tweak (car node)) dir))

    ;; Changes a block's main argument one step up (dir 1) or down (dir -1).
    (define (blocks-tweak-param blocks index dir)
      (edit blocks index
            (lambda (body i) (update-nth body i (lambda (node) (tweak-node node dir))))))

    ;; Changes a specific argument slot on multi-parameter blocks (or main arg on others).
    (define (blocks-tweak-arg blocks index arg-pos dir)
      (edit blocks index
            (lambda (body i)
              (update-nth body i (lambda (node) (apply-tweak node (tweak-spec-for (car node) arg-pos) dir))))))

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
        ("Logic Gate" "Light the output when exactly one input is on."
         ((gate-reset)
          (gate-add "INPUT" 0 0)
          (gate-add "INPUT" 0 100)
          (gate-add "XOR" 140 40)
          (gate-add "OUTPUT" 280 60)
          (gate-wire 0 2 0)
          (gate-wire 1 2 1)
          (gate-wire 2 3 0)
          (gate-set 0 #t)
          (gate-set 1 #f)
          (gate-tick 4)
          (if-gate 3 ((note "c5")) ((note "c4")))))
        ("Spiral" "Spin colored arcs and circles around the middle."
         ((clear)
          (repeat 6
                  ((color "indigo")
                   (repeat 6 ((forward 30) (turn-right 30)))
                   (color "coral")
                   (circle 24)
                   (color "gold")
                   (dot 6)
                   (turn-left 120)))))))))
