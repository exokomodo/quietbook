;;; Checks (quietbook blocks-compiler), then runs every starter in the real sandbox, one per frame.
(import (scheme base)
        (scheme read)
        (scheme write)
        (quietbook host)
        (quietbook blocks-compiler))

(define (check name want got)
  (if (not (equal? want got))
      (let ((out (open-output-string)))
        (write (list 'want want 'got got) out)
        (error (string-append name ": " (get-output-string out))))))

(define (read-all source)
  (let ((in (open-input-string source)))
    (let loop ((forms '()))
      (let ((form (read in)))
        (if (eof-object? form) (reverse forms) (loop (cons form forms)))))))

(define aliases '(fd bk lt rt left right pu pd))
(define (has-alias? form)
  (if (pair? form)
      (or (has-alias? (car form)) (has-alias? (cdr form)))
      (and (memq form aliases) #t)))

;;; ── Compiling ──────────────────────────────────────────────────────────────

(check "empty" ";; Add a block to begin!\n" (blocks->scheme-string '()))
(check "flat"
       "(clear)\n(forward 60)\n(backward 20)\n(turn-right 90)\n(turn-left 45)\n(color \"teal\")\n(pen-up)\n(pen-down)\n(dot 10)\n(circle 36)\n"
       (blocks->scheme-string
        '((clear) (forward 60) (backward 20) (turn-right 90) (turn-left 45) (color "teal")
          (pen-up) (pen-down) (dot 10) (circle 36))))
(check "sound" "(note \"c4\")\n(drum \"bongo\")\n(say \"hello\")\n"
       (blocks->scheme-string '((note "c4") (drum "bongo") (say "hello"))))
(check "gates"
       "(gate-reset!)\n(gate-add \"AND\" 10 -20)\n(gate-wire 0 2 1)\n(gate-set 0 #t)\n(gate-set 1 #f)\n(gate-tick 4)\n"
       (blocks->scheme-string
        '((gate-reset) (gate-add "AND" 10 -20) (gate-wire 0 2 1) (gate-set 0 #t) (gate-set 1 #f) (gate-tick 4))))
(check "repeat" "(repeat 4 (lambda ()\n  (forward 60)\n  (turn-right 90)))\n"
       (blocks->scheme-string '((repeat 4 ((forward 60) (turn-right 90))))))
(check "if-gate"
       "(if (gate-out 0)\n  (begin\n    (note \"c5\"))\n  (begin\n    (note \"c4\")))\n"
       (blocks->scheme-string '((if-gate 0 ((note "c5")) ((note "c4"))))))
(check "nested"
       (string-append "(repeat 2 (lambda ()\n"
                      "  (if (gate-out 1)\n"
                      "    (begin\n"
                      "      (repeat 3 (lambda ()\n"
                      "        (dot 4))))\n"
                      "    (begin\n"
                      "      #f))\n"
                      "  (clear)))\n")
       (blocks->scheme-string '((repeat 2 ((if-gate 1 ((repeat 3 ((dot 4)))) ()) (clear))))))
(check "empty repeat" "(repeat 4 (lambda ()\n  #f))\n" (blocks->scheme-string '((repeat 4 ()))))

(define tricky "say \"hi\" \\ (car '())\n; done")
(check "escaping" (list (list 'say tricky) '(clear))
       (read-all (blocks->scheme-string (list (list 'say tricky) '(clear)))))
(check "escaped text" "(say \"a\\\"b\\\\c\")\n" (blocks->scheme-string '((say "a\"b\\c"))))

;; A definition may not follow expressions in a body, so nested variables are defined up front.
(check "set-var" "(define step 20)\n(forward step)\n" (blocks->scheme-string '((set-var step 20) (forward step))))
(check "nested set-var"
       "(define b 0)\n(define a 1)\n(repeat 2 (lambda ()\n  (forward 10)\n  (set! a 2)\n  (set! b 3)\n  (set! b 4)))\n"
       (blocks->scheme-string
        '((set-var a 1) (repeat 2 ((forward 10) (set-var a 2) (set-var b 3) (set-var b 4))))))

;;; ── Palette ────────────────────────────────────────────────────────────────

(define categories (block-palette-categories))
(check "categories" '((motion "#3d6b66") (music "#c46d45") (control "#b8892c") (logic "#6c5b7b"))
       (map (lambda (c) (list (car c) (list-ref c 2))) categories))
(check "block types"
       '((forward backward turn-right turn-left color pen-down pen-up dot circle clear)
         (note drum say)
         (repeat if-gate set-var)
         (gate-reset gate-add gate-wire gate-set gate-tick))
       (map (lambda (c) (list-ref c 3)) categories))
(for-each
 (lambda (c)
   (for-each
    (lambda (type)
      (let ((node (block-default-node type)))
        (check "default type" type (car node))
        (check "category" (car c) (block-category type))
        (check "label is text" #t (string? (block-label node)))
        (read-all (blocks->scheme-string (list node)))))
    (list-ref c 3)))
 categories)
(check "defaults"
       '((forward 60) (turn-left 90) (color "teal") (dot 10) (circle 36) (note "c4") (drum "bongo")
         (say "hello") (repeat 4 ()) (if-gate 0 () ()) (set-var step 20) (gate-tick 1))
       (map block-default-node
            '(forward turn-left color dot circle note drum say repeat if-gate set-var gate-tick)))
(check "labels"
       '("forward 60" "repeat 4x" "gate-add AND" "clear" "say hello" "if-gate 3" "gate-set 0 #t" "gate-wire 0 2 1")
       (map block-label
            '((forward 60) (repeat 4 ((clear))) (gate-add "AND" 0 0) (clear) (say "hello")
              (if-gate 3 ((clear)) ()) (gate-set 0 #t) (gate-wire 0 2 1))))

;;; ── Editing ────────────────────────────────────────────────────────────────

(define program '((clear) (repeat 2 ((forward 10) (if-gate 0 ((dot 2)) ((dot 4) (dot 6))))) (pen-up)))
(check "flatten"
       '(((0) 0 (clear))
         ((1) 0 (repeat 2 ((forward 10) (if-gate 0 ((dot 2)) ((dot 4) (dot 6))))))
         ((1 0 0) 1 (forward 10))
         ((1 0 1) 1 (if-gate 0 ((dot 2)) ((dot 4) (dot 6))))
         ((1 0 1 0 0) 2 (dot 2))
         ((1 0 1 1 0) 2 (dot 4))
         ((1 0 1 1 1) 2 (dot 6))
         ((2) 0 (pen-up)))
       (block-flatten program))
(check "flatten empty" '() (block-flatten '()))
(check "flatten empty bodies" '(((0) 0 (repeat 4 ())) ((1) 0 (if-gate 0 () ())))
       (block-flatten '((repeat 4 ()) (if-gate 0 () ()))))

;; A row number and that row's path name the same block.
(define (row->path row) (car (list-ref (block-flatten program) row)))
(do ((row 0 (+ row 1))) ((= row 8))
  (for-each
   (lambda (edit) (check "row = path" (edit program row) (edit program (row->path row))))
   (list blocks-delete blocks-move-up blocks-move-down
         (lambda (b i) (blocks-insert b i '(clear)))
         (lambda (b i) (blocks-tweak-param b i 1)))))

(define abc '((dot 2) (dot 4) (dot 6)))
(check "insert first" '((clear) (dot 2) (dot 4) (dot 6)) (blocks-insert abc 0 '(clear)))
(check "insert middle" '((dot 2) (clear) (dot 4) (dot 6)) (blocks-insert abc 1 '(clear)))
(check "insert last" '((dot 2) (dot 4) (dot 6) (clear)) (blocks-insert abc 3 '(clear)))
(check "insert past the end" '((dot 2) (dot 4) (dot 6) (clear)) (blocks-insert abc 99 '(clear)))
(check "insert before the start" '((clear) (dot 2) (dot 4) (dot 6)) (blocks-insert abc -1 '(clear)))
(check "insert in nothing" '((clear)) (blocks-insert '() 0 '(clear)))
(check "insert in an empty body" '((if-gate 0 () ((clear)))) (blocks-insert '((if-gate 0 () ())) '(0 1 0) '(clear)))
(check "insert at the end of a body" '((repeat 2 ((dot 2) (clear))))
       (blocks-insert '((repeat 2 ((dot 2)))) '(0 0 1) '(clear)))
(check "insert in a block without a body" '((clear)) (blocks-insert '((clear)) '(0 0 0) '(dot 2)))

(check "delete" '((dot 2) (dot 6)) (blocks-delete abc 1))
(check "delete nested" '((clear) (repeat 2 ((forward 10) (if-gate 0 ((dot 2)) ((dot 6))))) (pen-up))
       (blocks-delete program 5))
(check "delete a whole repeat" '((clear) (pen-up)) (blocks-delete program 1))

(check "up" '((dot 4) (dot 2) (dot 6)) (blocks-move-up abc 1))
(check "down" '((dot 2) (dot 6) (dot 4)) (blocks-move-down abc 1))
(check "up at the top" abc (blocks-move-up abc 0))
(check "down at the bottom" abc (blocks-move-down abc 2))
(check "down nested" '((clear) (repeat 2 ((forward 10) (if-gate 0 ((dot 2)) ((dot 6) (dot 4))))) (pen-up))
       (blocks-move-down program 5))
(check "stay inside the body" program (blocks-move-up program 2))

(for-each
 (lambda (index)
   (for-each
    (lambda (edit)
      (check "no such block" abc (edit abc index))
      (check "empty program" '() (edit '() index)))
    (list blocks-delete blocks-move-up blocks-move-down
          (lambda (b i) (blocks-tweak-param b i 1)))))
 '(-1 3 99 (3) (0 0 0) (0 1 0)))

(define (tweak node dir) (car (blocks-tweak-param (list node) 0 dir)))
(for-each
 (lambda (case)
   (check "tweak" (list-ref case 2) (tweak (car case) (cadr case))))
 '(((forward 60) 1 (forward 70))
   ((forward 295) 1 (forward 300))
   ((forward 300) 1 (forward 300))
   ((forward 10) -1 (forward 10))
   ((backward 60) -1 (backward 50))
   ((turn-right 180) 1 (turn-right 180))
   ((turn-left 90) -1 (turn-left 75))
   ((dot 60) 1 (dot 60))
   ((dot 10) -1 (dot 8))
   ((circle 6) -1 (circle 6))
   ((circle 36) 1 (circle 42))
   ((repeat 24 ((clear))) 1 (repeat 24 ((clear))))
   ((repeat 1 ((clear))) -1 (repeat 1 ((clear))))
   ((repeat 4 ((clear))) 1 (repeat 5 ((clear))))
   ((if-gate 0 ((clear)) ()) 1 (if-gate 1 ((clear)) ()))
   ((if-gate 0 () ()) -1 (if-gate 0 () ()))
   ((gate-tick 16) 1 (gate-tick 16))
   ((color "teal") 1 (color "terracotta"))
   ((color "teal") -1 (color "ink"))
   ((color "ink") 1 (color "teal"))
   ((note "e5") 1 (note "c4"))
   ((drum "kick") -1 (drum "chime"))
   ((say "wow") 1 (say "hello"))
   ((say "yay") 1 (say "hello"))
   ((say "yay") -1 (say "wow"))
   ((gate-add "NAND" 5 6) 1 (gate-add "INPUT" 5 6))
   ((gate-wire 0 2 0) 1 (gate-wire 0 2 1))
   ((gate-wire 0 2 1) 1 (gate-wire 0 2 0))
   ((gate-set 0 #t) 1 (gate-set 0 #f))
   ((gate-set 0 #f) 1 (gate-set 0 #t))
   ((set-var step 20) 1 (set-var step 25))
   ((forward step) 1 (forward step))
   ((clear) 1 (clear))))
(check "tweak nested" '((clear) (repeat 2 ((forward 20) (if-gate 0 ((dot 2)) ((dot 4) (dot 6))))) (pen-up))
       (blocks-tweak-param program 2 1))

;; Nothing above may have changed the caller's lists.
(check "no mutation" '((dot 2) (dot 4) (dot 6)) abc)
(check "no nested mutation"
       '((clear) (repeat 2 ((forward 10) (if-gate 0 ((dot 2)) ((dot 4) (dot 6))))) (pen-up))
       program)

;;; ── Gate table, display labels, multi-arg tweaking, and move-to ───────────

(define logic-blocks (list-ref (list-ref (block-starters) 3) 2))
(define logic-table (blocks-gate-table logic-blocks))

(check "gate-table empty" '((paths) (kinds)) (blocks-gate-table '()))
(check "gate-table logic starter"
       '((paths ((1) . 0) ((2) . 1) ((3) . 2) ((4) . 3))
         (kinds (0 . "INPUT") (1 . "INPUT") (2 . "XOR") (3 . "OUTPUT")))
       logic-table)
(check "gate-table resets counter and kinds at gate-reset"
       '((paths ((0) . 0) ((1) . 1) ((3) . 0) ((4) . 1))
         (kinds (0 . "NOT") (1 . "OUTPUT")))
       (blocks-gate-table '((gate-add "INPUT" 0 0)
                            (gate-add "AND" 10 0)
                            (gate-reset)
                            (gate-add "NOT" 0 0)
                            (gate-add "OUTPUT" 10 0))))
(check "gate-table nested gate-add"
       '((paths ((0) . 0) ((1 0 0) . 1) ((2 0 0) . 2) ((2 1 0) . 3))
         (kinds (0 . "INPUT") (1 . "XOR") (2 . "AND") (3 . "OUTPUT")))
       (blocks-gate-table '((gate-add "INPUT" 0 0)
                            (repeat 1 ((gate-add "XOR" 10 0)))
                            (if-gate 0 ((gate-add "AND" 20 0)) ((gate-add "OUTPUT" 30 0))))))

(check "display-label gate-add assigned"
       '("Add #0 INPUT" "Add #2 XOR" "Add #3 OUTPUT")
       (list (block-display-label '(gate-add "INPUT" 0 0) '(1) logic-table)
             (block-display-label '(gate-add "XOR" 140 40) '(3) logic-table)
             (block-display-label '(gate-add "OUTPUT" 280 60) '(4) logic-table)))
(check "display-label gate-add unknown path"
       "Add AND"
       (block-display-label '(gate-add "AND" 0 0) '(99) logic-table))
(check "display-label gate-wire named and fallback"
       '("Wire #0 INPUT -> #2 XOR (pin A)"
         "Wire #1 INPUT -> #2 XOR (pin B)"
         "Wire #0 INPUT -> #9 (pin B)"
         "Wire #7 -> #9 (pin A)")
       (list (block-display-label '(gate-wire 0 2 0) '(5) logic-table)
             (block-display-label '(gate-wire 1 2 1) '(6) logic-table)
             (block-display-label '(gate-wire 0 9 1) '(5) logic-table)
             (block-display-label '(gate-wire 7 9 0) '(5) logic-table)))
(check "display-label gate-set ON/OFF and fallback"
       '("Set #0 INPUT = ON" "Set #1 INPUT = OFF" "Set #9 = ON")
       (list (block-display-label '(gate-set 0 #t) '(8) logic-table)
             (block-display-label '(gate-set 1 #f) '(9) logic-table)
             (block-display-label '(gate-set 9 #t) '(9) logic-table)))
(check "display-label if-gate named and fallback"
       '("If #3 OUTPUT is ON" "If #9 is ON")
       (list (block-display-label '(if-gate 3 () ()) '(11) logic-table)
             (block-display-label '(if-gate 9 () ()) '(11) logic-table)))
(for-each
 (lambda (node)
   (check "display-label fallback to block-label"
          (block-label node)
          (block-display-label node '(0) logic-table)))
 '((forward 60) (repeat 4 ((clear))) (gate-reset) (gate-tick 4) (clear)))

(define (tweak-arg node arg-pos dir)
  (car (blocks-tweak-arg (list node) 0 arg-pos dir)))

(for-each
 (lambda (case)
   (check "tweak-arg" (list-ref case 3)
          (tweak-arg (car case) (cadr case) (list-ref case 2))))
 '(((gate-wire 0 2 0) 1 1 (gate-wire 1 2 0))
   ((gate-wire 0 2 0) 1 -1 (gate-wire 0 2 0))
   ((gate-wire 127 2 0) 1 1 (gate-wire 127 2 0))
   ((gate-wire 0 2 0) 2 1 (gate-wire 0 3 0))
   ((gate-wire 0 0 0) 2 -1 (gate-wire 0 0 0))
   ((gate-wire 0 127 0) 2 1 (gate-wire 0 127 0))
   ((gate-wire 0 2 0) 3 1 (gate-wire 0 2 1))
   ((gate-wire 0 2 1) 3 1 (gate-wire 0 2 0))
   ((gate-wire 0 2 0) 4 1 (gate-wire 0 2 0))
   ((gate-set 0 #t) 1 1 (gate-set 1 #t))
   ((gate-set 0 #t) 1 -1 (gate-set 0 #t))
   ((gate-set 127 #t) 1 1 (gate-set 127 #t))
   ((gate-set 0 #t) 2 1 (gate-set 0 #f))
   ((gate-set 0 #f) 2 1 (gate-set 0 #t))
   ((gate-set 0 #t) 3 1 (gate-set 0 #t))
   ((if-gate 0 () ()) 1 1 (if-gate 1 () ()))
   ((if-gate 0 () ()) 1 -1 (if-gate 0 () ()))
   ((if-gate 127 () ()) 1 1 (if-gate 127 () ()))
   ((if-gate 0 () ()) 2 1 (if-gate 0 () ()))
   ((forward 60) 1 1 (forward 70))
   ((forward 60) 2 1 (forward 60))
   ((clear) 1 1 (clear))))
(check "tweak-arg out of range" abc (blocks-tweak-arg abc 99 1 1))
(check "tweak-arg no mutation" '((dot 2) (dot 4) (dot 6)) abc)

(check "move-to forward" '((dot 4) (dot 2) (dot 6)) (blocks-move-to abc '(0) '(2)))
(check "move-to end" '((dot 4) (dot 6) (dot 2)) (blocks-move-to abc '(0) '(3)))
(check "move-to backward" '((dot 6) (dot 2) (dot 4)) (blocks-move-to abc '(2) '(0)))
(check "move-to noop same" abc (blocks-move-to abc '(0) '(0)))
(check "move-to noop after self" abc (blocks-move-to abc '(0) '(1)))

(define move-nest '((clear) (repeat 2 ((forward 10))) (if-gate 0 () ()) (pen-up)))
(check "move-to earlier sibling into later repeat adjusts index"
       '((repeat 2 ((clear) (forward 10))) (if-gate 0 () ()) (pen-up))
       (blocks-move-to move-nest '(0) '(1 0 0)))
(check "move-to later sibling into earlier repeat"
       '((clear) (repeat 2 ((forward 10) (pen-up))) (if-gate 0 () ()))
       (blocks-move-to move-nest '(3) '(1 0 1)))
(check "move-to into if-gate then body"
       '((clear) (repeat 2 ((forward 10))) (if-gate 0 ((pen-up)) ()))
       (blocks-move-to move-nest '(3) '(2 0 0)))
(check "move-to into if-gate else body"
       '((clear) (repeat 2 ((forward 10))) (if-gate 0 () ((pen-up))))
       (blocks-move-to move-nest '(3) '(2 1 0)))
(check "move-to nested out to top level"
       '((forward 10) (clear) (repeat 2 ()) (if-gate 0 () ()) (pen-up))
       (blocks-move-to move-nest '(1 0 0) '(0)))
(check "move-to whole container with subtree"
       '((clear) (if-gate 0 () ()) (pen-up) (repeat 2 ((forward 10))))
       (blocks-move-to move-nest '(1) '(4)))
(check "move-to guard self" move-nest (blocks-move-to move-nest '(1) '(1)))
(check "move-to guard direct child" move-nest (blocks-move-to move-nest '(1) '(1 0 0)))
(check "move-to guard deep descendant"
       program (blocks-move-to program '(1) '(1 0 1 1 0)))
(check "move-to invalid paths"
       move-nest (blocks-move-to move-nest '(99) '(0)))
(check "move-to invalid target path"
       move-nest (blocks-move-to move-nest '(0) '(0 0 0)))
(check "move-to invalid even path"
       move-nest (blocks-move-to move-nest '(0 0) '(1)))

(define (make-depth-chain n leaf)
  (if (= n 0) leaf (list 'repeat 1 (list (make-depth-chain (- n 1) leaf)))))
(define deep-blocks
  (list (make-depth-chain 7 '(dot 1))
        (make-depth-chain 1 '(clear))))
;; Moving (1) (height 1) into depth 7 (at '(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)) puts its child at depth 8 (allowed).
;; Moving (1) into depth 8 puts its child at depth 9 (rejected).
(let* ((depth-7-body '(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0))
       (allowed (blocks-move-to '((repeat 1 ((repeat 1 ((repeat 1 ((repeat 1 ((repeat 1 ((repeat 1 ((repeat 1 ())))))))))))))
                                  (repeat 1 ((clear))))
                                '(1) depth-7-body))
       (rejected (blocks-move-to '((repeat 1 ((repeat 1 ((repeat 1 ((repeat 1 ((repeat 1 ((repeat 1 ((repeat 1 ((repeat 1 ())))))))))))))))
                                   (repeat 1 ((clear))))
                                 '(1) '(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0))))
  (check "move-to allows max-depth 8" #f (equal? (length allowed) 2))
  (check "move-to rejects exceeding max-depth 8" 2 (length rejected)))
(check "move-to no mutation"
       '((clear) (repeat 2 ((forward 10))) (if-gate 0 () ()) (pen-up))
       move-nest)

;;; ── Starters ───────────────────────────────────────────────────────────────

(define starters (block-starters))
(check "starter names" '("Square" "Rainbow Star" "Drum & Melody" "Logic Gate" "Spiral") (map car starters))
(check "square" "(clear)\n(color \"teal\")\n(repeat 4 (lambda ()\n  (forward 80)\n  (turn-right 90)))\n"
       (blocks->scheme-string (list-ref (car starters) 2)))
(let ((forms (read-all (blocks->scheme-string (list-ref (list-ref starters 3) 2)))))
  (for-each
   (lambda (name) (check "logic starter" #t (pair? (assq name forms))))
   '(gate-reset! gate-add gate-wire gate-set gate-tick if)))

(for-each
 (lambda (starter)
   (check (string-append (car starter) " has no alias") #f
          (has-alias? (read-all (blocks->scheme-string (list-ref starter 2))))))
 starters)
(for-each
 (lambda (category)
   (for-each
    (lambda (type)
      (check (string-append (symbol->string type) " compiles without an alias") #f
             (has-alias? (read-all (blocks->scheme-string (list (block-default-node type)))))))
    (list-ref category 3)))
 (block-palette-categories))

;; Programs run between frames: each update checks the previous starter and queues the next.
(define (result key) (cdr (assq key (qb/sandbox-result))))

(define (check-ran name)
  (check (string-append name " error") "" (result 'error))
  (check (string-append name " ok") #t (result 'ok?))
  (check (string-append name " cut short") '(#f #f) (list (result 'truncated-draw?) (result 'truncated-audio?)))
  (check (string-append name " draws") (and (member name '("Square" "Rainbow Star" "Spiral")) #t)
         (pair? (qb/sandbox-turtle-ops)))
  (if (string=? name "Logic Gate")
      (check "logic gates" '((0 "INPUT" #t) (1 "INPUT" #f) (2 "XOR" #t) (3 "LED" #t))
             (map (lambda (g) (list (car g) (cadr g) (list-ref g 4))) (qb/sandbox-logic-state)))))

(define waiting starters)
(define running #f)

(define (km-update dt)
  (if running
      (begin
        (check "ran once" #f (result 'pending?))
        (check-ran running)))
  (set! running (and (pair? waiting) (car (car waiting))))
  (if running
      (begin
        (check "queued" #t (qb/sandbox-run! (blocks->scheme-string (list-ref (car waiting) 2)) #t))
        (set! waiting (cdr waiting)))))

(define (km-draw) (km/clear 0 0 0 255))
