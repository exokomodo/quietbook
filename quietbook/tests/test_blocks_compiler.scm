;;; Checks (quietbook blocks-compiler), then runs every starter in the real sandbox, one per frame.
(import (scheme base)
        (scheme read)
        (scheme write)
        (quietbook host)
        (quietbook blocks-compiler)
        (only (quietbook room-scheme) scheme-starters))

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
(check "draw" "(define step 0)\n(define (draw)\n  (set! step (+ step 1))\n  (circle step))\n"
       (blocks->scheme-string '((draw ((change-by step 1) (circle step))))))
(check "empty draw" "(define (draw)\n  #f)\n" (blocks->scheme-string '((draw ()))))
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

;; if and unless read their question; a change of a name that nothing set yet starts from 0.
(check "if"
       "(if (> step 10) (clear))\n(if (= 1 2) #f (home))\n(unless #f\n  (clear))\n"
       (blocks->scheme-string
        '((if (form > step 10) ((clear))) (if (form = 1 2) () ((home))) (unless #f ((clear))))))
(check "change-by" "(define step 1)\n(set! step (+ step 5))\n"
       (blocks->scheme-string '((set-var step 1) (change-by step 5))))
(check "change-by before set-var" "(define step 0)\n(repeat 2 (lambda ()\n  (set! step (+ step 5))))\n(define step 20)\n"
       (blocks->scheme-string '((repeat 2 ((change-by step 5))) (set-var step 20))))
(check "change-by at the top" "(define step 0)\n(set! step (+ step 5))\n"
       (blocks->scheme-string '((change-by step 5))))

;;; ── Palette ────────────────────────────────────────────────────────────────

(define categories (block-palette-categories))
(check "categories"
       '((motion "Motion / Art") (music "Music / Sound") (control "Control") (questions "Questions") (numbers "Numbers"))
       (map (lambda (c) (list (car c) (cadr c))) categories))
(check "block types"
       '((forward backward turn-right turn-left color pen-down pen-up dot circle clear)
         (note drum say)
         (repeat if if-else unless set-var change-by draw)
         (= < > and or not true false)
         (+ - * / random))
       (map (lambda (c) (list-ref c 3)) categories))
(define slot-categories '(questions numbers))
(define block-types
  (apply append (map (lambda (c) (if (memq (car c) slot-categories) '() (list-ref c 3))) categories)))
(for-each
 (lambda (c)
   (for-each
    (lambda (type)
      (check "category" (car c) (block-category type))
      (check "slot kind" (cdr (assq (car c) '((motion . #f) (music . #f) (control . #f) (questions . condition)
                                             (numbers . value))))
             (block-slot-kind type))
      (check "palette label is text" #t (string? (block-palette-label type))))
    (list-ref c 3)))
 categories)
(for-each
 (lambda (type) (read-all (blocks->scheme-string (list (block-default-node type)))))
 block-types)
(check "defaults"
       '((forward 60) (turn-left 90) (color "teal") (dot 10) (circle 36) (note "c4") (drum "bongo")
         (say "hello") (repeat 4 ()) (if-gate 0 () ()) (set-var step 20) (gate-tick 1)
         (if #t ()) (if #t () ()) (unless #t ()) (change-by step 5)
         (form > 1 1) (form and #t #t) (form not #t) #t #f (form * 1 1) (form random-between 1 10) step)
       (map block-default-node
            '(forward turn-left color dot circle note drum say repeat if-gate set-var gate-tick
              if if-else unless change-by > and not true false * random (variable step))))
(check "palette labels"
       '("again and again" "forward 60" "repeat" "if" "if / else" "unless" "set" "change by" "=" "and" "true" "x" "/" "random" "step")
       (map block-palette-label
            '(draw forward repeat if if-else unless set-var change-by = and true * / random (variable step))))
(check "a variable is a value" '(value numbers)
       (list (block-slot-kind '(variable step)) (block-category '(variable step))))
(check "labels"
       '("forward 60" "repeat 4 times" "gate-add AND" "clear" "say hello" "if-gate 3" "gate-set 0 #t"
         "gate-wire 0 2 1" "if step > 10 then" "if ((step + 1) > 10) and (not true) then" "unless false" "set step to 20"
         "change step by 5" "forward random 1 to 10" "set x to 2 x 3")
       (map block-label
            '((forward 60) (repeat 4 ((clear))) (gate-add "AND" 0 0) (clear) (say "hello")
              (if-gate 3 ((clear)) ()) (gate-set 0 #t) (gate-wire 0 2 1)
              (if (form > step 10) ()) (if (form and (form > (form + step 1) 10) (form not #t)) () ())
              (unless #f ()) (set-var step 20) (change-by step 5) (forward (form random-between 1 10))
              (set! x (form * 2 3)))))
(check "variables" '(a b c)
       (blocks-variables
        '((set-var a 1) (repeat 2 ((change-by b 1) (set-var a 2))) (define-function (form f) ((define d 1) (set! c 1))))))

;;; ── Slots ──────────────────────────────────────────────────────────────────

(check "parts of a block"
       '(("if" (1 condition) "then") ("unless" (1 condition)) ("repeat" (1 value) "times")
         ("set" "step" "to" (2 value)) ("change" "step" "by" (2 value)) ("forward" (1 value)) ("pen-up")
         ("goto" (1 value) (2 value)) ("color" (1 choice)) ("note" (1 choice) (2 value)) ("drum" (1 choice))
         ("say" (1 text)) ("color" "255" "136" "0"))
       (map block-parts
            '((if #t () ()) (unless #t ()) (repeat 4 ()) (set-var step 20) (change-by step 5) (forward 1) (pen-up)
              (goto 1 2) (color "teal") (note "c4" 2) (drum "kick") (say "hi") (color 255 136 0))))
(check "what a slot takes"
       '((range 10 10 300) (choices "kick" "snare" "hihat" "bongo" "chime" "woodblock" "tom" "clap" "tambourine" "cowbell") #f #f #f)
       (list (block-slot-spec '(forward 60) '(1)) (block-slot-spec '(drum "kick") '(1)) (block-slot-spec '(goto 1 2) '(1))
             (block-slot-spec '(forward (form + 1 1)) '(1 2)) (block-slot-spec '(note "c4" 2) '(2))))
(check "parts of a slot"
       '(((2 value) ">" (3 value)) ((2 condition) "and" (3 condition) "and" (4 condition)) ("not" (2 condition))
         ((2 value) "x" (3 value)) ("random" (2 value) "to" (3 value)) ("-" (2 value))
         ("(f 1 2)") ("true") ("step") ("5") ("(not)"))
       (map slot-parts
            '((form > step 10) (form and #t #t #t) (form not #t) (form * 2 3) (form random-between 1 10) (form - 1)
              (form f 1 2) #t step 5 (form not))))

(define asking '((clear) (repeat 4 ((if (form > step 10) ((home)) ())))))
(check "slot-ref"
       '(4 (form > step 10) step 10)
       (list (blocks-slot-ref asking 1 '(1)) (blocks-slot-ref asking 2 '(1)) (blocks-slot-ref asking 2 '(1 2))
             (blocks-slot-ref asking '(1 0 0) '(1 3))))
(check "no such slot" '(#f #f #f)
       (list (blocks-slot-ref asking 0 '(1)) (blocks-slot-ref asking 99 '(1)) (blocks-slot-ref asking 1 '(1 2))))
(check "set-slot"
       '((clear) (repeat 4 ((if (form > step (form + 1 1)) ((home)) ()))))
       (blocks-set-slot asking 2 '(1 3) '(form + 1 1)))
(check "set-slot nowhere" asking (blocks-set-slot asking 1 '(1 2) 5))
(check "clear-slot"
       (list '((clear) (repeat 4 ((if #t ((home)) ()))))
             '((clear) (repeat 4 ((if (form > 1 10) ((home)) ()))))
             '((if (form and #t #f) ()))
             '((forward 60)))
       (list (blocks-clear-slot asking 2 '(1))
             (blocks-clear-slot asking 2 '(1 2))
             (blocks-clear-slot '((if (form and (form = 1 2) #f) ())) 0 '(1 2))
             (blocks-clear-slot '((forward step)) 0 '(1))))
(for-each
 (lambda (case)
   (check "tweak-slot" (list-ref case 3)
          (car (blocks-tweak-slot (list (car case)) 0 (cadr case) (list-ref case 2)))))
 '(((forward 60) (1) 1 (forward 70))
   ((if #t ()) (1) 1 (if #f ()))
   ((unless #f ()) (1) -1 (unless #t ()))
   ((if (form > step 10) ()) (1 3) 1 (if (form > step 11) ()))
   ((if (form > step 0) ()) (1 3) -1 (if (form > step -1) ()))
   ((if (form > step 0) ()) (1 2) 1 (if (form > step 0) ()))
   ((if (form > step 0) ()) (1) 1 (if (form > step 0) ()))
   ((if (form and #t #f) ()) (1 3) 1 (if (form and #t #t) ()))
   ((goto 1 2) (2) 1 (goto 1 3))
   ((change-by step 5) (2) -1 (change-by step 0))
   ((color "teal") (1) 1 (color "terracotta"))
   ((say "my own words") (1) 1 (say "hello"))
   ((set-var pet "cat") (2) 1 (set-var pet "cat"))))
(check "slot edits change nothing in place" '((clear) (repeat 4 ((if (form > step 10) ((home)) ())))) asking)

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
   ((drum "kick") -1 (drum "cowbell"))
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

;;; ── Gate table, display labels, and move-to ───────────────────────────────

(define logic-blocks
  '((gate-reset) (gate-add "INPUT" 0 0) (gate-add "INPUT" 0 100) (gate-add "XOR" 140 40) (gate-add "OUTPUT" 280 60)
    (gate-wire 0 2 0) (gate-wire 1 2 1) (gate-wire 2 3 0) (gate-set 0 #t) (gate-set 1 #f) (gate-tick 4)
    (if-gate 3 ((note "c5")) ((note "c4")))))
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
(check "starter names" '("Square" "Rainbow Star" "Drum & Melody" "Two Colors" "Spiral" "Merry-Go-Round") (map car starters))
(check "square" "(clear)\n(color \"teal\")\n(repeat 4 (lambda ()\n  (forward 80)\n  (turn-right 90)))\n"
       (blocks->scheme-string (list-ref (car starters) 2)))
(check "two colors"
       (string-append "(clear)\n(define step 0)\n(repeat 12 (lambda ()\n  (if (> step 5) (color \"coral\") (color \"teal\"))\n"
                      "  (forward 40)\n  (turn-right 30)\n  (set! step (+ step 1))))\n")
       (blocks->scheme-string (list-ref (list-ref starters 3) 2)))

(for-each
 (lambda (starter)
   (check (string-append (car starter) " has no alias") #f
          (has-alias? (read-all (blocks->scheme-string (list-ref starter 2))))))
 starters)
(for-each
 (lambda (type)
   (check (string-append (symbol->string type) " compiles without an alias") #f
          (has-alias? (read-all (blocks->scheme-string (list (block-default-node type)))))))
 block-types)

;;; ── Code to blocks ─────────────────────────────────────────────────────────

(define (check-load code want) (check code want (scheme-string->blocks code)))

(define (string-contains? text part)
  (let ((n (string-length part)))
    (let loop ((i 0))
      (cond ((> (+ i n) (string-length text)) #f)
            ((string=? (string-copy text i (+ i n)) part) #t)
            (else (loop (+ i 1)))))))

(for-each
 (lambda (case) (check-load (car case) (cadr case)))
 '(("" ())
   ("  \n " ())
   ;; Turtle and sound, with aliases.
   ("(fd 10) (bk 5) (rt 90) (right 1) (lt 2) (left 3) (pu) (pd)"
    ((forward 10) (backward 5) (turn-right 90) (turn-right 1) (turn-left 2) (turn-left 3) (pen-up) (pen-down)))
   ("(home) (goto 1 -2) (color 1 2 3) (note 'c4 2) (note 'c4 2 'flute) (clear)"
    ((home) (goto 1 -2) (color 1 2 3) (note (form quote c4) 2) (note (form quote c4) 2 (form quote flute)) (clear)))
   ;; Slots hold a number, text, a boolean, a name, or another expression.
   ("(forward (* step 4))" ((forward (form * step 4))))
   ("(say name)" ((say name)))
   ("(forward)" ((form forward)))
   ;; Control.
   ("(repeat n (lambda () (fd 1) (rt 2)))" ((repeat n ((forward 1) (turn-right 2)))))
   ("(repeat 4 (lambda () #f))" ((repeat 4 ())))
   ("(define (draw) (fd 1) (rt 2))" ((draw ((forward 1) (turn-right 2)))))
   ("(define (draw) #f)" ((draw ())))
   ("(define n 0) (define (draw) (set! n (+ n 1)))" ((set-var n 0) (draw ((change-by n 1)))))
   ("(define (draw size) (circle size))" ((define-function (form draw size) ((circle size)))))
   ("(define (draw . sizes) 1)" ((define-function (dotted draw sizes) ((value 1)))))
   ("(repeat 4 (lambda ()))" ((form repeat 4 (form lambda (form)))))
   ("(repeat 4 (lambda (x) (fd x)))" ((form repeat 4 (form lambda (form x) (forward x)))))
   ("(repeat 4 petal)" ((form repeat 4 petal)))
   ("(if (> x 1) (fd 1) (begin (fd 2) x))" ((if (form > x 1) ((forward 1)) ((forward 2) (value x)))))
   ("(if a b)" ((if a ((value b)))))
   ("(if a (begin b) #f)" ((if a ((begin ((value b)))) ())))
   ("(if a (begin (begin b c)))" ((if a ((begin ((value b) (value c)))))))
   ("(if a)" ((form if a)))
   ("(when a (clear))" ((when a ((clear)))))
   ("(unless a #f)" ((unless a ())))
   ("(when a)" ((form when a)))
   ("(cond ((= x 1) (fd 1)) (else (fd 2) 3))" ((cond (form = x 1) ((forward 1)) else ((forward 2) (value 3)))))
   ("(cond (a => car) (b))" ((form cond (form a => car) (form b))))
   ("(define x 1) (set! x (+ x 1))" ((set-var x 1) (change-by x 1)))
   ("(set! x (+ x 1)) (define x 1) (set! x (+ 1 x)) (set! x (+ x 1 2))"
    ((set! x (form + x 1)) (set-var x 1) (set! x (form + 1 x)) (set! x (form + x 1 2))))
   ("(define (f x) (set! x (+ x 1))) (define (g) (define y 1) (set! y (+ y 1)))"
    ((define-function (form f x) ((set! x (form + x 1))))
     (define-function (form g) ((define y 1) (set! y (form + y 1))))))
   ("(define (f a . b) (define c 2) (fd a))"
    ((define-function (dotted f a b) ((define c 2) (forward a)))))
   ("(define (f))" ((form define (form f))))
   ("(begin (clear) (pu))" ((begin ((clear) (pen-up)))))
   ("(begin)" ((form begin)))
   ;; Gates. A call that is not one of the palette's blocks exactly stays general.
   ("(gate-reset!) (gate-add \"AND\" 1 2) (gate-wire 0 1 1) (gate-set 0 #t) (gate-tick 4)"
    ((gate-reset) (gate-add "AND" 1 2) (gate-wire 0 1 1) (gate-set 0 #t) (gate-tick 4)))
   ("(if (gate-out 3) (begin (clear)) (begin #f))" ((if-gate 3 ((clear)) ())))
   ("(gate-add \"LED\" 1 2) (gate-wire a 1 1) (gate-set 0 1) (gate-tick)"
    ((form gate-add "LED" 1 2) (form gate-wire a 1 1) (form gate-set 0 1) (form gate-tick)))
   ("(if (gate-out 3) (clear))" ((if (form gate-out 3) ((clear)))))
   ("(if (gate-out led) (begin 1 2) (begin 3 4))"
    ((if (form gate-out led) ((value 1) (value 2)) ((value 3) (value 4)))))
   ;; Everything else.
   ("x 5 \"hi\" #t () #\\a" ((value x) (value 5) (value "hi") (value #t) (form) (value #\a)))
   ("(f (g 1) \"a\")" ((form f (form g 1) "a")))
   ("((f 1) 2)" ((form (form f 1) 2)))
   ("'(a . b) #(1 (x))" ((form quote (dotted a b)) (vector 1 (form x))))
   ("(let ((a 1)) (fd a))" ((form let (form (form a 1)) (forward a))))
   ("'#0=(a . #0#)" ((form quote (label 0 (dotted a (label-ref 0))))))
   ;; Data and names that look like calls are not calls.
   ("'((fd 10) (if a b))" ((form quote (form (form fd 10) (form if a b)))))
   ("`(fd ,(fd 1))" ((form quasiquote (form fd (form unquote (forward 1))))))
   ("`(a `(b ,(fd ,(fd 1))))"
    ((form quasiquote (form a (form quasiquote (form b (form unquote (form fd (form unquote (forward 1))))))))))
   ("(define (left x) x) (left 5) (fd 1)"
    ((define-function (form left x) ((value x))) (form left 5) (forward 1)))
   ("(let ((right 5) (y (rt 2))) (right 1))"
    ((form let (form (form right 5) (form y (turn-right 2))) (form right 1))))
   ("(define (forward n) n) (fd 5)" ((define-function (form forward n) ((value n))) (form fd 5)))
   ("(for-each fd '(1 2)) (fd 3)" ((form for-each fd (form quote (form 1 2))) (forward 3)))))

;;; Comments
(for-each
 (lambda (case) (check-load (car case) (cadr case)))
 '(("; one\n;; two\n(clear) ; three\n(pu)\n; four"
    ((comment " one") (comment "; two") (clear) (comment " three") (pen-up) (comment " four")))
   ("(repeat ; a\n 4 ; b\n (lambda ; c\n ( ; d\n ) ; e\n (fd ; f\n 1) ; g\n ) ; h\n ) ; i"
    ((comment " a") (comment " b") (comment " h") (comment " c") (comment " d")
     (repeat 4 ((comment " e") (comment " f") (forward 1) (comment " g"))) (comment " i")))
   ("(repeat 4 (lambda () ; a\n #f))" ((repeat 4 ((comment " a")))))
   ("(if x ; a\n (fd ; b\n 1) (begin ; c\n 2 3))"
    ((comment " a") (comment " b") (if x ((forward 1)) ((comment " c") (value 2) (value 3)))))
   ("(if x (begin ; c\n 2))" ((if x ((comment " c") (value 2)))))
   ("(if x (begin ; c\n #f))" ((if x ((comment " c")))))
   ("#| a\nb (|#(clear)#;(fd 1)" ((comment " a") (comment "b (") (clear) (comment "#;(fd 1)")))
   ("(f #| x #| y |# |# 1 . ; z\n 2)" ((comment " x #| y |# ") (comment " z") (dotted f 1 2)))
   ("'; a\nb #u8(1 ; c\n 2) #(; d\n)"
    ((comment " a") (form quote b) (comment " c") (value #u8(1 2)) (comment " d") (vector)))))

;;; Both ways

(define corpus
  (append
   (map cdr scheme-starters)
   (map (lambda (starter) (blocks->scheme-string (list-ref starter 2))) starters)
   '(""
     "(let* ((a 1) (b (+ a 1))) (display b) (* a b))"
     "(let loop ((i 0)) (if (< i 5) (begin (fd i) (rt 90) (loop (+ i 1)))))"
     "(define (sign n) (cond ((< n 0) 'minus) ((assv n '((0 . zero))) => cdr) (else 'plus)))"
     "(cond ((> x 1) (fd 1)) ((= x 1) (rt 1) (fd 2)) (else 3))"
     "(cond (else (cond (a (fd 1)) (else #f))))"
     "(do ((i 0 (+ i 1)) (acc '() (cons i acc))) ((= i 5) (display acc) acc) (fd i))"
     "`(1 ,(+ 1 1) ,@(map abs '(-1 2)) . ,x) `#(a ,b) `(x `(y ,(z ,w))) (quasiquote (unquote @a))"
     "(define-record-type <point> (make-point left y) point? (left point-left set-left!) (y point-y))"
     "(define-syntax swap! (syntax-rules () ((_ a b) (let ((t a)) (set! a b) (set! b t)))))\n(define-syntax times (syntax-rules () ((_ n e ...) (repeat n (lambda () e ...)))))\n(times 3 (fd 10) (rt 120))"
     "(say \"a \\\"quote\\\", a \\\\, a \\n, a \\t, \\x3bb;, \\x7;, and a real\nnew line\")"
     "(define s \"; not a comment (\") (say s)"
     "; one\n(define ; two\n x ; three\n 1 ; four\n) ; five\n#| six\nseven |#\n(repeat 2 ; eight\n (lambda () ; nine\n (fd ; ten\n 1) ; eleven\n))\n#;(twelve) (let (; thirteen\n (a 1) ; fourteen\n) ; fifteen\n a) '(1 ; sixteen\n . 2) ; seventeen"
     "(for-each (lambda (n) (repeat n (lambda () ; deep\n (fd n) ; end\n)) (when n (clear))) '(1 2 3))"
     "#\\a #\\space #\\( #\\; #\\\" #\\x41 #\\λ #\\newline #t #false 1.5 -2 1/3 #xff 1e3 'sym |a b| |x;(| || #u8(1 2 255) #() ()"
     "(a . b) (a b . c) (a . (b c)) (define . x) (fd . 1) (quote) (quote a b) (quote . a) (if . a) ((a . b) . c)"
     "'() ''a '`(a ,b) '(quote a) #(1 #(2) \"x\" y) '#(fd (fd 1))"
     "'#0=(a b . #0#) '(#1=(x) #1# #1#)"
     "#!fold-case (FD 10) #!no-fold-case (SAY 1)"
     "(if a b) (if a b c) (if a (begin) c) (if a (begin b) (begin c d)) (if a (begin (begin b)) (begin (begin b c))) (if a #f #f) (if a (begin #f)) (if) (if a b c d)"
     "(if (gate-out 1) (begin (note \"c4\")) (begin #f)) (if (gate-out 1) 2 3) (if (gate-out x) (begin 1) (begin 2))"
     "(define a (gate-add \"INPUT\" 0 0)) ; a lamp\n(define b (gate-add \"NOT\" 100 0))\n(gate-wire a b 0)\n(if (gate-out b) (gate-add \"AND\" 1 1) (gate-set a #t))\n(gate-tick)"
     "(define n 1) (repeat 3 (lambda () (set! n ; more\n (+ n (random-between 1 6))) (if (and (> n 3) (not (= n 5))) (fd n) (bk n))))"
     "(gate-reset!) (gate-reset! 1) (gate-reset) (gate-add \"AND\" 0 0) (gate-add 'AND 0 0) (gate-add \"DFF\" 0 0) (gate-wire 0 1 2) (gate-set 0 #f) (gate-set a #f) (gate-tick 1) (gate-tick)"
     "(set-var x 1) (if-gate 0 (a) (b)) (comment \"x\") (value 1) (form f) (dotted a b) (vector 1) (label 0 x) (define-function (f) x)"
     "(set! x) (set! (x) 1) (define) (define x) (define x 1 2) (define ((f a) b) c) (define () 1) (when) (unless a b c) (begin #f) (begin (begin)) (begin 1 #f) (repeat) (repeat 1 2 3) (cond) (cond ()) (cond (a)) (cond a)"
     "(define (f x) (define y 1) (define (g) y) (set! y 2) (begin (define z 3)) (g))"
     "(case x ((left right) 'side) ((pu) => f) (else (fd 1)))"
     "(guard (e ((string? e) (say e)) (else #f)) (raise \"oops\")) (let-values (((a b) (values 1 2))) a) (case-lambda ((a) a) ((a b) b)) (parameterize ((p 1)) (p))"
     "(define f #;(hidden (call)) 1) (f #:size 2)"
     "((lambda (x) (x x)) (lambda (x) (x x)))"
     "(display (list (list \"one\" 1 (+ 1 2 3)) (list \"two\" 2 (+ 4 5 6)) (list \"three\" 3 (if (> 1 2) \"never happens\" (repeat 2 (lambda () (fd 1)))))))"
     "[a b] {c} a'b (λ x)")))

;; Which part of the text each block is.
(let* ((text "; a\n(define x 1)\n(if x ; b\n  (begin (fd 1) (rt 2))\n  '(3))\n#| c |# x  ")
       (blocks (scheme-string->blocks text))
       (spans (text-spans text blocks)))
  (check "spans" '(((0) "; a") ((1) "(define x 1)") ((2) "; b") ((3) "(if x ; b\n  (begin (fd 1) (rt 2))\n  '(3))")
                   ((3 0 0) "(fd 1)") ((3 0 1) "(rt 2)") ((3 1 0) "'(3)") ((4) "#| c |#") ((5) "x"))
         (map (lambda (span) (list (car span) (string-copy text (cadr span) (list-ref span 2)))) spans))
  (check "the block at a place" '(0 0 1 3 2 4 8 6)
         (map (lambda (i) (spans-row-at spans i)) '(0 3 5 17 24 40 200 58)))
  (check "the block around some text" '((3 0 0) (3) (3) #f)
         (map (lambda (place) (apply spans-path-at spans place)) '((36 42) (22 23) (29 50) (0 30)))))
(check "no spans" '(() ()) (list (text-spans "(" '()) (text-spans "" '())))
(for-each
 (lambda (code)
   (let ((blocks (scheme-string->blocks code)))
     (check (string-append "spans: " code) (map car (block-flatten blocks)) (map car (text-spans code blocks)))))
 corpus)

;; The compiler returns them with the code, past any lines it adds.
(call-with-values
 (lambda ()
   (compile-blocks '((repeat 2 ((if (form > step 1) ((dot 1)) ((begin ((dot 2) (dot 3))))) (change-by step 5) (say "é"))) (dot 4))))
 (lambda (code spans)
   (check "compiled code" (substring code 0 18) "(define step 0)\n(r")
   (check "compiled spans"
          '(((0 0 0 0 0) "(dot 1)") ((0 0 0 1 0) "(begin (dot 2) (dot 3))") ((0 0 0 1 0 0 0) "(dot 2)")
            ((0 0 0 1 0 0 1) "(dot 3)") ((0 0 1) "(set! step (+ step 5))") ((0 0 2) "(say \"é\")") ((1) "(dot 4)"))
          (map (lambda (span)
                 (let ((text (string-copy code (cadr span) (list-ref span 2))))
                   (list (car span)
                         (apply string-append
                                (let loop ((chars (string->list text)) (space? #f)) ; without its indentation
                                  (cond ((null? chars) '())
                                        ((memv (car chars) '(#\space #\newline)) (loop (cdr chars) #t))
                                        (else (cons (if space? (string #\space (car chars)) (string (car chars)))
                                                    (loop (cdr chars) #f)))))))))
               (list-tail spans 2)))))
(call-with-values (lambda () (compile-blocks '())) (lambda (code spans) (check "no blocks, no spans" spans '())))

;; The same data with every alias turned into its canonical name, for programs that bind none of them.
(define alias-names
  '((fd . forward) (bk . backward) (rt . turn-right) (right . turn-right) (lt . turn-left) (left . turn-left)
    (pu . pen-up) (pd . pen-down)))
(define (canonical form)
  (cond ((and (pair? form) (assq (car form) alias-names))
         => (lambda (alias) (cons (cdr alias) (canonical (cdr form)))))
        ((pair? form) (cons (canonical (car form)) (canonical (cdr form))))
        (else form)))

(define (written value)
  (let ((out (open-output-string)))
    (write value out)
    (get-output-string out)))
(define (cyclic? code) (string-contains? code "#0#"))

;; Every comment in the blocks, sorted out of their nesting.
(define (all-comments node)
  (cond ((and (pair? node) (eq? (car node) 'comment) (pair? (cdr node)) (string? (cadr node))) (list (cadr node)))
        ((pair? node) (append (all-comments (car node)) (all-comments (cdr node))))
        (else '())))

(for-each
 (lambda (code)
   (let* ((blocks (scheme-string->blocks code))
          (again (blocks->scheme-string blocks)))
     (check (string-append "loads: " code) #t (list? blocks))
     (check (string-append "blocks survive: " again) blocks (scheme-string->blocks again))
     (check (string-append "code settles: " code) again (blocks->scheme-string (scheme-string->blocks again)))
     (if (cyclic? code)
         (check "same cyclic data" (written (read-all code)) (written (read-all again)))
         (check (string-append "same data: " code) (canonical (read-all code)) (canonical (read-all again))))
     (for-each (lambda (row) (check "label" #t (string? (block-display-label (list-ref row 2) (car row) '()))))
               (block-flatten blocks))
     (for-each (lambda (row) (check "category" #t (symbol? (block-category (car (list-ref row 2))))))
               (block-flatten blocks))))
 corpus)

(for-each
 (lambda (starter)
   (let ((blocks (list-ref starter 2)))
     (check (car starter) blocks (scheme-string->blocks (blocks->scheme-string blocks)))))
 starters)
(for-each
 (lambda (type)
   (let ((blocks (list '(set-var step 1) (block-default-node type))))
     (check "default survives" blocks (scheme-string->blocks (blocks->scheme-string blocks)))))
 block-types)

(define numbers
  '("one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten" "eleven" "twelve" "thirteen" "fourteen"
    "fifteen" "sixteen" "seventeen"))
(let* ((code (let loop ((rest corpus)) (if (string-contains? (car rest) "; seventeen") (car rest) (loop (cdr rest)))))
       (comments (all-comments (scheme-string->blocks code))))
  (check "comment count" (length numbers) (length comments))
  (for-each
   (lambda (word)
     (check word #t (let loop ((rest comments))
                      (and (pair? rest) (or (string-contains? (car rest) word) (loop (cdr rest)))))))
   numbers))

;; Editing cannot let a comment swallow code.
(check "comment lines" ";a\n;(clear)\n(pen-up)\n" (blocks->scheme-string '((comment "a\n(clear)") (pen-up))))
(check "comment last in a body" "(repeat 2 (lambda ()\n  (clear)\n  ; x\n  ))\n"
       (blocks->scheme-string '((repeat 2 ((clear) (comment " x"))))))
(check "comment alone in a branch" '((if a ((comment "x")) ()))
       (scheme-string->blocks (blocks->scheme-string '((if a ((comment "x")) ())))))

;;; Layout
(for-each
 (lambda (code) (check "layout" code (blocks->scheme-string (scheme-string->blocks code))))
 '("; hi\n(define step 0)\n(forward (* step 4))\n(for-each display '(a b))\n"
   "(define (bit x)\n  (if x 1 0))\n"
   "(when (> step 10)\n  (color \"teal\")\n  (set! step 0))\n"
   "(cond\n  ((= x 1)\n    (forward 1))\n  (else\n    #f))\n"
   "(if x\n  (begin\n    ; why\n    (forward 1))\n  2)\n"
   "(display \"a long line of text that goes on and on\"\n  \"another long line of text that goes on and on\")\n"
   "(begin\n  (clear)\n  (home))\n"))

;;; Mistakes: (line column part-of-message)
(for-each
 (lambda (case)
   (let ((error (scheme-string->blocks (car case))))
     (check (string-append "is an error: " (car case)) #t (blocks-error? error))
     (check (car case) (cdr case)
            (list (blocks-error-line error) (blocks-error-column error)))
     (check "message" #t (> (string-length (blocks-error-message error)) 10))))
 '(("(" 1 1)
   (")" 1 1)
   ("(fd 10" 1 1)
   ("(fd 10))" 1 8)
   ("(clear)\n  (fd (+ 1 2)\n(rt 90)\n" 2 3)
   ("(repeat 4 (lambda ()\n  (fd 10)\n  (rt 90))" 1 1)
   ("(repeat 4\n  (lambda ()\n    (fd 10)\n" 2 3)
   ("(clear)\n(fd 10))\n(rt 90)" 2 8)
   ("; ( (\n\"(\" #\\( #| ( |#\n )" 3 2)
   ("#(1 2" 1 2)
   ("(say \"hi)\n" 1 6)
   ("(a |b)" 1 4)
   ("\n #| x" 2 2)
   ("(a #;)" 1 4)
   ("(a ')" 1 4)
   ("'" 1 1)
   ("( . a)" 1 3)
   ("(a . )" 1 4)
   ("(a . b c)" 1 4)
   ("#(a . b)" 1 5)
   ("." 1 1)
   ("(a\n #wat)" 2 2)
   ("#\\nope" 1 1)
   ("#u8(1 256)" 1 4)
   ("#0#" 1 1)
   ("#0=#0#" 1 1)
   ("(#0=a #0=b)" 1 7)
   ("\"\\q\"" 1 1)))

(define (nest n open close)
  (let loop ((n n) (text "x")) (if (= n 0) text (loop (- n 1) (string-append open text close)))))
(define (settles? code)
  (let ((blocks (scheme-string->blocks code)))
    (and (not (blocks-error? blocks)) (equal? blocks (scheme-string->blocks (blocks->scheme-string blocks))))))
;; Scheme's own reader stops at the same depth.
(check "deep" #t (settles? (nest 199 "(" ")")))
(check "deep functions" #t (settles? (nest 90 "(repeat 2 (lambda () " "))")))
(check "deep choices" #t (settles? (nest 190 "(if a b " ")")))
(check "deep quotes" #t (settles? (nest 199 "'" "")))
(check "too deep" #t (blocks-error? (scheme-string->blocks (nest 1000 "(" ")"))))
(check "too deep and open" #t (blocks-error? (scheme-string->blocks (nest 1000 "(" ""))))
(let* ((code (apply string-append (make-list 1500 "(repeat 2 (lambda ()\n  (forward 1)))\n")))
       (blocks (scheme-string->blocks code)))
  (check "long" 1500 (length blocks))
  (check "long code" #t (string=? code (blocks->scheme-string blocks))))

;;; Editing what was loaded
(define loaded
  (scheme-string->blocks
   "(define (f x) (fd x) (rt 90))\n(cond (a (clear)) (else (pu) (pd)))\n(begin (home))\n(if a (clear) (begin 1 2))\n(f (g 1))"))
(check "flatten loaded"
       '((0) (0 0 0) (0 0 1) (1) (1 0 0) (1 1 0) (1 1 1) (2) (2 0 0) (3) (3 0 0) (3 1 0) (3 1 1) (4))
       (map car (block-flatten loaded)))
(check "insert in a function" '(define-function (form f x) ((clear) (forward x) (turn-right 90)))
       (car (blocks-insert loaded '(0 0 0) '(clear))))
(check "insert in else" '(cond a ((clear)) else ((pen-up) (dot 2) (pen-down)))
       (cadr (blocks-insert loaded '(1 1 1) '(dot 2))))
(check "delete in begin" '(begin ()) (list-ref (blocks-delete loaded '(2 0 0)) 2))
(check "move up in a branch" '(if a ((clear)) ((value 2) (value 1)))
       (list-ref (blocks-move-up loaded '(3 1 1)) 3))
(check "move between bodies"
       '((define-function (form f x) ((turn-right 90))) (cond a ((clear) (forward x)) else ((pen-up) (pen-down))))
       (let ((moved (blocks-move-to loaded '(0 0 0) '(1 0 1)))) (list (car moved) (cadr moved))))
(check "move into itself" loaded (blocks-move-to loaded '(1) '(1 1 0)))
(check "no such body" loaded (blocks-insert loaded '(4 0 0) '(clear)))
(check "no body before the first" loaded (blocks-insert loaded '(3 -1 0) '(clear)))
(check "tweak in a function" '((define-function (form f) ((forward 70))))
       (blocks-tweak-param (scheme-string->blocks "(define (f) (fd 60))") '(0 0 0) 1))
(for-each
 (lambda (code)
   (check "an expression is not tweaked away" (scheme-string->blocks code)
          (blocks-tweak-param (scheme-string->blocks code) 0 1)))
 '("(color (pick 1))" "(color name)" "(fd (* 2 3))" "(f 1)" "(if a b)" "; x" "x"))
(check "loaded labels"
       '("define (f x)" "cond a" "begin" "if a then" "(f (g 1))" "forward 2 x x" "say hi" "set x to 2" "; hey" "x"
         "when x > 1")
       (map block-label
            (append loaded (scheme-string->blocks "(fd (* 2 x)) (say \"hi\") (set! x 2) ; hey\nx (when (> x 1) (clear))"))))

;; Programs run between frames: each update checks the previous starter and queues the next.
(define (result key) (cdr (assq key (qb/sandbox-result))))

(define (check-ran name)
  (check (string-append name " error") "" (result 'error))
  (check (string-append name " ok") #t (result 'ok?))
  (check (string-append name " cut short") '(#f #f) (list (result 'truncated-draw?) (result 'truncated-audio?)))
  (check (string-append name " draws") (and (member name '("Square" "Rainbow Star" "Two Colors" "Spiral" "Rainbow Flower")) #t)
         (pair? (qb/sandbox-turtle-ops)))
  (if (string=? name "Gates")
      (check "logic gates" '((0 "INPUT" #t) (1 "INPUT" #f) (2 "XOR" #t) (3 "LED" #t))
             (map (lambda (g) (list (car g) (cadr g) (list-ref g 4))) (qb/sandbox-logic-state))))
  (if (string=? name "Two Colors")
      (let ((colors (map (lambda (op) (list-tail op 7)) (qb/sandbox-turtle-ops))))
        (check "twelve sides" 12 (length colors))
        (check "both branches ran" #t
               (and (equal? (car colors) (list-ref colors 5))
                    (not (equal? (list-ref colors 5) (list-ref colors 6)))
                    (equal? (list-ref colors 6) (list-ref colors 11)))))))

;; Some programs that began as code run too.
(define waiting
  (append starters
          (list (list "Gates" "" logic-blocks))
          (map (lambda (name) (list name "" (scheme-string->blocks (cdr (assoc name scheme-starters)))))
               '("Rainbow Flower" "Truth Table" "Half Adder"))))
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
