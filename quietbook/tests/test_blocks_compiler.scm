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

;;; ── Compiling ──────────────────────────────────────────────────────────────

(check "empty" ";; Add a block to begin!\n" (blocks->scheme-string '()))
(check "flat"
       "(clear)\n(fd 60)\n(bk 20)\n(rt 90)\n(lt 45)\n(color \"teal\")\n(pen-up)\n(pen-down)\n(dot 10)\n(circle 36)\n"
       (blocks->scheme-string
        '((clear) (forward 60) (backward 20) (turn-right 90) (turn-left 45) (color "teal")
          (pen-up) (pen-down) (dot 10) (circle 36))))
(check "sound" "(note \"c4\")\n(drum \"bongo\")\n(say \"hello\")\n"
       (blocks->scheme-string '((note "c4") (drum "bongo") (say "hello"))))
(check "gates"
       "(gate-reset!)\n(gate-add \"AND\" 10 -20)\n(gate-wire 0 2 1)\n(gate-set 0 #t)\n(gate-set 1 #f)\n(gate-tick 4)\n"
       (blocks->scheme-string
        '((gate-reset) (gate-add "AND" 10 -20) (gate-wire 0 2 1) (gate-set 0 #t) (gate-set 1 #f) (gate-tick 4))))
(check "repeat" "(repeat 4 (lambda ()\n  (fd 60)\n  (rt 90)))\n"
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
(check "set-var" "(define step 20)\n(fd step)\n" (blocks->scheme-string '((set-var step 20) (forward step))))
(check "nested set-var"
       "(define b 0)\n(define a 1)\n(repeat 2 (lambda ()\n  (fd 10)\n  (set! a 2)\n  (set! b 3)\n  (set! b 4)))\n"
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

;;; ── Starters ───────────────────────────────────────────────────────────────

(define starters (block-starters))
(check "starter names" '("Square" "Rainbow Star" "Drum & Melody" "Logic Gate" "Spiral") (map car starters))
(check "square" "(clear)\n(color \"teal\")\n(repeat 4 (lambda ()\n  (fd 80)\n  (rt 90)))\n"
       (blocks->scheme-string (list-ref (car starters) 2)))
(let ((forms (read-all (blocks->scheme-string (list-ref (list-ref starters 3) 2)))))
  (for-each
   (lambda (name) (check "logic starter" #t (pair? (assq name forms))))
   '(gate-reset! gate-add gate-wire gate-set gate-tick if)))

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
