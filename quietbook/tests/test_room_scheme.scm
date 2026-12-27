;;; Tests for (quietbook room-scheme). The first part drives the editor by hand; km-update then runs every starter in the
;;; real sandbox, one a frame.
(import (scheme base)
        (scheme read)
        (scheme write)
        (quietbook host)
        (quietbook input)
        (quietbook room-scheme)
        (quietbook scheme-syntax))

(define (check name got want)
  (unless (equal? got want)
    (let ((out (open-output-string)))
      (write got out)
      (display ", not " out)
      (write want out)
      (error (string-append name ": got " (get-output-string out))))))

(define (contains? text part)
  (let ((n (string-length part)))
    (let loop ((i 0))
      (and (<= (+ i n) (string-length text))
           (or (string=? part (string-copy text i (+ i n))) (loop (+ i 1)))))))

(define sticky (make-sticky-input))
(define room (room-scheme-init))
(define (reset! code)
  (set! sticky (make-sticky-input))
  (set! room (room-scheme-init))
  (room-scheme-load-code! room "Test" code))

;; One frame with these keys newly pressed and these held, then one with none.
(define (frame! pressed down mods text) (room-scheme-update! room 0.016 sticky pressed down mods text))
(define (press! . keys)
  (for-each (lambda (key) (frame! (list key) (list key) 0 "") (frame! '() '() 0 "")) keys))
(define (press-times! n key) (when (> n 0) (press! key) (press-times! (- n 1) key)))
(define (ctrl! key) (frame! (list key) (list key) mod-ctrl "") (frame! '() '() 0 ""))
(define (type! text) (frame! '() '() 0 text))
(define (lines) (room-scheme-lines room))
(define (cursor) (room-scheme-cursor room))
(define (pending?) (cdr (assq 'pending? (qb/sandbox-result))))

;;; First look

(check "first program" (room-scheme-title room) "Spiral")
(check "first code" (room-scheme-code room) (cdr (car scheme-starters)))
(check "first cursor" (cursor) '(0 . 0))
(check "opening the room runs nothing" (pending?) #f)
(check "first summary" (room-scheme-state-summary room)
       (string-append "starter=Spiral focus=editor lines=" (number->string (length (lines))) " repl=0 last-ok=none"))

;;; Editor

(reset! "")
(check "empty buffer has one line" (lines) '(""))
(check "loading queues a run" (pending?) #t)
(type! "(repeat 4")
(press! key-enter)
(check "Enter indents inside an open paren" (list (lines) (cursor)) '(("(repeat 4" "  ") (1 . 2)))
(type! "(lambda ()")
(press! key-enter)
(check "deeper" (list (lines) (cursor)) '(("(repeat 4" "  (lambda ()" "    ") (2 . 4)))
(type! "(fd 10)))")
(press! key-enter)
(check "closed parens go back to the edge" (cursor) '(3 . 0))
(press! key-backspace)
(check "Backspace joins lines" (list (length (lines)) (cursor)) '(3 (2 . 13)))
(press! key-home key-backspace)
(check "Backspace at the start keeps the text" (list (lines) (cursor))
       '(("(repeat 4" "  (lambda ()    (fd 10)))") (1 . 12)))
(reset! "(a   b)\n; (((\n\"(\"")
(press! key-right key-right key-enter)
(check "Enter drops the spaces it splits at" (lines) '("(a" "  b)" "; (((" "\"(\""))
(press! key-down key-end key-enter)
(check "parens in comments do not indent" (cursor) '(3 . 0))
(press! key-down key-end key-enter)
(check "nor in strings" (cursor) '(5 . 0))
(reset! (make-string 100 #\())
(press! key-end key-enter)
(check "indent is clamped" (cursor) '(1 . 40))

(reset! "abc\n\nlonger line")
(press! key-up key-left key-backspace key-home)
(check "top left edge" (list (lines) (cursor)) '(("abc" "" "longer line") (0 . 0)))
(press! key-end key-end)
(check "End" (cursor) '(0 . 3))
(press! key-down)
(check "Down clamps the column" (cursor) '(1 . 0))
(press! key-down key-end key-down key-right key-delete)
(check "bottom right edge" (list (length (lines)) (cursor)) '(3 (2 . 11)))
(press! key-up key-up key-right key-right key-right key-right)
(check "Right goes to the next line" (cursor) '(1 . 0))
(press! key-left)
(check "Left goes back" (cursor) '(0 . 3))
(press! key-delete)
(check "Delete joins lines" (list (lines) (cursor)) '(("abc" "longer line") (0 . 3)))
(press! key-home key-delete)
(check "Delete" (list (lines) (cursor)) '(("bc" "longer line") (0 . 0)))

(reset! "")
(type! "")
(type! "a\t\r\n\x7;`~")
(check "only plain characters are typed" (lines) '("a"))
(sticky-input-update! sticky mod-shift #f)
(sticky-input-update! sticky 0 #f)
(type! "99")
(check "Sticky Shift types a paren" (lines) '("a(9"))
(frame! '(120) '(120) mod-alt "x")
(check "shortcuts do not type" (lines) '("a(9"))

(room-scheme-load-code! room "Blocks" "(fd 1)\r\n\t(fd 2)\n")
(check "loaded" (list (room-scheme-title room) (lines) (cursor)) '("Blocks" ("(fd 1)" "  (fd 2)" "") (0 . 0)))
(room-scheme-load-code! room "Long" (make-string 200 #\newline))
(press-times! 150 key-down)
(check "a long way down" (cursor) '(150 . 0))
(room-scheme-load-code! room "Blocks" "(fd 3)")
(check "back at the top" (list (lines) (cursor)) '(("(fd 3)") (0 . 0)))

;;; Matching parens

(define nested '("(define (f x)" "  (g \")\" #\\) ; )" "     #| ( #| ( |# |# x))"))
(check "from the first" (scheme-find-matching-paren nested 0 0) '((0 . 0) (2 . 23)))
(check "from the last" (scheme-find-matching-paren nested 2 23) '((2 . 23) (0 . 0)))
(check "just after" (scheme-find-matching-paren nested 2 24) '((2 . 23) (0 . 0)))
(check "one inside" (scheme-find-matching-paren nested 0 8) '((0 . 8) (0 . 12)))
(check "between two, the one at the cursor" (scheme-find-matching-paren '("()()") 0 2) '((0 . 2) (0 . 3)))
(check "across lines" (scheme-find-matching-paren nested 1 2) '((1 . 2) (2 . 22)))
(for-each
 (lambda (place) (check "not a real paren" (scheme-find-matching-paren nested (car place) (cdr place)) #f))
 '((1 . 6) (1 . 11) (1 . 15) (2 . 8) (2 . 13) (0 . 3)))
(check "no partner" (scheme-find-matching-paren '("(()") 0 0) #f)
(check "too many" (scheme-find-matching-paren '("())") 0 3) #f)
(check "escaped quote" (scheme-find-matching-paren '("(\"\\\")\" 1)") 0 0) '((0 . 0) (0 . 8)))
(check "unfinished" (map (lambda (text) (scheme-find-matching-paren (list text) 0 0))
                         '("" "(\"" "(#|" "(#\\" "(#" "(;" "(\"\\"))
       '(#f #f #f #f #f #f #f))

;;; Starters

(define (read-all code)
  (let ((in (open-input-string code)))
    (let loop ((forms '()))
      (let ((form (read in)))
        (if (eof-object? form) (reverse forms) (loop (cons form forms)))))))
(check "starters" (map car scheme-starters)
       '("Spiral" "Rainbow Flower" "Melody" "Truth Table" "Factorial" "Half Adder"))
(for-each (lambda (starter)
            (check (string-append (car starter) " has code") (> (length (read-all (cdr starter))) 1) #t))
          scheme-starters)
(define (has-alias? form)
  (if (pair? form)
      (or (has-alias? (car form)) (has-alias? (cdr form)))
      (and (memq form '(fd bk lt rt left right pu pd)) #t)))
(for-each (lambda (starter)
            (check (string-append (car starter) " has no alias") (has-alias? (read-all (cdr starter))) #f))
          scheme-starters)

(set! room (room-scheme-init))
(define (cycle!) (press! key-f2) (room-scheme-title room))
(check "F2 visits every starter"
       (let* ((a (cycle!)) (b (cycle!)) (c (cycle!)) (d (cycle!)) (e (cycle!)) (f (cycle!))) (list a b c d e f))
       '("Rainbow Flower" "Melody" "Truth Table" "Factorial" "Half Adder" "Spiral"))
(type! "(fd 5)")
(define mine (room-scheme-code room))
(press-times! 6 key-f2)
(check "F2 keeps what a kid changed" (room-scheme-code room) mine)
(room-scheme-load-code! room "My blocks" "(fd 1)")
(room-scheme-load-code! room "My blocks" "(fd 2)")
(press! key-f2)
(check "graduating keeps it too" (list (room-scheme-title room) (room-scheme-code room)) (list "Spiral" mine))
(press-times! 6 key-f2)
(check "and comes around once" (list (room-scheme-title room) (room-scheme-code room)) '("My blocks" "(fd 2)"))
(set! room (room-scheme-init))
(press-times! (string-length (room-scheme-code room)) key-delete)
(check "all gone" (lines) '(""))
(press-times! 6 key-f2)
(check "an emptied starter comes back" (room-scheme-code room) (cdr (car scheme-starters)))

;;; REPL

(reset! "(fd 1)")
(press! key-tab)
(check "Tab" (room-scheme-focus room) 'repl)
(press! key-up key-down key-enter)
(check "nothing to submit" (list (room-scheme-repl-line room) (room-scheme-repl-history room)) '("" ()))
(type! "(fd 1x")
(press! key-backspace)
(type! ")")
(press! key-home key-right)
(type! "b")
(check "the line can be edited in the middle" (room-scheme-repl-line room) "(bfd 1)")
(press! key-backspace key-enter)
(type! "(fd 2)")
(press! key-enter)
(check "submitting clears" (list (room-scheme-repl-line room) (room-scheme-repl-history room)) '("" ("(fd 2)" "(fd 1)")))
(type! "half")
(define (recall! key) (press! key) (room-scheme-repl-line room))
(check "Up and Down"
       (let* ((a (recall! key-up)) (b (recall! key-up)) (c (recall! key-up)) (d (recall! key-down)) (e (recall! key-down))
              (f (recall! key-down)))
         (list a b c d e f))
       '("(fd 2)" "(fd 1)" "(fd 1)" "(fd 2)" "" ""))
(check "the editor is untouched" (lines) '("(fd 1)"))
(press! key-tab)
(check "Tab again" (room-scheme-focus room) 'editor)
(press! key-tab)
(define (submit-all! n end)
  (when (< n end)
    (qb/sandbox-reset!) ; nothing drains the queue here
    (type! (number->string n))
    (press! key-enter)
    (submit-all! (+ n 1) end)))
(submit-all! 0 40)
(check "history is bounded" (list (length (room-scheme-repl-history room)) (car (room-scheme-repl-history room)))
       '(32 "39"))
(define (fill-queue!) (when (qb/sandbox-run! "1") (fill-queue!)))
(fill-queue!)
(type! "late")
(press! key-enter)
(check "a full queue keeps the line" (list (room-scheme-repl-line room) (string? (room-scheme-message room))) '("late" #t))

;;; Running and saving

(define (queued? act!) (reset! "(fd 1)") (qb/sandbox-reset!) (set! room (room-scheme-init)) (act!) (room-scheme-running? room))
(check "idle" (queued? (lambda () #t)) #f)
(check "Ctrl+Enter" (queued? (lambda () (ctrl! key-enter))) #t)
(check "Ctrl+Enter does not split the line" (room-scheme-code room) (cdr (car scheme-starters)))
(check "F5" (queued? (lambda () (press! key-f5))) #t)
(reset! "(display \"hi\")\n(fd 1)")
(ctrl! 115)
(check "saved" (qb/storage-load "explorer" "scheme-latest.scm") "(display \"hi\")\n(fd 1)")
(check "saving says so" (room-scheme-message room) "Saved")
(frame! '(115) '(115) mod-ctrl "")
(qb/storage-save! "explorer" "scheme-latest.scm" "x")
(frame! '(115) '(115) mod-ctrl "")
(check "holding Ctrl+S saves once" (qb/storage-load "explorer" "scheme-latest.scm") "x")
(room-scheme-update! room 60 sticky '() '() 0 "")
(check "the message goes away" (room-scheme-message room) #f)
(set! room (room-scheme-init "../bad"))
(ctrl! 115)
(check "a failed save says so" (room-scheme-message room) "Could not save")

;; Without extra arguments the room reads the real keyboard, which is idle in a headless run.
(define idle (room-scheme-state-summary room))
(room-scheme-update! room 0.016 sticky)
(check "idle keyboard" (room-scheme-state-summary room) idle)

;;; Syntax highlighting & caching

(reset! "(define (demo) (foward 50))")
(check "editor tokens match scheme-tokenize-lines"
       (room-scheme-tokens room)
       (scheme-tokenize-lines (lines)))
(check "undefined spans computed on load"
       (room-scheme-undefined-spans room)
       '((0 16 6 "foward" "forward")))
(define toks-before (room-scheme-tokens room))
(define spans-before (room-scheme-undefined-spans room))
(frame! '() '() 0 "")
(press! key-right key-right key-left)
(check "editor tokens cached across idle frames and cursor moves"
       (eq? (room-scheme-tokens room) toks-before) #t)
(check "undefined spans cached across idle frames and cursor moves"
       (eq? (room-scheme-undefined-spans room) spans-before) #t)
(press! key-end)
(type! " ; hi")
(check "editing updates cached tokens"
       (eq? (room-scheme-tokens room) toks-before) #f)
(check "updated editor tokens match scheme-tokenize-lines"
       (room-scheme-tokens room)
       (scheme-tokenize-lines (lines)))

;; REPL token caching
(press! key-tab)
(type! "(fd 10)")
(check "REPL tokens match scheme-tokenize-lines"
       (room-scheme-repl-tokens room)
       (car (scheme-tokenize-lines '("(fd 10)"))))
(define repl-toks-before (room-scheme-repl-tokens room))
(frame! '() '() 0 "")
(press! key-left key-right)
(check "REPL tokens cached across idle frames and cursor moves"
       (eq? (room-scheme-repl-tokens room) repl-toks-before) #t)
(type! " ")
(check "REPL tokens update on edit"
       (eq? (room-scheme-repl-tokens room) repl-toks-before) #f)
(press! key-enter)
(check "REPL tokens update on submit"
       (room-scheme-repl-tokens room) '())
(press! key-up)
(check "REPL tokens update on history recall"
       (room-scheme-repl-tokens room)
       (car (scheme-tokenize-lines '("(fd 10) "))))

;;; Red squigglies & inline caret hint

(reset! "(define (ok x) (+ x 1))\n(ok 2) (fd 5) 'nope\n(foward 50)\n(zzzz-nope 1)")
(check "defined/builtin/standard/quoted symbols have no squigglies"
       (room-scheme-undefined-spans room)
       '((2 1 6 "foward" "forward")
         (3 1 9 "zzzz-nope" #f)))
;; Caret on row 0 col 0 is outside any span
(check "no hint when caret outside spans" (room-scheme-undef-hint room) #f)
(press! key-down key-down) ; row 2, col 0 (before 'f' in foward)
(check "no hint just before opening paren" (room-scheme-undef-hint room) #f)
(press! key-right) ; row 2, col 1 (start of foward)
(check "hint at start of undefined span with fuzzy suggestion"
       (room-scheme-undef-hint room)
       "Undefined: foward (did you mean forward?)")
(press! key-right key-right key-right) ; row 2, col 4 (inside foward)
(check "hint inside undefined span"
       (room-scheme-undef-hint room)
       "Undefined: foward (did you mean forward?)")
(press! key-right key-right key-right) ; row 2, col 7 (adjacent after foward)
(check "hint adjacent to end of undefined span"
       (room-scheme-undef-hint room)
       "Undefined: foward (did you mean forward?)")
(check "state summary unchanged with active undefined hint"
       (room-scheme-state-summary room)
       "starter=Test focus=editor lines=4 repl=0 last-ok=none")
(press! key-right) ; row 2, col 8 (past foward)
(check "no hint past undefined span" (room-scheme-undef-hint room) #f)
(press! key-down key-home key-right) ; row 3, col 1 (start of zzzz-nope)
(check "hint without suggestion omits did you mean"
       (room-scheme-undef-hint room)
       "Undefined: zzzz-nope")
(press! key-tab)
(check "no undefined hint when REPL is focused" (room-scheme-undef-hint room) #f)

;;; Mouse helpers (screen 1280x800: left-width=704, prompt-top=688, editor-rows=28,
;;; gutter-width=48, pad=12, char-width=12, line-height=22, prompt-text-x=60, prompt-y=770)

(define (mouse-frame! pressed down mods text mouse)
  (room-scheme-update! room 0.016 sticky pressed down mods text mouse))
(define (m-click! x y)
  (mouse-frame! '() '() 0 "" (list x y #t #t #f 0))
  (mouse-frame! '() '() 0 "" (list x y #f #f #t 0)))
(define (m-drag! x1 y1 x2 y2)
  (mouse-frame! '() '() 0 "" (list x1 y1 #t #t #f 0))
  (mouse-frame! '() '() 0 "" (list x2 y2 #f #t #f 0))
  (mouse-frame! '() '() 0 "" (list x2 y2 #f #f #t 0)))
(define (m-scroll! x y sy)
  (mouse-frame! '() '() 0 "" (list x y #f #f #f sy)))
(define (ex col) (+ 48 (* 12 col)))
(define (ey row) (+ 64 (* 22 row)))

;;; Click-to-focus & cursor placement

(reset! "(fd 10)\n(rt 90)\n(color \"teal\")")
(m-click! (ex 4) (ey 1))
(check "click editor row 1 col 4" (list (room-scheme-focus room) (cursor)) '(editor (1 . 4)))
(m-click! 10 (ey 2))
(check "click gutter clamps to col 0" (cursor) '(2 . 0))
(m-click! 690 (ey 0))
(check "click past end of line clamps to line length" (cursor) '(0 . 7))
(m-click! (ex 2) 500)
(check "click below last line clamps to last row" (cursor) '(2 . 2))

;; Click in REPL focuses repl and positions prompt caret
(m-click! (+ 60 (* 12 3)) 770)
(check "click empty prompt focuses repl at col 0"
       (list (room-scheme-focus room) (room-scheme-repl-cursor room)) '(repl 0))
(type! "(fd 99)")
(m-click! (+ 60 (* 12 2)) 770)
(check "click prompt places repl caret at col 2" (room-scheme-repl-cursor room) 2)
(m-click! 690 770)
(check "click right of prompt clamps to prompt length" (room-scheme-repl-cursor room) 7)
(m-click! (ex 1) (ey 0))
(check "click back in editor restores editor focus"
       (list (room-scheme-focus room) (cursor)) '(editor (0 . 1)))

;; Horizontal skip respected when clicking on a long line
(reset! (make-string 80 #\a))
(press! key-end) ; col 80, skip = 80 - 53 + 1 = 28
(m-click! (ex 5) (ey 0))
(check "click respects horizontal skip" (cursor) '(0 . 33))

;; 4-arg room-scheme-update! ignores mouse (backward compatibility with shell.sld)
(frame! '() '() 0 "")
(check "4-arg update preserves focus and cursor"
       (list (room-scheme-focus room) (cursor)) '(editor (0 . 33)))

;;; Click-and-drag text selection & editing

(reset! "(foward 50)\n(rt 90)")
;; Forward drag across "foward" (cols 1..7)
(m-drag! (ex 1) (ey 0) (ex 7) (ey 0))
(check "forward drag selection" (room-scheme-selection room) '((0 . 1) . (0 . 7)))
(check "drag cursor at end" (cursor) '(0 . 7))
(type! "forward")
(check "typing replaces selection and clears it"
       (list (lines) (cursor) (room-scheme-selection room) (room-scheme-undefined-spans room))
       '(("(forward 50)" "(rt 90)") (0 . 8) #f ()))

;; Backward drag across "50" (col 11 back to col 9)
(m-drag! (ex 11) (ey 0) (ex 9) (ey 0))
(check "backward drag normalizes selection" (room-scheme-selection room) '((0 . 9) . (0 . 11)))
(press! key-backspace)
(check "Backspace deletes selected range"
       (list (lines) (cursor) (room-scheme-selection room))
       '(("(forward )" "(rt 90)") (0 . 9) #f))

;; Delete removes selected range
(m-drag! (ex 1) (ey 0) (ex 8) (ey 0))
(press! key-delete)
(check "Delete deletes selected range"
       (list (lines) (cursor) (room-scheme-selection room))
       '(("( )" "(rt 90)") (0 . 1) #f))

;; Multi-line drag + Backspace joins lines cleanly
(reset! "(fd 10)\n(rt 20)\n(lt 30)")
(m-drag! (ex 4) (ey 0) (ex 4) (ey 1))
(check "multi-line selection" (room-scheme-selection room) '((0 . 4) . (1 . 4)))
(press! key-backspace)
(check "Backspace deletes multi-line selection"
       (list (lines) (cursor) (room-scheme-selection room))
       '(("(fd 20)" "(lt 30)") (0 . 4) #f))

;; Enter replaces selection and splits/indents line
(reset! "(fd 999)")
(m-drag! (ex 4) (ey 0) (ex 7) (ey 0))
(press! key-enter)
(check "Enter replaces selection and splits with indent"
       (list (lines) (cursor) (room-scheme-selection room))
       '(("(fd " "  )") (1 . 2) #f))

;; Navigation keys and plain click clear selection
(reset! "(fd 10)\n(rt 20)")
(m-drag! (ex 1) (ey 0) (ex 5) (ey 0))
(press! key-left)
(check "Left collapses selection to start"
       (list (cursor) (room-scheme-selection room)) '((0 . 1) #f))
(m-drag! (ex 1) (ey 0) (ex 5) (ey 0))
(press! key-right)
(check "Right collapses selection to end"
       (list (cursor) (room-scheme-selection room)) '((0 . 5) #f))
(m-drag! (ex 1) (ey 0) (ex 5) (ey 0))
(press! key-home)
(check "Home clears selection" (list (cursor) (room-scheme-selection room)) '((0 . 0) #f))
(m-drag! (ex 1) (ey 0) (ex 5) (ey 0))
(press! key-end)
(check "End clears selection" (list (cursor) (room-scheme-selection room)) '((0 . 7) #f))
(m-drag! (ex 1) (ey 0) (ex 5) (ey 0))
(press! key-down)
(check "Down clears selection" (list (cursor) (room-scheme-selection room)) '((1 . 5) #f))
(m-drag! (ex 1) (ey 1) (ex 5) (ey 1))
(press! key-up)
(check "Up clears selection" (list (cursor) (room-scheme-selection room)) '((0 . 5) #f))
(m-drag! (ex 1) (ey 0) (ex 5) (ey 0))
(m-click! (ex 2) (ey 0))
(check "plain click clears selection" (list (cursor) (room-scheme-selection room)) '((0 . 2) #f))

;; Dragging from outside the editor does not start a selection
(m-drag! 900 200 (ex 6) (ey 0))
(check "drag starting outside editor creates no selection" (room-scheme-selection room) #f)

;;; Editor & console scroll wheel

(define sixty-lines
  (let loop ((n 0) (s ""))
    (if (= n 60) s (loop (+ n 1) (string-append s "(fd " (number->string n) ")\n")))))
(reset! sixty-lines) ; 61 lines total, editor-rows = 28, max-scroll = 33
(m-scroll! 200 200 5)
(check "wheel up at top stays at 0" (room-scheme-editor-scroll room) 0)
(m-scroll! 200 200 -1)
(check "wheel down scrolls editor by 3" (room-scheme-editor-scroll room) 3)
(frame! '() '() 0 "")
(frame! '() '() 0 "")
(check "editor scroll does not snap back on idle frames" (room-scheme-editor-scroll room) 3)
(room-scheme-draw room) ; scrolled editor with caret off-screen above
(m-click! (ex 0) (ey 0))
(check "clicking visible top row after wheel down hits scrolled row" (cursor) '(3 . 0))
(m-scroll! 200 200 -4) ; scroll down to 15 (caret on row 3 now off-screen)
(check "wheel down scrolls further" (room-scheme-editor-scroll room) 15)
(press! key-down)
(check "keyboard caret move snaps scroll back to show caret"
       (<= (room-scheme-editor-scroll room) (car (cursor)) (+ (room-scheme-editor-scroll room) 27)) #t)
(m-scroll! 200 200 -100)
(check "wheel down clamps to max-scroll" (room-scheme-editor-scroll room) 33)
(m-scroll! 200 200 100)
(check "wheel up clamps to 0" (room-scheme-editor-scroll room) 0)
(m-scroll! 900 200 -3) ; over turtle canvas, not editor or console
(check "wheel over canvas does not scroll editor or console"
       (list (room-scheme-editor-scroll room) (room-scheme-console-scroll room)) '(0 0))

(reset! "(fd 1)")
(m-scroll! 200 200 -5)
(check "wheel down on short buffer stays at 0" (room-scheme-editor-scroll room) 0)

;;; Clickable toolbar pills: Run (F5), Next (F2), Save (Ctrl+S)

(define (pill-target action)
  (let loop ((ts (room-scheme-targets)))
    (if (eq? (list-ref (car ts) 4) action) (car ts) (loop (cdr ts)))))
(define (click-pill! action)
  (let ((t (pill-target action)))
    (m-click! (+ (car t) (/ (list-ref t 2) 2))
              (+ (cadr t) (/ (list-ref t 3) 2)))))

(let ((run-t (pill-target 'run))
      (next-t (pill-target 'next))
      (save-t (pill-target 'save)))
  (check "all toolbar pills inside header bar"
         (and (<= 0 (cadr run-t)) (< (+ (cadr run-t) (list-ref run-t 3)) 48)
              (<= 0 (cadr next-t)) (< (+ (cadr next-t) (list-ref next-t 3)) 48)
              (<= 0 (cadr save-t)) (< (+ (cadr save-t) (list-ref save-t 3)) 48))
         #t)
  (check "toolbar pills ordered left-to-right without overlap"
         (and (> (car run-t) 200)
              (<= (+ (car run-t) (list-ref run-t 2)) (car next-t))
              (<= (+ (car next-t) (list-ref next-t 2)) (car save-t))
              (< (+ (car save-t) (list-ref save-t 2)) 1280))
         #t))

(qb/sandbox-reset!)
(set! room (room-scheme-init))
(click-pill! 'run)
(check "Run pill queues sandbox run" (room-scheme-running? room) #t)
(click-pill! 'next)
(check "Next pill advances starter" (room-scheme-title room) "Rainbow Flower")
(click-pill! 'save)
(check "Save pill saves current code"
       (list (room-scheme-message room) (qb/storage-load "explorer" "scheme-latest.scm"))
       (list "Saved" (room-scheme-code room)))

;; Draw check covering syntax highlighting, squigglies (visible & skip/scroll clipped), selection, and pills.
(reset! "(define long-a (foward 10))\n(display \"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\") (badcall 1)\n(foo 2)")
(press! key-down key-end) ; skip > 0, clips squiggly on row 0/2
(room-scheme-draw room)
(m-drag! (ex 28) (ey 0) (ex 36) (ey 1)) ; active multi-line selection
(room-scheme-draw room)

;;; Friendly errors

(define (hint-has? message part) (contains? (scheme-friendly-error message) part))
(check "missing )" (hint-has? "summa_scheme_read - input ended inside a list" "needs a )") #t)
(check "extra )" (hint-has? "summa_scheme_read - unbalanced close paren" "one ) too many") #t)
(check "missing quote" (hint-has? "summa_scheme_read - string was not closed" "\"") #t)
(check "unbound" (hint-has? "Unbound variable: fdd" "\"fdd\"") #t)
(check "unbound set!" (hint-has? "set! - unbound variable: n" "\"n\"") #t)
(for-each (lambda (message) (check message (> (string-length (scheme-friendly-error message)) 10) #t))
          '("" "oh no" "+ - expects numeric arguments" "Unbound variable: "))

;;; Between frames: real errors, every starter, then the REPL on top of the last one.

(define (result key) (cdr (assq key (qb/sandbox-result))))
(define (console) (room-scheme-console room 44))
(define (console-has? part)
  (let loop ((rows (console))) (and (pair? rows) (or (contains? (car rows) part) (loop (cdr rows))))))

(define (starter-check name)
  (check (string-append name " runs: " (result 'error)) (result 'ok?) #t)
  (check (string-append name " drops nothing") (or (result 'truncated-draw?) (result 'truncated-audio?)) #f)
  (cond ((member name '("Spiral" "Rainbow Flower"))
         (check (string-append name " draws") (> (length (qb/sandbox-turtle-ops)) 40) #t))
        ((string=? name "Truth Table")
         (check "truth table" (console)
                '("A B | AND OR XOR" "0 0 |  0  0   0" "0 1 |  0  1   1" "1 0 |  0  1   1" "1 1 |  1  1   0")))
        ((string=? name "Factorial") (check "factorial" (console) '("=> 720")))
        ((string=? name "Half Adder")
         (check "adder" (console) '("1 + 1" "Sum: 0" "Carry: 1"))
         (check "gates" (length (qb/sandbox-logic-state)) 6))))

;; Each step is (act . check): the check runs one frame after the act.
(define (code! code) (lambda () (room-scheme-load-code! room "Test" code)))
(define steps
  (append
   (list (cons (code! "(fd 10")
               (lambda ()
                 (check "real missing )" (console-has? "needs a )") #t)
                 (check "keeps the message" (console-has? "input ended inside a list") #t)))
         (cons (code! "(define (f) (+ 1 (f)))\n(f)")
               (lambda ()
                 (check "endless recursion" (console-has? "recursion limit") #t)
                 (check "says nothing about Scheme" (console-has? "scheme") #f)))
         (cons (code! "(fdd 10)")
               (lambda ()
                 (check "real unbound" (console-has? "\"fdd\"") #t)
                 (check "summary after an error" (room-scheme-state-summary room)
                        "starter=Test focus=editor lines=1 repl=0 last-ok=#f"))))
   (map (lambda (starter)
          (cons (lambda () (press! key-f2))
                (lambda ()
                  (check "in order" (room-scheme-title room) (car starter))
                  (starter-check (car starter)))))
        scheme-starters)
   (list (cons (lambda ()
                 (press! key-tab)
                 (type! "(begin (repeat 20 (lambda () (display \"line\\n\"))) (fd 5) (+ 1 (gate-count)))")
                 (press! key-enter))
               (lambda ()
                 (check "the REPL builds on what the editor made" (result 'result) "7")
                 (check "and draws on" (length (qb/sandbox-turtle-ops)) 1)
                 (check "last summary" (contains? (room-scheme-state-summary room) "focus=repl") #t)
                 (check "last ok" (contains? (room-scheme-state-summary room) "repl=1 last-ok=#t") #t)
                 (check "console starts at bottom" (room-scheme-console-scroll room) 0)
                 (m-scroll! 900 600 1)
                 (check "console wheel up scrolls back" (room-scheme-console-scroll room) 3)
                 (room-scheme-draw room)
                 (m-scroll! 900 600 10)
                 (check "console wheel up clamps to max" (room-scheme-console-scroll room) 10)
                 (m-scroll! 900 600 -1)
                 (check "console wheel down moves toward bottom" (room-scheme-console-scroll room) 7)
                 (m-scroll! 900 600 -10)
                 (check "console wheel down clamps to 0" (room-scheme-console-scroll room) 0)
                 (m-scroll! 900 200 2)
                 (check "wheel over canvas ignores console" (room-scheme-console-scroll room) 0)
                 (m-scroll! 900 600 1))))))

(define then #f)
(define (km-update dt)
  (unless then
    (qb/sandbox-reset!)
    (set! room (room-scheme-init)))
  (when then
    (frame! '() '() 0 "")
    (check "finished" (room-scheme-running? room) #f)
    (then))
  (cond ((pair? steps)
         ((car (car steps)))
         (set! then (cdr (car steps)))
         (set! steps (cdr steps)))
        (else (set! then (lambda () #t)))))

(define (km-draw)
  (room-scheme-draw room)
  (km/set-state! "steps-left" (length steps)))
