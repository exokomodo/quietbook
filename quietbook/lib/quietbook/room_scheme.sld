;;; (quietbook room-scheme) — write Scheme in an editor, try single lines at a prompt, and see what they draw, print, and
;;; build. Programs never run here: they are queued with qb/sandbox-run!, and the host runs them between frames.
(define-library (quietbook room-scheme)
  (export room-scheme-init room-scheme-update! room-scheme-draw room-scheme-state-summary room-scheme-load-code!
          room-scheme-title room-scheme-focus room-scheme-lines room-scheme-code room-scheme-cursor
          room-scheme-repl-line room-scheme-repl-history room-scheme-running? room-scheme-message room-scheme-console
          scheme-starters scheme-find-matching-paren scheme-friendly-error)
  (import (scheme base) (scheme inexact)
          (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input))
  (begin
    (define header-height 48)
    (define pad 12)
    (define char-width 12) ; the built-in font at scale 2
    (define char-height 14)
    (define line-height 22)
    (define gutter-width 48)
    (define cheat-height 36)
    (define max-indent 40)
    (define max-repl-history 32)
    (define shown-repl-history 3)
    (define message-seconds 3)

    ;;; Starters

    (define (code . lines) (join-lines lines))

    (define (join-lines lines)
      (if (null? lines)
          ""
          (apply string-append (car lines)
                 (let loop ((rest (cdr lines)))
                   (if (null? rest) '() (cons "\n" (cons (car rest) (loop (cdr rest)))))))))

    ;; A list of (title . code).
    (define scheme-starters
      (list
       (cons "Spiral"
             (code "; A spiral. What happens if 91 is 121?"
                   "(define colors"
                   "  (vector \"teal\" \"coral\" \"plum\" \"gold\"))"
                   "(define step 0)"
                   ""
                   "(repeat 60"
                   "  (lambda ()"
                   "    (color (vector-ref colors (modulo step 4)))"
                   "    (fd (* step 4))"
                   "    (rt 91)"
                   "    (set! step (+ step 1))))"))
       (cons "Rainbow Flower"
             (code "; One petal, turned around the middle."
                   "(define (petal)"
                   "  (repeat 2"
                   "    (lambda ()"
                   "      (repeat 9 (lambda () (fd 16) (rt 10)))"
                   "      (rt 90))))"
                   ""
                   "(for-each"
                   "  (lambda (name)"
                   "    (color name)"
                   "    (petal)"
                   "    (rt 45))"
                   "  '(rose coral gold olive sage teal sky plum))"))
       (cons "Melody"
             (code "; Notes from one run ring out together."
                   "; Try other notes: d4, a4, or e5."
                   "(say \"Here is a song\")"
                   "(drum 'kick)"
                   "(drum 'chime)"
                   ""
                   "(for-each"
                   "  (lambda (name) (note name 2))"
                   "  '(c4 e4 g4 c5))"))
       (cons "Truth Table"
             (code "; 1 means true, and 0 means false."
                   "(define (both a b) (and a b))"
                   "(define (either a b) (or a b))"
                   "(define (differ a b) (not (eq? a b)))"
                   "(define (bit x) (if x 1 0))"
                   ""
                   "(define (show . items) (for-each display items))"
                   ""
                   "(define (row a b)"
                   "  (show (bit a) \" \" (bit b) \" |  \""
                   "        (bit (both a b)) \"  \""
                   "        (bit (either a b)) \"   \""
                   "        (bit (differ a b)) \"\\n\"))"
                   ""
                   "(show \"A B | AND OR XOR\\n\")"
                   "(row #f #f)"
                   "(row #f #t)"
                   "(row #t #f)"
                   "(row #t #t)"))
       (cons "Factorial"
             (code "; 6 x 5 x 4 x 3 x 2 x 1"
                   "; fact uses a smaller fact to find its answer."
                   "(define (fact n)"
                   "  (if (= n 0)"
                   "      1"
                   "      (* n (fact (- n 1)))))"
                   ""
                   "(fact 6)"))
       (cons "Half Adder"
             (code "; Two gates that add 1 + 1. Try #f in gate-set."
                   "(gate-reset!)"
                   "(define a (gate-add \"INPUT\" 0 0))"
                   "(define b (gate-add \"INPUT\" 0 100))"
                   "(define sum (gate-add \"XOR\" 140 0))"
                   "(define carry (gate-add \"AND\" 140 100))"
                   "(define sum-led (gate-add \"LED\" 280 0))"
                   "(define carry-led (gate-add \"LED\" 280 100))"
                   ""
                   "(gate-wire a sum 0)"
                   "(gate-wire b sum 1)"
                   "(gate-wire a carry 0)"
                   "(gate-wire b carry 1)"
                   "(gate-wire sum sum-led 0)"
                   "(gate-wire carry carry-led 0)"
                   ""
                   "(gate-set a #t)"
                   "(gate-set b #t)"
                   "(gate-tick 4)"
                   ""
                   "(define (bit id) (if (gate-out id) 1 0))"
                   "(for-each display"
                   "  (list (bit a) \" + \" (bit b)"
                   "        \"\\nSum: \" (bit sum-led)"
                   "        \"\\nCarry: \" (bit carry-led)))"))))

    ;;; Parentheses

    ;; Calls (found open close) for each matching pair, inner ones first, and returns how many are still open at the end.
    ;; Skips strings, comments, and characters such as #\(.
    (define (scan-parens text found)
      (let ((end (string-length text)))
        (define (at? i ch) (and (< i end) (char=? (string-ref text i) ch)))
        (define (skip-line i) (if (or (>= i end) (at? i #\newline)) i (skip-line (+ i 1))))
        (define (skip-string i)
          (cond ((>= i end) i)
                ((at? i #\\) (skip-string (+ i 2)))
                ((at? i #\") (+ i 1))
                (else (skip-string (+ i 1)))))
        (define (skip-block i depth)
          (cond ((or (= depth 0) (>= i end)) i)
                ((and (at? i #\|) (at? (+ i 1) #\#)) (skip-block (+ i 2) (- depth 1)))
                ((and (at? i #\#) (at? (+ i 1) #\|)) (skip-block (+ i 2) (+ depth 1)))
                (else (skip-block (+ i 1) depth))))
        (let loop ((i 0) (open '()))
          (if (>= i end)
              (length open)
              (case (string-ref text i)
                ((#\() (loop (+ i 1) (cons i open)))
                ((#\))
                 (when (pair? open) (found (car open) i))
                 (loop (+ i 1) (if (pair? open) (cdr open) open)))
                ((#\;) (loop (skip-line i) open))
                ((#\") (loop (skip-string (+ i 1)) open))
                ((#\#)
                 (cond ((at? (+ i 1) #\\) (loop (+ i 3) open))
                       ((at? (+ i 1) #\|) (loop (skip-block (+ i 2) 1) open))
                       (else (loop (+ i 1) open))))
                (else (loop (+ i 1) open)))))))

    (define (place->index lines row col)
      (if (= row 0) col (+ 1 (string-length (car lines)) (place->index (cdr lines) (- row 1) col))))

    (define (index->place lines index)
      (let loop ((lines lines) (row 0) (index index))
        (let ((n (string-length (car lines))))
          (if (<= index n) (cons row index) (loop (cdr lines) (+ row 1) (- index n 1))))))

    ;; Looks at the paren at the cursor, or else the one just before it. Returns ((row . col) (row . col)), that paren
    ;; and its partner, or #f.
    (define (scheme-find-matching-paren lines row col)
      (let ((here (place->index lines row col)) (at #f) (before #f))
        (define (try! paren partner)
          (cond ((= paren here) (set! at (list paren partner)))
                ((and (> col 0) (= paren (- here 1))) (set! before (list paren partner)))))
        (scan-parens (join-lines lines) (lambda (open close) (try! open close) (try! close open)))
        (let ((pair (or at before)))
          (and pair (map (lambda (index) (index->place lines index)) pair)))))

    ;;; Text buffers: the editor, and the prompt, which only ever has one line

    ;; `lines` is a vector with at least one string. The cursor is always inside the text.
    (define-record-type <buffer>
      (make-buffer lines row col scroll)
      buffer?
      (lines lines set-lines!)
      (row row set-row!)
      (col col set-col!)
      (scroll scroll set-scroll!))

    (define (clamp n low high) (max low (min high n)))
    (define (line-at b row) (vector-ref (lines b) row))
    (define (line b) (line-at b (row b)))
    (define (last-row b) (- (vector-length (lines b)) 1))
    (define (before-cursor b) (string-copy (line b) 0 (col b)))
    (define (after-cursor b) (string-copy (line b) (col b) (string-length (line b))))
    (define (buffer-text b) (join-lines (vector->list (lines b))))

    (define (move! b row col)
      (set-row! b (clamp row 0 (last-row b)))
      (set-col! b (clamp col 0 (string-length (line b)))))

    ;; Splits at newlines. Tabs become two spaces, and other control characters are dropped.
    (define (text->buffer text)
      (let loop ((chars (string->list text)) (line '()) (lines '()))
        (define (ended) (cons (list->string (reverse line)) lines))
        (cond ((null? chars) (make-buffer (list->vector (reverse (ended))) 0 0 0))
              ((char=? (car chars) #\newline) (loop (cdr chars) '() (ended)))
              ((char=? (car chars) #\tab) (loop (cdr chars) (cons #\space (cons #\space line)) lines))
              ((or (char<? (car chars) #\space) (char=? (car chars) #\delete)) (loop (cdr chars) line lines))
              (else (loop (cdr chars) (cons (car chars) line) lines)))))

    ;; Replaces the rows from `from` up to but not including `to`.
    (define (replace-rows! b from to . new)
      (set-lines! b (vector-append (vector-copy (lines b) 0 from) (list->vector new) (vector-copy (lines b) to))))

    (define (insert! b text)
      (replace-rows! b (row b) (+ (row b) 1) (string-append (before-cursor b) text (after-cursor b)))
      (move! b (row b) (+ (col b) (string-length text))))

    (define (trim-left text)
      (let loop ((i 0))
        (if (and (< i (string-length text)) (char=? (string-ref text i) #\space))
            (loop (+ i 1))
            (string-copy text i))))

    (define (split-line! b)
      (let* ((above (vector->list (vector-copy (lines b) 0 (row b))))
             (open (scan-parens (join-lines (append above (list (before-cursor b)))) (lambda (open close) #f)))
             (indent (min max-indent (* 2 open))))
        (replace-rows! b (row b) (+ (row b) 1)
                       (before-cursor b)
                       (string-append (make-string indent #\space) (trim-left (after-cursor b))))
        (move! b (+ (row b) 1) indent)))

    (define (at-start? b) (= 0 (row b) (col b)))
    (define (at-end? b) (and (= (row b) (last-row b)) (= (col b) (string-length (line b)))))

    (define (left! b)
      (cond ((> (col b) 0) (move! b (row b) (- (col b) 1)))
            ((> (row b) 0) (move! b (- (row b) 1) (string-length (line-at b (- (row b) 1)))))))

    (define (right! b)
      (cond ((< (col b) (string-length (line b))) (move! b (row b) (+ (col b) 1)))
            ((< (row b) (last-row b)) (move! b (+ (row b) 1) 0))))

    ;; Removes the character after the cursor, or joins the next line to this one.
    (define (delete! b)
      (let ((r (row b)))
        (cond ((at-end? b) #f)
              ((= (col b) (string-length (line b)))
               (replace-rows! b r (+ r 2) (string-append (line b) (line-at b (+ r 1)))))
              (else
               (replace-rows! b r (+ r 1) (string-append (before-cursor b) (string-copy (after-cursor b) 1)))))))

    (define (backspace! b)
      (unless (at-start? b)
        (left! b)
        (delete! b)))

    ;; What can be typed. The key left of 1 belongs to the room switcher.
    (define (typed-text sticky text)
      (let loop ((chars (string->list text)) (typed '()))
        (cond ((null? chars) (list->string (reverse typed)))
              ((and (char<=? #\space (car chars) #\}) (not (char=? (car chars) #\`)))
               (loop (cdr chars) (cons (sticky-input-apply-shift sticky (car chars)) typed)))
              (else (loop (cdr chars) typed)))))

    ;; The keys that work the same in the editor and at the prompt.
    (define (edit! b sticky pressed? text)
      (when (pressed? key-left) (left! b))
      (when (pressed? key-right) (right! b))
      (when (pressed? key-home) (move! b (row b) 0))
      (when (pressed? key-end) (move! b (row b) (string-length (line b))))
      (when (pressed? key-backspace) (backspace! b))
      (when (pressed? key-delete) (delete! b))
      (let ((typed (typed-text sticky text)))
        (unless (string=? typed "") (insert! b typed))))

    ;;; The room

    ;; `others` is the rest of the programs that F2 visits, as (title . code), next one first.
    ;; `recalled` counts back through `history`, newest first; 0 is a new line.
    ;; `outcome` is the last (qb/sandbox-result), or #f, and `ops` and `gates` are what it left behind.
    ;; `seen` is the number of the last program that finished, while `running?` is waiting for a later one.
    (define-record-type <studio>
      (make-studio profile title editor others match focus prompt history recalled running? seen outcome ops gates
                   shortcut? message message-time)
      studio?
      (profile profile)
      (title room-scheme-title set-title!)
      (editor editor set-editor!)
      (others others set-others!)
      (match match set-match!)
      (focus room-scheme-focus set-focus!)
      (prompt prompt set-prompt!)
      (history room-scheme-repl-history set-history!)
      (recalled recalled set-recalled!)
      (running? room-scheme-running? set-running!)
      (seen seen set-seen!)
      (outcome outcome set-outcome!)
      (ops ops set-ops!)
      (gates gates set-gates!)
      (shortcut? shortcut? set-shortcut!)
      (message room-scheme-message set-message!)
      (message-time message-time set-message-time!))

    ;; Work is saved for `profile`, a slug.
    (define (room-scheme-init . profile)
      (let ((first (car scheme-starters)))
        (make-studio (if (pair? profile) (car profile) "explorer")
                     (car first) (text->buffer (cdr first)) (cdr scheme-starters) #f 'editor (text->buffer "") '() 0
                     #f 0 #f '() '() #f #f 0)))

    (define (room-scheme-lines st) (vector->list (lines (editor st))))
    (define (room-scheme-code st) (buffer-text (editor st)))
    (define (room-scheme-cursor st) (cons (row (editor st)) (col (editor st))))
    (define (room-scheme-repl-line st) (line (prompt st)))

    (define (say! st text)
      (set-message! st text)
      (set-message-time! st message-seconds))

    ;;; Running

    (define (get result key) (cdr (assq key result)))

    ;; Returns whether there was room in the queue.
    (define (run! st source fresh?)
      (set-seen! st (get (qb/sandbox-result) 'seq))
      (let ((queued? (qb/sandbox-run! source fresh?)))
        (if queued?
            (set-running! st #t)
            (say! st "One moment..."))
        queued?))

    (define (collect! st)
      (when (room-scheme-running? st)
        (let ((result (qb/sandbox-result)))
          (unless (= (get result 'seq) (seen st))
            (set-seen! st (get result 'seq))
            (set-running! st (get result 'pending?))
            (set-outcome! st result)
            (set-ops! st (qb/sandbox-turtle-ops))
            (set-gates! st (qb/sandbox-logic-state))))))

    (define (run-editor! st) (run! st (room-scheme-code st) #t))

    ;;; Programs

    (define (blank? text)
      (let loop ((chars (string->list text)))
        (or (null? chars) (and (memv (car chars) '(#\space #\newline)) (loop (cdr chars))))))

    ;; The program in the editor, to come back to. An emptied starter goes back to how it was.
    (define (current-program st)
      (let ((original (assoc (room-scheme-title st) scheme-starters)))
        (if (and original (blank? (room-scheme-code st)))
            original
            (cons (room-scheme-title st) (room-scheme-code st)))))

    (define (without title programs)
      (cond ((null? programs) '())
            ((string=? title (car (car programs))) (without title (cdr programs)))
            (else (cons (car programs) (without title (cdr programs))))))

    (define (switch! st title code others)
      (set-title! st title)
      (set-editor! st (text->buffer code))
      (set-others! st others)
      (set-focus! st 'editor)
      (set-match! st (find-match st))
      (run-editor! st))

    ;; Replaces what is in the editor and runs it. F2 goes back to what was there, unless it had the same title.
    (define (room-scheme-load-code! st title code)
      (switch! st title code (without title (cons (current-program st) (others st)))))

    (define (next-program! st)
      (let ((next (car (others st))))
        (switch! st (car next) (cdr next) (append (cdr (others st)) (list (current-program st))))))

    ;;; The prompt

    (define (take items n)
      (if (or (= n 0) (null? items)) '() (cons (car items) (take (cdr items) (- n 1)))))

    (define (set-prompt-text! st text)
      (let ((b (text->buffer text)))
        (move! b 0 (string-length text))
        (set-prompt! st b)))

    (define (submit! st)
      (let ((text (room-scheme-repl-line st)))
        (when (and (not (blank? text)) (run! st text #f))
          (set-history! st (take (cons text (room-scheme-repl-history st)) max-repl-history))
          (set-recalled! st 0)
          (set-prompt-text! st ""))))

    (define (recall! st step)
      (let* ((history (room-scheme-repl-history st)) (n (clamp (+ (recalled st) step) 0 (length history))))
        (unless (= n (recalled st))
          (set-recalled! st n)
          (set-prompt-text! st (if (= n 0) "" (list-ref history (- n 1)))))))

    ;;; One frame

    (define (save! st)
      (say! st (if (qb/storage-save! (profile st) "scheme-latest.scm" (room-scheme-code st)) "Saved" "Could not save")))

    (define (find-match st) (let ((b (editor st))) (scheme-find-matching-paren (room-scheme-lines st) (row b) (col b))))

    (define (update-editor! st sticky pressed? text)
      (let* ((b (editor st)) (old-lines (lines b)) (old-row (row b)) (old-col (col b)))
        (when (pressed? key-up) (move! b (- (row b) 1) (col b)))
        (when (pressed? key-down) (move! b (+ (row b) 1) (col b)))
        (edit! b sticky pressed? text)
        (when (pressed? key-enter) (split-line! b))
        (unless (and (eq? old-lines (lines b)) (= old-row (row b)) (= old-col (col b)))
          (set-match! st (find-match st)))))

    (define (update-prompt! st sticky pressed? text)
      (when (pressed? key-up) (recall! st 1))
      (when (pressed? key-down) (recall! st -1))
      (edit! (prompt st) sticky pressed? text)
      (when (pressed? key-enter) (submit! st)))

    ;; `sticky` must already be updated for this frame. Tests can pass the key codes pressed this frame, the key codes
    ;; that are down, the modifier bits, and the typed text.
    (define (room-scheme-update! st dt sticky . input)
      (let* ((test? (pair? input))
             (pressed? (if test? (lambda (code) (memv code (car input))) km/key-pressed?))
             (down? (if test? (lambda (code) (memv code (cadr input))) km/key-down?))
             (mods (if test? (list-ref input 2) (km/mods)))
             (text (if test? (list-ref input 3) (qb/text-input))))
        (collect! st)
        (when (room-scheme-message st)
          (set-message-time! st (- (message-time st) dt))
          (when (<= (message-time st) 0) (set-message! st #f)))
        ;; While Ctrl is down, Komodo reports a held key as pressed again and again. Act on the first one only.
        (when (and (= mods mod-ctrl) (not (shortcut? st)))
          (cond ((pressed? key-enter) (run-editor! st))
                ((pressed? 115) (save! st)))) ; s
        (set-shortcut! st (or (down? 115) (down? key-enter)))
        (when (<= mods mod-shift) ; no Ctrl, Alt, or Gui
          (cond ((pressed? key-f5) (run-editor! st))
                ((pressed? key-f2) (next-program! st))
                ((pressed? key-tab) (set-focus! st (if (eq? (room-scheme-focus st) 'editor) 'repl 'editor)))
                ((eq? (room-scheme-focus st) 'editor) (update-editor! st sticky pressed? text))
                (else (update-prompt! st sticky pressed? text))))
        (keep-cursor-visible! (editor st))))

    (define (room-scheme-state-summary st)
      (string-append "starter=" (room-scheme-title st)
                     " focus=" (symbol->string (room-scheme-focus st))
                     " lines=" (number->string (vector-length (lines (editor st))))
                     " repl=" (number->string (length (room-scheme-repl-history st)))
                     " last-ok=" (cond ((not (outcome st)) "none") ((get (outcome st) 'ok?) "#t") (else "#f"))))

    ;;; The console

    ;; The index just after `part` in `text`, or #f.
    (define (after text part)
      (let ((n (string-length part)))
        (let loop ((end n))
          (cond ((> end (string-length text)) #f)
                ((string=? part (string-copy text (- end n) end)) end)
                (else (loop (+ end 1)))))))

    ;; Each hint goes with the errors that contain its first string.
    (define hints
      '(("input ended inside" . "Almost there! A ( still needs a ) to close it.")
        ("unbalanced close" . "So close! There is one ) too many.")
        ("string was not closed" . "Some text needs another \" at its end.")
        ("block comment" . "A comment that starts with #| ends with |#.")
        ("rong type to apply" . "The first thing after ( should be a command. To repeat steps, put them in (lambda () ...).")
        ("argument(s), got" . "That command got too many things, or too few.")
        ("must be" . "That command needs another kind of thing there. Is it a number, or text?")
        ("expects numeric" . "Math needs numbers. Is one of those text?")
        ("division by zero" . "Nothing can be shared into 0 parts. Try another number.")
        ("ran for too long" . "Is there a loop that never ends?")
        ("Try it like this" . "Good try! One piece needs a small change.")))

    ;; A calm tip for an error message from the sandbox. Show the message too.
    (define (scheme-friendly-error message)
      (let ((name (after message "nbound variable: ")))
        (if name
            (string-append "I don't know \"" (string-copy message name)
                           "\" yet. Check the spelling, or use define to make it.")
            (let loop ((hints hints))
              (cond ((null? hints) "That didn't work yet, and that's okay. Change one small thing and try again.")
                    ((after message (car (car hints))) (cdr (car hints)))
                    (else (loop (cdr hints))))))))

    ;; Rows of at most `cols` characters, broken at a space where there is one.
    (define (wrap text cols)
      (if (<= (string-length text) cols)
          (list text)
          (let loop ((i cols))
            (cond ((= i 0) (cons (string-copy text 0 cols) (wrap (string-copy text cols) cols)))
                  ((char=? (string-ref text i) #\space)
                   (cons (string-copy text 0 i) (wrap (string-copy text (+ i 1)) cols)))
                  (else (loop (- i 1)))))))

    ;; What the last program said, as (kind . row), where kind is output, result, hint, or note.
    (define (console-rows st cols)
      (define (rows kind text)
        (apply append
               (map (lambda (line) (map (lambda (row) (cons kind row)) (wrap line cols)))
                    (vector->list (lines (text->buffer text))))))
      (let ((result (outcome st)))
        (if (not result)
            (rows 'note "Press F5 to run your program.")
            (let* ((printed (get result 'stdout))
                   (n (string-length printed))
                   (value (get result 'result))
                   (nothing? (string=? value "#<unspecified>"))
                   ;; The newline that ends the last line does not start another.
                   (printed (if (and (> n 0) (char=? (string-ref printed (- n 1)) #\newline))
                                (string-copy printed 0 (- n 1))
                                printed)))
              (append (if (= n 0) '() (rows 'output printed))
                      (cond ((not (get result 'ok?))
                             (let* ((message (get result 'error)) (start (after message "summa_scheme_read - ")))
                               (append (rows 'hint (scheme-friendly-error message))
                                       (rows 'note (if start (string-copy message start) message)))))
                            ((not nothing?) (rows 'result (string-append "=> " value)))
                            ((= n 0) (rows 'note "Done!"))
                            (else '()))
                      (if (get result 'truncated-draw?) (rows 'note "The canvas is full, so I stopped drawing.") '())
                      (if (get result 'truncated-audio?) (rows 'note "That was a lot of sounds! I left some out.") '()))))))

    (define (room-scheme-console st cols) (map cdr (console-rows st cols)))

    ;;; Drawing

    (define (left-width) (exact (floor (* 0.55 (km/width)))))
    (define (prompt-height) (+ (* 2 pad) (* line-height (+ 1 shown-repl-history))))
    (define (prompt-top) (- (km/height) (prompt-height)))
    (define (editor-rows) (max 1 (quotient (- (prompt-top) header-height (* 2 pad)) line-height)))
    (define (columns width) (max 1 (quotient width char-width)))

    (define (keep-cursor-visible! b)
      (set-scroll! b (clamp (scroll b) (max 0 (- (row b) (editor-rows) -1)) (row b))))

    (define (draw-label text x y color) (apply km/text text x y 2 color))

    (define (draw-frame x y w h focused?)
      (apply km/rect-lines x y w h 2 (qb-palette-color (if focused? 'accent-teal 'panel-border))))

    ;; One line of a buffer in `cols` columns, moved left by `skip` characters.
    (define (draw-code text x y skip cols color)
      (let ((n (string-length text)))
        (when (< skip n)
          (draw-label (string-copy text skip (min n (+ skip cols))) x y color))))

    (define (skip-for b cols) (max 0 (- (col b) cols -1)))

    (define (draw-caret x y) (apply km/rect (- x 2) (- y 3) 2 (+ char-height 6) (qb-palette-color 'accent-teal)))

    (define (draw-editor st)
      (let* ((b (editor st))
             (x gutter-width)
             (cols (columns (- (left-width) gutter-width pad)))
             (skip (skip-for b cols))
             (ink (qb-palette-color 'ink))
             (muted (qb-palette-color 'muted-ink))
             (row-y (lambda (row) (+ header-height pad 4 (* line-height (- row (scroll b)))))))
        (for-each
         (lambda (place)
           (let ((column (- (cdr place) skip)))
             (when (and (< -1 (- (car place) (scroll b)) (editor-rows)) (< -1 column cols))
               (apply km/rect (+ x (* char-width column) -1) (- (row-y (car place)) 3) char-width (+ char-height 6)
                      (qb-palette-color 'accent-ochre)))))
         (or (match st) '()))
        (let loop ((row (scroll b)))
          (when (<= row (min (last-row b) (+ (scroll b) (editor-rows) -1)))
            (let* ((text (line-at b row))
                   (comment? (let ((code (trim-left text))) (and (> (string-length code) 0) (char=? (string-ref code 0) #\;))))
                   (number (number->string (+ row 1))))
              (apply km/text number (- x 12 (* 6 (string-length number))) (+ (row-y row) 4) 1 muted)
              (draw-code text x (row-y row) skip cols (if comment? muted ink)))
            (loop (+ row 1))))
        (when (eq? (room-scheme-focus st) 'editor)
          (draw-caret (+ x (* char-width (- (col b) skip))) (row-y (row b))))
        (draw-frame 0 header-height (left-width) (- (prompt-top) header-height) (eq? (room-scheme-focus st) 'editor))))

    (define (draw-prompt st)
      (let* ((b (prompt st))
             (top (prompt-top))
             (x (+ pad (* 4 char-width)))
             (y (+ top pad 4 (* line-height shown-repl-history)))
             (cols (columns (- (left-width) x pad)))
             (skip (skip-for b cols)))
        (apply km/rect 0 top (left-width) (prompt-height) (qb-palette-color 'panel-bg))
        (let loop ((past (take (room-scheme-repl-history st) shown-repl-history)) (y (- y line-height)))
          (when (pair? past)
            (draw-code (car past) x y 0 cols (qb-palette-color 'muted-ink))
            (loop (cdr past) (- y line-height))))
        (draw-label "qb>" pad y (qb-palette-color 'accent-teal))
        (draw-code (line b) x y skip cols (qb-palette-color 'ink))
        (when (eq? (room-scheme-focus st) 'repl) (draw-caret (+ x (* char-width (- (col b) skip))) y))
        (draw-frame 0 top (left-width) (prompt-height) (eq? (room-scheme-focus st) 'repl))))

    ;; The farthest any drawing is from the middle, sideways and up or down.
    (define (extent ops)
      (let loop ((ops ops) (across 1) (along 1))
        (if (null? ops)
            (cons across along)
            (let* ((op (car ops)) (r (list-ref op 5)))
              (loop (cdr ops)
                    (max across (+ r (abs (list-ref op 1))) (if (eq? (car op) 'line) (abs (list-ref op 3)) 0))
                    (max along (+ r (abs (list-ref op 2))) (if (eq? (car op) 'line) (abs (list-ref op 4)) 0)))))))

    ;; The turtle starts in the middle. A drawing that does not fit is made smaller.
    (define (draw-turtle st x y w h)
      (let* ((far (extent (ops st)))
             (scale (min 1 (/ (- (/ w 2) 16) (car far)) (/ (- (/ h 2) 16) (cdr far))))
             (middle-x (+ x (/ w 2)))
             (middle-y (+ y (/ h 2)))
             (px (lambda (n) (+ middle-x (* scale n))))
             (py (lambda (n) (+ middle-y (* scale n)))))
        (for-each
         (lambda (op)
           (let* ((x0 (px (list-ref op 1))) (y0 (py (list-ref op 2))) (radius (* scale (list-ref op 5)))
                  (thickness (max 1 (* scale (list-ref op 6)))) (color (list-tail op 7)))
             (case (car op)
               ((line) (apply km/line x0 y0 (px (list-ref op 3)) (py (list-ref op 4)) thickness color))
               ((dot) (apply km/circle x0 y0 radius color))
               (else (apply km/circle-lines x0 y0 radius thickness color)))))
         (ops st))
        (let* ((result (outcome st))
               (tx (px (if result (get result 'turtle-x) 0)))
               (ty (py (if result (get result 'turtle-y) 0)))
               (angle (* (/ (acos -1.0) 180) (if result (get result 'turtle-heading) -90)))
               (corner-x (lambda (turn r) (+ tx (* r (cos (+ angle turn))))))
               (corner-y (lambda (turn r) (+ ty (* r (sin (+ angle turn)))))))
          (apply km/triangle (corner-x 0 12) (corner-y 0 12) (corner-x 2.5 10) (corner-y 2.5 10)
                 (corner-x -2.5 10) (corner-y -2.5 10) (qb-palette-color 'accent-teal)))))

    (define led-width 92)
    (define led-height 24)

    ;; ponytail: shows the first three rows of gates; the Logic room is the place for big circuits.
    (define (draw-leds gates x bottom w)
      (let* ((across (max 1 (quotient w led-width)))
             (shown (take gates (* 3 across)))
             (top (- bottom (* led-height (quotient (+ (length shown) across -1) across)))))
        (let loop ((gates shown) (i 0))
          (when (pair? gates)
            (let ((lx (+ x (* led-width (modulo i across)))) (ly (+ top (* led-height (quotient i across))))
                  (on? (list-ref (car gates) 4)))
              (apply km/circle (+ lx 8) (+ ly 10) 7 (qb-palette-color (if on? 'accent-ochre 'panel-border)))
              (apply km/circle-lines (+ lx 8) (+ ly 10) 7 1 (qb-palette-color 'muted-ink))
              (draw-label (cadr (car gates)) (+ lx 20) (+ ly 3) (qb-palette-color 'ink)))
            (loop (cdr gates) (+ i 1))))))

    (define (draw-canvas st x y w h)
      (km/push-clip x y w h)
      (draw-turtle st x y w h)
      (km/pop-clip)
      (when (pair? (gates st)) (draw-leds (gates st) (+ x pad) (- (+ y h) pad) (- w (* 2 pad))))
      (draw-frame x y w h #f))

    ;; The newest rows, if they do not all fit.
    (define (draw-console st x y w h)
      (let* ((rows (console-rows st (columns (- w (* 2 pad)))))
             (extra (- (length rows) (max 1 (quotient (- h (* 2 pad)) line-height)))))
        (let loop ((rows (if (> extra 0) (list-tail rows extra) rows)) (y (+ y pad 4)))
          (when (pair? rows)
            (draw-label (cdr (car rows)) (+ x pad) y
                        (qb-palette-color (case (car (car rows))
                                            ((output) 'ink)
                                            ((result) 'accent-teal)
                                            ((hint) 'accent-plum)
                                            (else 'muted-ink))))
            (loop (cdr rows) (+ y line-height))))))

    (define (room-scheme-draw st)
      (let* ((x (left-width))
             (w (- (km/width) x))
             (cheat-top (- (km/height) cheat-height))
             (canvas-height (exact (floor (* 0.6 (- cheat-top header-height)))))
             (console-top (+ header-height canvas-height)))
        (apply km/clear (qb-palette-color 'canvas-bg))
        (draw-editor st)
        (draw-prompt st)
        (draw-canvas st x header-height w canvas-height)
        (draw-console st x console-top w (- cheat-top console-top))
        (apply km/rect x cheat-top w cheat-height (qb-palette-color 'panel-bg))
        (draw-label "fd rt lt color repeat note drum gate-add" (+ x pad) (+ cheat-top 11) (qb-palette-color 'muted-ink))
        (qb-draw-room-header "Scheme" (or (room-scheme-message st) (room-scheme-title st))
                             "F5: run  F2: next  Tab: try a line  Ctrl+S: save  Esc: rooms")))))
