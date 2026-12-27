;;; (quietbook room-scheme) — write Scheme in an editor, try single lines at a prompt, and see what they draw, print, and
;;; build. Programs never run here: they are queued with qb/sandbox-run!, and the host runs them between frames.
(define-library (quietbook room-scheme)
  (export room-scheme-init room-scheme-update! room-scheme-draw room-scheme-state-summary room-scheme-tips room-scheme-load-code!
          room-scheme-take-program! room-scheme-leave! room-scheme-parts
          room-scheme-title room-scheme-focus room-scheme-lines room-scheme-code room-scheme-cursor
          room-scheme-repl-line room-scheme-repl-history room-scheme-running? room-scheme-message room-scheme-console
          room-scheme-tokens room-scheme-undefined-spans room-scheme-undef-hint room-scheme-repl-tokens
          room-scheme-repl-cursor room-scheme-selection room-scheme-editor-scroll room-scheme-console-scroll
          room-scheme-targets
          room-scheme-help room-scheme-take-help!
          room-scheme-close-functions! room-scheme-open-functions! room-scheme-functions room-scheme-function
          room-scheme-functions-targets
          room-scheme-suggestions room-scheme-suggestion room-scheme-suggestion-targets room-scheme-close-suggestions!
          room-scheme-player room-scheme-highlight
          scheme-starters scheme-template scheme-find-matching-paren (rename friendly-error scheme-friendly-error))
  (import (scheme base) (scheme read)
          (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input)
          (quietbook scheme-syntax) (quietbook function-catalog) (quietbook playback) (quietbook tooltip)
          (only (quietbook blocks-compiler)
                scheme-string->blocks blocks-error? blocks-error-line blocks-error-column blocks-error-message))
  (begin
    (define header-height 48)
    (define pad 12)
    (define char-width 12) ; the built-in font at scale 2
    (define char-height 14)
    (define line-height 22)
    (define gutter-width 48)
    (define cheat-height 52)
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
                   "    (forward (* step 4))"
                   "    (turn-right 91)"
                   "    (set! step (+ step 1))))"))
       (cons "Rainbow Flower"
             (code "; One petal, turned around the middle."
                   "(define (petal)"
                   "  (repeat 2"
                   "    (lambda ()"
                   "      (repeat 9"
                   "        (lambda () (forward 16) (turn-right 10)))"
                   "      (turn-right 90))))"
                   ""
                   "(for-each"
                   "  (lambda (name)"
                   "    (color name)"
                   "    (petal)"
                   "    (turn-right 45))"
                   "  '(rose coral gold olive sage teal sky plum))"))
       (cons "Melody"
             (code "; Notes play one after another."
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
                   "        \"\\nCarry: \" (bit carry-led)))"))
       (cons "Bouncing Ball"
             (code "; Each time, the ball moves a little."
                   "(define y 0)"
                   "(define speed 0)"
                   ""
                   "(define (draw)"
                   "  (set! speed (+ speed 1))"
                   "  (set! y (+ y speed))"
                   "  (when (>= y 105)"
                   "    (set! speed -15))"
                   "  (pen-up)"
                   "  (goto -90 136)"
                   "  (pen-down)"
                   "  (goto 90 136)"
                   "  (pen-up)"
                   "  (goto 0 y)"
                   "  (color \"coral\")"
                   "  (dot 30))"))))

    ;; What a new program is, and where its cursor starts: in `draw`, after its last step.
    (define scheme-template
      (code "; This part runs once, at the start."
            "(define size 0)"
            ""
            "; This part runs again and again."
            "(define (draw)"
            "  (set! size (modulo (+ size 1) 100))"
            "  (circle size))"))
    (define template-row 6)
    (define template-col 15)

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

    ;; Whether a form's text makes a function `draw` with no arguments.
    (define (makes-draw? text)
      (let ((form (guard (e (#t #f)) (read (open-input-string text)))))
        (and (list? form) (>= (length form) 3) (eq? 'define (car form))
             (or (equal? '(draw) (cadr form))
                 (and (eq? 'draw (cadr form)) (list? (list-ref form 2)) (>= (length (list-ref form 2)) 3)
                      (equal? '(lambda ()) (take (list-ref form 2) 2)))))))

    ;; When each part of a program that has a `draw` runs, as (once? first-row last-row) down the page. Empty lines at
    ;; the ends of a part, and all of a program without `draw`, are in none. The comment just above `draw` belongs to it.
    (define (program-parts lines)
      (define top '()) ; (open . close) of each outermost form, last one first
      (define text (join-lines lines))
      (define (starts? row ch)
        (let ((line (trim-left (list-ref lines row)))) (and (> (string-length line) 0) (char=? ch (string-ref line 0)))))
      (define (empty? row) (string=? "" (trim-left (list-ref lines row))))
      (define (part once? from to)
        (cond ((> from to) '())
              ((empty? from) (part once? (+ from 1) to))
              ((empty? to) (part once? from (- to 1)))
              (else (list (list once? from to)))))
      (scan-parens text (lambda (open close)
                          (let loop () (when (and (pair? top) (> (car (car top)) open)) (set! top (cdr top)) (loop)))
                          (set! top (cons (cons open close) top))))
      ;; The last `draw` is the one that counts.
      (let loop ((forms top))
        (cond ((null? forms) '())
              ((makes-draw? (string-copy text (car (car forms)) (+ (cdr (car forms)) 1)))
               (let ((from (let up ((row (car (index->place lines (car (car forms))))))
                             (if (and (> row 0) (starts? (- row 1) #\;)) (up (- row 1)) row)))
                     (to (car (index->place lines (cdr (car forms))))))
                 (append (part #t 0 (- from 1)) (part #f from to) (part #t (+ to 1) (- (length lines) 1)))))
              (else (loop (cdr forms))))))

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
    ;; Syntax tokens and undefined-symbol spans are cached against the buffer line vectors via `eq?`.
    ;; `parts` is when each part of the editor's text runs; see program-parts.
    ;; `ran-lines` is what the editor held when its program ran, or #f after an edit or for a program from elsewhere.
    ;; `panel` is the open Functions panel, or #f, and `menu` is the open list of suggestions, or #f.
    (define-record-type <studio>
      (make-studio profile title editor others match focus prompt history recalled running? seen outcome ops gates
                   shortcut? message message-time
                   cached-lines editor-tokens undef-spans cached-repl-lines repl-tokens
                   sel-anchor dragging? drag-skip editor-scrolled? console-scroll panel menu shared handoff
                   player ran-lines parts pointer-x pointer-y message-page help?)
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
      (message-time message-time set-message-time!)
      (cached-lines cached-lines set-cached-lines!)
      (editor-tokens room-scheme-tokens set-editor-tokens!)
      (undef-spans room-scheme-undefined-spans set-undef-spans!)
      (cached-repl-lines cached-repl-lines set-cached-repl-lines!)
      (repl-tokens room-scheme-repl-tokens set-repl-tokens!)
      (sel-anchor sel-anchor set-sel-anchor!)
      (dragging? dragging? set-dragging?!)
      (drag-skip drag-skip set-drag-skip!)
      (editor-scrolled? editor-scrolled? set-editor-scrolled?!)
      (console-scroll room-scheme-console-scroll set-console-scroll!)
      (panel panel set-panel!)
      (menu menu set-menu!)
      (shared shared set-shared!) ; the last text that went to or came from the Blocks room, or #f
      (handoff handoff set-handoff!)
      (player room-scheme-player)
      (ran-lines ran-lines set-ran-lines!)
      (parts room-scheme-parts set-parts!)
      (pointer-x pointer-x set-pointer-x!)
      (pointer-y pointer-y set-pointer-y!)
      (message-page message-page set-message-page!) ; the page of the guide about the message, or #f
      (help? help? set-help!)) ; whether the kid clicked an error to see its page

    (define (sync-editor-cache! st)
      (let ((cur (lines (editor st))))
        (unless (eq? cur (cached-lines st))
          (let ((ls (vector->list cur)))
            (set-cached-lines! st cur)
            (set-editor-tokens! st (scheme-tokenize-lines ls))
            (set-undef-spans! st (scheme-undefined-spans ls))
            (set-parts! st (program-parts ls))))))

    (define (sync-repl-cache! st)
      (let ((cur (lines (prompt st))))
        (unless (eq? cur (cached-repl-lines st))
          (set-cached-repl-lines! st cur)
          (set-repl-tokens! st (car (scheme-tokenize-lines (list (room-scheme-repl-line st))))))))

    ;; Work is saved for `profile`, a slug.
    (define (room-scheme-init . profile)
      (let* ((first (car scheme-starters))
             (st (make-studio (if (pair? profile) (car profile) "explorer")
                              (car first) (text->buffer (cdr first)) (cdr scheme-starters) #f 'editor (text->buffer "")
                              '() 0 #f 0 #f '() '() #f #f 0
                              #f '() '() #f '() #f #f 0 #f 0 #f #f #f #f
                              (make-player 'instant) #f '() 0 0 #f #f)))
        (sync-editor-cache! st)
        (sync-repl-cache! st)
        st))

    (define (room-scheme-lines st) (vector->list (lines (editor st))))
    (define (room-scheme-code st) (buffer-text (editor st)))
    (define (room-scheme-cursor st) (cons (row (editor st)) (col (editor st))))
    (define (room-scheme-repl-line st) (line (prompt st)))
    (define (room-scheme-repl-cursor st) (col (prompt st)))
    (define (room-scheme-editor-scroll st) (scroll (editor st)))

    (define (place<? a b)
      (or (< (car a) (car b))
          (and (= (car a) (car b)) (< (cdr a) (cdr b)))))

    (define (selection-bounds st)
      (let ((anchor (sel-anchor st)))
        (and anchor
             (let ((cur (room-scheme-cursor st)))
               (cond ((place<? anchor cur) (cons anchor cur))
                     ((place<? cur anchor) (cons cur anchor))
                     (else #f))))))

    (define (room-scheme-selection st) (selection-bounds st))

    (define (clear-selection! st)
      (set-sel-anchor! st #f))

    ;; Deletes active selection and places cursor at selection start. Returns #t if a selection was deleted.
    (define (delete-selection! st)
      (let ((sel (selection-bounds st)))
        (if (not sel)
            #f
            (let* ((b (editor st))
                   (r1 (car (car sel))) (c1 (cdr (car sel)))
                   (r2 (car (cdr sel))) (c2 (cdr (cdr sel)))
                   (prefix (string-copy (line-at b r1) 0 c1))
                   (suffix (string-copy (line-at b r2) c2 (string-length (line-at b r2)))))
              (replace-rows! b r1 (+ r2 1) (string-append prefix suffix))
              (move! b r1 c1)
              (clear-selection! st)
              (set-dragging?! st #f)
              #t))))

    (define (undef-span-at-caret st)
      (and (eq? (room-scheme-focus st) 'editor)
           (let* ((b (editor st))
                  (crow (row b))
                  (ccol (col b)))
             (let loop ((spans (room-scheme-undefined-spans st)))
               (and (pair? spans)
                    (let* ((sp (car spans))
                           (srow (car sp))
                           (scol (cadr sp))
                           (slen (list-ref sp 2)))
                      (if (and (= crow srow) (<= scol ccol (+ scol slen)))
                          sp
                          (loop (cdr spans)))))))))

    (define (room-scheme-undef-hint st)
      (let ((sp (undef-span-at-caret st)))
        (and sp
             (let ((name (list-ref sp 3))
                   (suggestion (list-ref sp 4)))
               (if suggestion
                   (string-append "Undefined: " name " (did you mean " suggestion "?)")
                   (string-append "Undefined: " name))))))

    (define (say! st text . seconds)
      (set-message! st text)
      (set-message-page! st #f)
      (set-message-time! st (if (pair? seconds) (car seconds) message-seconds)))

    ;;; Running

    (define (get result key) (cdr (assq key result)))

    ;; Returns whether there was room in the queue.
    (define (run! st source fresh? paused?)
      (set-seen! st (get (qb/sandbox-result) 'seq))
      (let ((queued? (player-run! (room-scheme-player st) source fresh? paused?)))
        (if queued?
            (begin (set-running! st #t) (set-ran-lines! st #f))
            (say! st "One moment..."))
        queued?))

    (define (collect! st)
      (when (room-scheme-running? st)
        (let ((result (qb/sandbox-result)))
          (unless (= (get result 'seq) (seen st))
            (set-seen! st (get result 'seq))
            (set-running! st (get result 'pending?))
            (show-outcome! st)
            (set-console-scroll! st 0)))))

    (define (show-outcome! st)
      (set-outcome! st (qb/sandbox-result))
      (set-ops! st (qb/sandbox-turtle-ops))
      (set-gates! st (qb/sandbox-logic-state)))

    (define (run-editor! st paused?)
      (when (run! st (room-scheme-code st) #t paused?) (set-ran-lines! st (lines (editor st)))))

    ;; Call when the kid leaves the room.
    (define (room-scheme-leave! st) (player-leave! (room-scheme-player st)))

    ;; Does what a button for playback is for.
    (define (play! st . action)
      (player-act! (room-scheme-player st) action (lambda (paused?) (run-editor! st paused?))))

    ;; Whether the steps being shown are from the program in the editor, as it is now.
    (define (editor-runs? st) (eq? (ran-lines st) (lines (editor st))))

    ;; Whether the console says what went wrong.
    (define (failure-shows? st)
      (let ((p (room-scheme-player st)))
        (and (outcome st) (not (get (outcome st) 'ok?)) (or (not (player-active? p)) (player-failed? p)) (not (player-stopped? p)))))

    ;; The page of the guide about the error that shows, or #f.
    (define (room-scheme-help st)
      (cond ((and (room-scheme-message st) (message-page st)))
            ((failure-shows? st) (error-page (get (outcome st) 'error)))
            (else #f)))

    ;; The same, once after each time the kid clicks the error. Otherwise #f.
    (define (room-scheme-take-help! st)
      (and (help? st) (begin (set-help! st #f) (room-scheme-help st))))

    ;; The part of the editor's text that is running, or that failed, as (start-line start-column end-line end-column),
    ;; all from 1 with the end just past it, or #f.
    (define (room-scheme-highlight st) (and (editor-runs? st) (player-span (room-scheme-player st))))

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
      (set-panel! st #f)
      (set-menu! st #f)
      (clear-selection! st)
      (set-dragging?! st #f)
      (set-editor-scrolled?! st #f)
      (sync-editor-cache! st)
      (set-match! st (find-match st))
      (run-editor! st #f))

    ;; Whether a kid made this program and has it nowhere else.
    (define (work? st program)
      (not (or (blank? (cdr program)) (string=? (cdr program) scheme-template) (equal? (cdr program) (shared st)) (member program scheme-starters))))

    ;; The first of "Before Blocks", "Before Blocks 2", and so on, for a name like "Before Blocks", that no program has.
    (define (free-title name programs)
      (let loop ((n 1))
        (let ((title (if (= n 1) name (string-append name " " (number->string n)))))
          (if (assoc title programs) (loop (+ n 1)) title))))

    ;; Opens a program from the Blocks room with the cursor at character `index`, and runs it unless it is what is here
    ;; already. It takes the place of the one with its title. If that, or what was in the editor, is work that Blocks
    ;; does not have, F2 goes to it.
    (define (room-scheme-load-code! st title code . index)
      (let ((current (current-program st)))
        (cond ((string=? code (room-scheme-code st))
               (set-focus! st 'editor)
               (set-panel! st #f)
               (set-menu! st #f)
               (clear-selection! st))
              (else
               (let* ((same (assoc title (others st)))
                      (others (without title (others st)))
                      (starter (assoc (car current) scheme-starters))
                      (others (cond ((string=? (car current) title) others)
                                    ((not (work? st current)) (cons current others))
                                    (starter (cons starter others)) ; as it was
                                    (else others)))
                      (keep (lambda (program others)
                              (if (and program (work? st program))
                                  (let ((name (free-title "Before Blocks" others)))
                                    (say! st (string-append "Your other code is in \"" name "\" (F2)") 8)
                                    (cons (cons name (cdr program)) others))
                                  others))))
                 (switch! st title code (keep current (keep same others))))))
        (set-shared! st (room-scheme-code st))
        (let* ((text-lines (room-scheme-lines st))
               (place (index->place text-lines (clamp (if (pair? index) (car index) 0) 0
                                                      (string-length (room-scheme-code st))))))
          (move-to! st (car place) (cdr place)))))

    (define (move-to! st row col)
      (move! (editor st) row col)
      (set-editor-scrolled?! st #f)
      (set-match! st (find-match st)))

    ;; The character that the cursor is at in the text, counted from 0. In the space before a line, it is where the line
    ;; starts.
    (define (cursor-index st)
      (let* ((b (editor st)) (indent (- (string-length (line b)) (string-length (trim-left (line b))))))
        (place->index (room-scheme-lines st) (row b) (max (col b) indent))))

    ;; Asks for the program to be shown in the Blocks room. If it cannot be read, goes to the mistake instead.
    (define (open-in-blocks! st)
      (let* ((code (room-scheme-code st)) (blocks (scheme-string->blocks code)))
        (set-panel! st #f)
        (set-menu! st #f)
        (set-dragging?! st #f)
        (cond ((blocks-error? blocks)
               (clear-selection! st)
               (set-focus! st 'editor)
               (move-to! st (- (blocks-error-line blocks) 1) (- (blocks-error-column blocks) 1))
               (say! st (blocks-error-message blocks) 8)
               (set-message-page! st (error-page (blocks-error-message blocks))))
              (else
               (set-shared! st code)
               (set-handoff! st (list (room-scheme-title st) code blocks (cursor-index st)))))))

    ;; The program to open in the Blocks room as (title text blocks index), once after each time the kid asks. Otherwise
    ;; #f.
    (define (room-scheme-take-program! st)
      (let ((program (handoff st)))
        (set-handoff! st #f)
        program))

    (define (next-program! st)
      (let ((next (car (others st))))
        (switch! st (car next) (cdr next) (append (cdr (others st)) (list (current-program st))))))

    ;; Starts a program from the template. F2 goes on to the one that was here. Asking again before changing anything
    ;; does not make another.
    (define (new-program! st)
      (unless (string=? (room-scheme-code st) scheme-template)
        (let* ((current (current-program st))
               (programs (cons current (others st)))
               (unused (let loop ((rest programs))
                         (cond ((null? rest) #f) ((string=? scheme-template (cdr (car rest))) (car (car rest)))
                               (else (loop (cdr rest)))))))
          (switch! st (or unused (free-title "My Program" programs)) scheme-template
                   (if unused (without unused programs) programs))))
      (set-focus! st 'editor)
      (clear-selection! st)
      (move-to! st template-row template-col))

    ;;; The prompt

    (define (take items n)
      (if (or (= n 0) (null? items)) '() (cons (car items) (take (cdr items) (- n 1)))))

    (define (set-prompt-text! st text)
      (let ((b (text->buffer text)))
        (move! b 0 (string-length text))
        (set-prompt! st b)))

    (define (submit! st)
      (let ((text (room-scheme-repl-line st)))
        (when (and (not (blank? text)) (run! st text #f #f))
          (set-history! st (take (cons text (room-scheme-repl-history st)) max-repl-history))
          (set-recalled! st 0)
          (set-prompt-text! st ""))))

    (define (recall! st step)
      (let* ((history (room-scheme-repl-history st)) (n (clamp (+ (recalled st) step) 0 (length history))))
        (unless (= n (recalled st))
          (set-recalled! st n)
          (set-prompt-text! st (if (= n 0) "" (list-ref history (- n 1)))))))

    ;;; The Functions panel

    ;; It covers the editor and the prompt. `mine` holds the entries for the functions that the open program makes. A
    ;; `query` that is not empty looks in every category. `shown` is the list that fits, and `chosen` is an index in it.
    (define-record-type <panel>
      (make-panel mine category query shown chosen top)
      panel?
      (mine panel-mine)
      (category panel-category set-panel-category!)
      (query panel-query set-panel-query!)
      (shown panel-shown set-panel-shown!)
      (chosen panel-chosen set-panel-chosen!)
      (top panel-top set-panel-top!))

    (define panel-categories (append function-categories '("Mine")))

    (define (show! p category query)
      (let ((entries (append (panel-mine p) function-catalog)))
        (set-panel-category! p category)
        (set-panel-query! p query)
        (set-panel-shown! p (if (blank? query)
                                (let loop ((entries entries))
                                  (cond ((null? entries) '())
                                        ((string=? category (function-category (car entries)))
                                         (cons (car entries) (loop (cdr entries))))
                                        (else (loop (cdr entries)))))
                                (function-search entries query)))
        (set-panel-chosen! p 0)
        (set-panel-top! p 0)))

    (define (toggle-panel! st)
      (if (panel st)
          (set-panel! st #f)
          (let ((p (make-panel (map (lambda (made)
                                      (make-function-entry (car made) '() "Mine" (cdr made)
                                                           "You made this one in your program." #f))
                                    (scheme-defined-functions (room-scheme-lines st)))
                               "" "" '() 0 0)))
            (show! p (car panel-categories) "")
            (set-dragging?! st #f)
            (set-panel! st p))))

    ;; Returns whether it was open. The shell calls this for Esc.
    (define (room-scheme-open-functions! st category)
      (unless (panel st) (toggle-panel! st))
      (show! (panel st) category ""))

    (define (room-scheme-close-functions! st)
      (and (panel st) (begin (set-panel! st #f) #t)))

    ;; The names in the open panel's list, or #f.
    (define (room-scheme-functions st) (and (panel st) (map function-name (panel-shown (panel st)))))

    ;; The entry chosen in the open panel, or #f.
    (define (room-scheme-function st)
      (let ((p (panel st)))
        (and p (pair? (panel-shown p)) (list-ref (panel-shown p) (panel-chosen p)))))

    (define (choose-entry! p i)
      (let ((i (clamp i 0 (max 0 (- (length (panel-shown p)) 1)))))
        (set-panel-chosen! p i)
        (set-panel-top! p (clamp (panel-top p) (max 0 (- i (panel-rows) -1)) i))))

    (define (scroll-panel! p scroll-y)
      (let ((steps (max 1 (exact (round (* 3 (abs scroll-y)))))))
        (set-panel-top! p (clamp (+ (panel-top p) (if (> scroll-y 0) (- steps) steps))
                                 0 (max 0 (- (length (panel-shown p)) (panel-rows)))))))

    (define (next-category! p step)
      (let loop ((names panel-categories) (i 0))
        (if (string=? (car names) (panel-category p))
            (show! p (list-ref panel-categories (modulo (+ i step) (length panel-categories))) "")
            (loop (cdr names) (+ i 1)))))

    ;; Puts a call where the cursor was. In the editor, its first argument is selected, so that typing replaces it.
    (define (insert-function! st)
      (let ((entry (room-scheme-function st)))
        (when entry
          (set-panel! st #f)
          (if (eq? (room-scheme-focus st) 'repl)
              (insert! (prompt st) (function-call entry))
              (let ((b (editor st)) (args (function-args entry)))
                (delete-selection! st)
                (clear-selection! st)
                (let ((start (+ (col b) 2 (string-length (function-name entry)))))
                  (insert! b (function-call entry))
                  (when (pair? args)
                    (set-sel-anchor! st (cons (row b) start))
                    (move! b (row b) (+ start (string-length (car args))))))
                (set-editor-scrolled?! st #f))))))

    ;; Runs the example by itself, as a fresh program.
    (define (try-function! st)
      (let ((entry (room-scheme-function st)))
        (when (and entry (function-example entry)) (run! st (function-example entry) #t #f))))

    (define (update-panel! st sticky pressed? text)
      (let* ((p (panel st)) (query (panel-query p)) (typed (typed-text sticky text)))
        (when (pressed? key-up) (choose-entry! p (- (panel-chosen p) 1)))
        (when (pressed? key-down) (choose-entry! p (+ (panel-chosen p) 1)))
        (when (pressed? key-left) (next-category! p -1))
        (when (pressed? key-right) (next-category! p 1))
        (when (and (pressed? key-backspace) (not (string=? query "")))
          (show! p (panel-category p) (string-copy query 0 (- (string-length query) 1))))
        (unless (string=? typed "")
          (show! p (panel-category p) (string-append (panel-query p) typed)))
        (cond ((pressed? key-tab) (try-function! st))
              ((pressed? key-enter) (insert-function! st)))))

    ;;; Suggestions

    ;; `items` come from scheme-suggestions, and `chosen` is an index in them. Accepting one replaces the text from `start`
    ;; to `end` on the cursor's line.
    (define-record-type <menu>
      (make-menu items chosen start end)
      menu?
      (items menu-items)
      (chosen menu-chosen set-menu-chosen!)
      (start menu-start)
      (end menu-end))

    (define menu-rows 8)

    ;; The suggestions on offer, or #f.
    (define (room-scheme-suggestions st) (and (menu st) (menu-items (menu st))))

    ;; The chosen one, or #f.
    (define (room-scheme-suggestion st) (and (menu st) (list-ref (menu-items (menu st)) (menu-chosen (menu st)))))

    ;; Returns whether they were open. The shell calls this for Esc.
    (define (room-scheme-close-suggestions! st)
      (and (menu st) (begin (set-menu! st #f) #t)))

    ;; The buffer that has the cursor.
    (define (active st) (if (eq? (room-scheme-focus st) 'editor) (editor st) (prompt st)))

    ;; Opens the list if anything fits. Unless `asked?`, that takes 2 characters of a name, or 1 if the list is open
    ;; already. A place that takes a few values shows them right away.
    (define (suggest! st asked?)
      (let* ((b (active st))
             (code (vector->list (lines b)))
             (span (scheme-suggestion-span code (row b) (col b)))
             (typed (if span (- (col b) (car span)) 0))
             (items (cond ((not span) '())
                          ((eq? b (editor st)) (scheme-suggestions code (row b) (col b)))
                          ;; What the prompt can use was made in the editor, or at the prompt before.
                          (else (apply scheme-suggestions code (row b) (col b) (room-scheme-lines st)
                                       (map list (room-scheme-repl-history st)))))))
        (set-menu! st (and (pair? items)
                           (or asked?
                               (eq? 'value (suggestion-kind (car items)))
                               (>= typed (if (menu st) 1 2)))
                           (make-menu items 0 (car span) (cdr span))))))

    (define (choose-suggestion! st step)
      (let ((m (menu st)))
        (set-menu-chosen! m (clamp (+ (menu-chosen m) step) 0 (- (length (menu-items m)) 1)))))

    (define (accept-suggestion! st)
      (let* ((b (active st)) (m (menu st)) (name (suggestion-name (room-scheme-suggestion st))) (text (line b)))
        (clear-selection! st)
        (set-menu! st #f)
        (replace-rows! b (row b) (+ (row b) 1)
                       (string-append (string-copy text 0 (menu-start m)) name
                                      (string-copy text (menu-end m) (string-length text))))
        (move! b (row b) (+ (menu-start m) (string-length name)))
        (when (eq? b (editor st)) (set-editor-scrolled?! st #f))))

    ;;; One frame

    (define (save! st)
      (say! st (if (qb/storage-save! (profile st) "scheme-latest.scm" (room-scheme-code st)) "Saved" "Could not save")))

    (define (find-match st) (let ((b (editor st))) (scheme-find-matching-paren (room-scheme-lines st) (row b) (col b))))

    (define (update-editor! st sticky pressed? text)
      (let* ((b (editor st))
             (typed (typed-text sticky text))
             (moved-or-edited?
              (or (pressed? key-up) (pressed? key-down) (pressed? key-left) (pressed? key-right)
                  (pressed? key-home) (pressed? key-end) (pressed? key-backspace) (pressed? key-delete)
                  (pressed? key-enter) (not (string=? typed "")))))
        (when (pressed? key-up)
          (clear-selection! st)
          (set-dragging?! st #f)
          (move! b (- (row b) 1) (col b)))
        (when (pressed? key-down)
          (clear-selection! st)
          (set-dragging?! st #f)
          (move! b (+ (row b) 1) (col b)))
        (when (pressed? key-left)
          (let ((sel (selection-bounds st)))
            (clear-selection! st)
            (set-dragging?! st #f)
            (if sel (move! b (car (car sel)) (cdr (car sel))) (left! b))))
        (when (pressed? key-right)
          (let ((sel (selection-bounds st)))
            (clear-selection! st)
            (set-dragging?! st #f)
            (if sel (move! b (car (cdr sel)) (cdr (cdr sel))) (right! b))))
        (when (pressed? key-home)
          (clear-selection! st)
          (set-dragging?! st #f)
          (move! b (row b) 0))
        (when (pressed? key-end)
          (clear-selection! st)
          (set-dragging?! st #f)
          (move! b (row b) (string-length (line b))))
        (when (pressed? key-backspace)
          (unless (delete-selection! st) (backspace! b)))
        (when (pressed? key-delete)
          (unless (delete-selection! st) (delete! b)))
        (unless (string=? typed "")
          (delete-selection! st)
          (insert! b typed))
        (when (pressed? key-enter)
          (delete-selection! st)
          (split-line! b))
        (when moved-or-edited?
          (set-editor-scrolled?! st #f))))

    (define (update-prompt! st sticky pressed? text)
      (when (pressed? key-up) (recall! st 1))
      (when (pressed? key-down) (recall! st -1))
      (edit! (prompt st) sticky pressed? text)
      (when (pressed? key-enter) (submit! st)))

    (define (point->editor-place st mx my skip)
      (let* ((b (editor st))
             (start-row (clamp (scroll b) 0 (last-row b)))
             (rel-row (clamp (exact (floor (/ (- my (+ header-height pad)) line-height)))
                             0 (- (editor-rows) 1)))
             (r (clamp (+ start-row rel-row) 0 (last-row b)))
             (rel-col (max 0 (exact (round (/ (- mx gutter-width) char-width)))))
             (c (clamp (+ skip rel-col) 0 (string-length (line-at b r)))))
        (cons r c)))

    (define (point->prompt-col st mx)
      (let* ((b (prompt st))
             (skip (skip-for b (prompt-cols)))
             (rel-col (max 0 (exact (round (/ (- mx prompt-text-x) char-width))))))
        (clamp (+ skip rel-col) 0 (string-length (line b)))))

    (define (scroll-editor! st scroll-y)
      (let* ((b (editor st))
             (steps (max 1 (exact (round (* 3 (abs scroll-y))))))
             (delta (if (> scroll-y 0) (- steps) steps))
             (max-scroll (max 0 (- (vector-length (lines b)) (editor-rows)))))
        (set-scroll! b (clamp (+ (scroll b) delta) 0 max-scroll))
        (set-editor-scrolled?! st #t)))

    (define (scroll-console! st scroll-y)
      (let* ((total (length (console-rows st (console-cols))))
             (max-scroll (max 0 (- total (console-visible-rows))))
             (steps (max 1 (exact (round (* 3 (abs scroll-y))))))
             (delta (if (> scroll-y 0) steps (- steps))))
        (set-console-scroll! st (clamp (+ (room-scheme-console-scroll st) delta) 0 max-scroll))))

    (define (handle-mouse! st mouse)
      (let ((mx (list-ref mouse 0))
            (my (list-ref mouse 1))
            (left-pressed? (list-ref mouse 2))
            (left-down? (list-ref mouse 3))
            (left-released? (list-ref mouse 4))
            (scroll-y (list-ref mouse 5)))
        (set-pointer-x! st mx)
        (set-pointer-y! st my)
        (cond
         (left-pressed?
          (let ((target (target-at (append (room-scheme-suggestion-targets st) (help-targets st) (room-scheme-targets)
                                           (room-scheme-functions-targets st))
                                   mx my)))
            (unless (and target (eq? (list-ref target 4) 'suggestion)) (set-menu! st #f))
            (cond
             (target
              (set-dragging?! st #f)
              (case (list-ref target 4)
                ((suggestion)
                 (set-menu-chosen! (menu st) (list-ref target 5))
                 (accept-suggestion! st))
                ((run pause next speed) (apply play! st (list-tail target 4)))
                ((program) (next-program! st))
                ((new) (new-program! st))
                ((save) (save! st))
                ((blocks) (open-in-blocks! st))
                ((functions) (toggle-panel! st))
                ((help) (set-help! st #t))
                ((category) (show! (panel st) (list-ref target 5) ""))
                ((entry) (choose-entry! (panel st) (list-ref target 5)))
                ((insert) (insert-function! st))
                ((try) (try-function! st))))
             ((panel st) #f)
             ((editor-hit? mx my)
              (set-focus! st 'editor)
              (let* ((skip (skip-for (editor st) (editor-cols)))
                     (pos (point->editor-place st mx my skip)))
                (move! (editor st) (car pos) (cdr pos))
                (set-editor-scrolled?! st #f)
                (set-drag-skip! st skip)
                (if left-down?
                    (begin (set-sel-anchor! st pos) (set-dragging?! st #t))
                    (begin (clear-selection! st) (set-dragging?! st #f)))))
             ((prompt-hit? mx my)
              (set-focus! st 'repl)
              (clear-selection! st)
              (set-dragging?! st #f)
              (move! (prompt st) 0 (point->prompt-col st mx)))
             (else
              (set-dragging?! st #f)))))
         ((dragging? st)
          (when (or left-down? left-released?)
            (let ((pos (point->editor-place st mx my (drag-skip st))))
              (move! (editor st) (car pos) (cdr pos))))
          (when (or left-released? (not left-down?))
            (set-dragging?! st #f)
            (when (equal? (sel-anchor st) (room-scheme-cursor st))
              (clear-selection! st)))))
        (unless (= scroll-y 0)
          (cond ((and (panel st) (< mx (left-width))) (scroll-panel! (panel st) scroll-y))
                ((editor-hit? mx my) (scroll-editor! st scroll-y))
                ((console-hit? mx my) (scroll-console! st scroll-y))))))

    ;; `sticky` must already be updated for this frame. Tests can pass the key codes pressed this frame, the key codes
    ;; that are down, the modifier bits, the typed text, and optionally the mouse as
    ;; (mx my left-pressed? left-down? left-released? scroll-y).
    (define (room-scheme-update! st dt sticky . input)
      (let* ((test? (pair? input))
             (pressed? (if test? (lambda (code) (memv code (car input))) km/key-pressed?))
             (down? (if test? (lambda (code) (memv code (cadr input))) km/key-down?))
             (mods (if test? (list-ref input 2) (km/mods)))
             (text (if test? (list-ref input 3) (qb/text-input)))
             (mouse (cond ((not test?)
                           (list (km/mouse-x) (km/mouse-y) (km/mouse-pressed? 0)
                                 (km/mouse-down? 0) (km/mouse-released? 0) (km/scroll-y)))
                          ((>= (length input) 5) (list-ref input 4))
                          (else #f)))
             (old-lines (lines (editor st)))
             (old-row (row (editor st)))
             (old-col (col (editor st)))
             (old-active (active st))
             (old-text (lines old-active))
             (old-at (cons (row old-active) (col old-active)))
             (player (room-scheme-player st))
             (old-scroll (scroll (editor st)))
             (suggest? #f)) ; asked for with Ctrl+Space
        (define was-active? #f)
        (define old-draws (player-draws player))
        (player-update! player dt)
        (set! was-active? (player-active? player))
        (collect! st)
        (when (room-scheme-message st)
          (set-message-time! st (- (message-time st) dt))
          (when (<= (message-time st) 0) (set-message! st #f)))
        (when mouse (handle-mouse! st mouse))
        ;; While Ctrl is down, Komodo reports a held key as pressed again and again. Act on the first one only.
        (when (and (= mods mod-ctrl) (not (shortcut? st)))
          (cond ((pressed? key-enter) (play! st 'run))
                ((pressed? 115) (save! st)) ; s
                ((and (pressed? 32) (not (panel st))) (set! suggest? #t))))
        (set-shortcut! st (or (down? 115) (down? key-enter) (down? 32)))
        (when (<= mods mod-shift) ; no Ctrl, Alt, or Gui
          (cond ((pressed? key-f5) (play! st 'run))
                ((pressed? key-f6) (play! st 'pause))
                ((pressed? key-f7) (play! st 'next))
                ((pressed? key-f8) (play! st 'speed))
                ((pressed? key-f2) (next-program! st))
                ((pressed? key-f9) (new-program! st))
                ((pressed? key-f3) (set-menu! st #f) (toggle-panel! st))
                ((pressed? key-f4) (open-in-blocks! st))
                ((panel st) (update-panel! st sticky pressed? text))
                ((and (menu st) (pressed? key-tab)) (accept-suggestion! st))
                ((pressed? key-tab)
                 (clear-selection! st)
                 (set-dragging?! st #f)
                 (set-focus! st (if (eq? (room-scheme-focus st) 'editor) 'repl 'editor)))
                (else
                 (let ((edit! (if (eq? (room-scheme-focus st) 'editor) update-editor! update-prompt!)) (open? (menu st)))
                   (when open?
                     (when (pressed? key-up) (choose-suggestion! st -1))
                     (when (pressed? key-down) (choose-suggestion! st 1)))
                   (edit! st sticky
                          (if open? (lambda (code) (and (not (memv code (list key-up key-down))) (pressed? code))) pressed?)
                          text)))))
        ;; Work out suggestions only when the text or the cursor changed, or when asked. Typing opens and narrows the
        ;; list, and anything else that moves the cursor closes it.
        (let* ((b (active st))
               (changed? (not (and (eq? b old-active) (eq? old-text (lines b)) (equal? old-at (cons (row b) (col b)))))))
          (cond (suggest? (suggest! st #t))
                ((not changed?) #t)
                ((and (eq? b old-active) (not (eq? old-text (lines b))) (<= mods mod-shift) (not (panel st))
                      (not (pressed? key-enter)) (not (pressed? key-tab))
                      (or (pressed? key-backspace) (not (string=? text ""))))
                 (suggest! st #f))
                (else (set-menu! st #f))))
        (sync-editor-cache! st)
        (sync-repl-cache! st)
        (let ((b (editor st)))
          (unless (and (eq? old-lines (lines b)) (= old-row (row b)) (= old-col (col b)))
            (set-match! st (find-match st))))
        ;; The kid edited the program. After a line at the prompt its steps are not marked, but it may still go on.
        (when (if (ran-lines st)
                  (not (editor-runs? st))
                  (and (player-draws player) (not (eq? old-lines (lines (editor st))))))
          (player-halt! player)
          (set-ran-lines! st #f))
        (cond ((not (eqv? old-draws (player-draws player))) (when (player-draws player) (show-outcome! st)))
              ((or was-active? (player-active? player)) (set-ops! st (qb/sandbox-turtle-ops))))
        (unless (editor-scrolled? st)
          (keep-cursor-visible! (editor st)))
        (let ((b (editor st)) (span (room-scheme-highlight st)))
          (when (and (eq? old-lines (lines b)) (not (= old-scroll (scroll b)))) (player-note-scroll! player))
          (when (and span (not (dragging? st)) (player-take-follow! player))
            (let ((top (- (car span) 1)))
              (unless (<= (scroll b) top (+ (scroll b) (editor-rows) -1))
                (set-scroll! b (clamp (- top (quotient (editor-rows) 3))
                                      0 (max 0 (- (vector-length (lines b)) (editor-rows)))))
                (set-editor-scrolled?! st #t)))))))

    ;; The tip for the word of the program under the pointer, in a list, or an empty list.
    ;; ponytail: a kid's own function with the name of one in the catalog gets the catalog's tip; look at
    ;; scheme-defined-functions if kids do that.
    (define (word-tips st)
      (let* ((b (editor st))
             (cols (editor-cols))
             (skip (skip-for b cols))
             (line-no (exact (floor (/ (- (pointer-y st) header-height pad) line-height))))
             (across (exact (floor (/ (- (pointer-x st) gutter-width) char-width))))
             (row (+ (scroll b) line-no))
             (col (+ skip across)))
        (define (here? start len) (and (<= start col) (< col (+ start len))))
        (define (tip start len title text)
          (let ((from (max start skip)) (to (min (+ start len) (+ skip cols))))
            (list (make-tip (list (+ gutter-width (* char-width (- from skip))) (+ header-height pad (* line-height line-no))
                                  (* char-width (- to from)) line-height)
                            (fit-text title 300) text #f))))
        (define (known-word)
          (let loop ((tokens (list-ref (room-scheme-tokens st) row)))
            (cond ((null? tokens) '())
                  ((not (here? (car (car tokens)) (cadr (car tokens)))) (loop (cdr tokens)))
                  ((memq (list-ref (car tokens) 2) '(string comment char)) '())
                  (else
                   (let* ((start (car (car tokens)))
                          (len (cadr (car tokens)))
                          (entry (function-find (string-copy (line-at b row) start (+ start len)))))
                     (if entry (tip start len (function-name entry) (function-about entry)) '()))))))
        (if (not (and (< -1 line-no (editor-rows)) (< -1 across cols) (<= row (last-row b))))
            '()
            (let loop ((spans (room-scheme-undefined-spans st)))
              (cond ((null? spans) (known-word))
                    ((and (= row (car (car spans))) (here? (cadr (car spans)) (list-ref (car spans) 2)))
                     (let ((name (list-ref (car spans) 3)) (suggestion (list-ref (car spans) 4)))
                       (tip (cadr (car spans)) (list-ref (car spans) 2) name
                            (if suggestion
                                (string-append "Did you mean " suggestion "?")
                                "Nothing has this name yet. Check the spelling, or use define to make it."))))
                    (else (loop (cdr spans))))))))

    (define (room-scheme-tips st)
      (define (switch-key place) (and (not (menu st)) (not (eq? place (room-scheme-focus st))) "Tab"))
      (define (about action . args)
        (case action
          ((suggestion)
           (let* ((name (suggestion-name (list-ref (menu-items (menu st)) (car args)))) (entry (function-find name)))
             (list (fit-text name 300) (if entry (function-about entry) "Put this in your code.")
                   (and (= (car args) (menu-chosen (menu st))) "Tab"))))
          ((run pause next speed) (apply player-about (room-scheme-player st) action args))
          ((blocks) (list "Open in Blocks" "See this program as blocks." "F4"))
          ((new) (list "New" "Start a new program. This one is kept." "F9"))
          ((program) (list "Next" "Go to the next program. This one is kept." "F2"))
          ((save) (list "Save" "Keep this program." "Ctrl+S"))
          ((functions)
           (if (panel st)
               (list "Close" "Go back to your program." "F3")
               (list "Functions" "See all the words you can use in code." "F3")))
          ((help) (list "Help" "See how to fix this." "F1"))
          ((category) (list (car args) "Show the functions in this group." #f))
          ((entry)
           (let ((entry (list-ref (panel-shown (panel st)) (car args))))
             (list (fit-text (function-name entry) 300) (function-about entry) #f)))
          ((insert) (list "Insert" "Put this function in your program." "Enter"))
          (else (list "Try it" "Run the example and see what it does." "Tab"))))
      (append
       (if (panel st)
           '()
           (append (list (make-tip (list 0 header-height (left-width) (- (prompt-top) header-height))
                                   "Program" "Click where you want to type." (switch-key 'editor))
                         (make-tip (list 0 (prompt-top) (left-width) (prompt-height))
                                   "Try a line" "Type one line here, and Enter runs it." (switch-key 'repl)))
                   (word-tips st)))
       (target-tips (append (room-scheme-suggestion-targets st) (help-targets st) (room-scheme-targets) (room-scheme-functions-targets st))
                    about)))

    (define (room-scheme-state-summary st)
      (string-append "starter=" (room-scheme-title st)
                     " focus=" (symbol->string (room-scheme-focus st))
                     " lines=" (number->string (vector-length (lines (editor st))))
                     " repl=" (number->string (length (room-scheme-repl-history st)))
                     " last-ok=" (cond ((not (outcome st)) "none") ((get (outcome st) 'ok?) "#t") (else "#f"))
                     (if (panel st)
                         (string-append " functions=" (panel-category (panel st))
                                        " find=" (panel-query (panel st))
                                        " chosen=" (let ((entry (room-scheme-function st)))
                                                     (if entry (function-name entry) "none")))
                         "")
                     (let ((p (room-scheme-player st)))
                       (if (player-active? p)
                           (string-append " step=" (number->string (player-step p)) (if (player-paused? p) " paused" ""))
                           ""))
                     (if (menu st) (string-append " suggest=" (suggestion-name (room-scheme-suggestion st))) "")))

    ;;; The console

    ;; What the last program said, as (kind . row), where kind is output, result, hint, link, or note.
    (define (console-rows st cols)
      (define (rows kind text)
        (apply append
               (map (lambda (line) (map (lambda (row) (cons kind row)) (wrap line cols)))
                    (vector->list (lines (text->buffer text))))))
      (let ((result (outcome st)) (player (room-scheme-player st)))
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
                      ;; How it ends is not told before the step where it does.
                      (cond ((and (player-active? player) (not (player-failed? player)))
                             (rows 'note (player-status player)))
                            ((player-stopped? player) (rows 'note "Stopped."))
                            ((not (get result 'ok?))
                             (let ((message (get result 'error)))
                               (append (rows 'hint (friendly-error message)) (rows 'link see-how) (rows 'note (error-details message)))))
                            ((not nothing?) (rows 'result (string-append "=> " value)))
                            ((= n 0) (rows 'note "Done!"))
                            (else '()))
                      (if (get result 'truncated-draw?) (rows 'note "The canvas is full, so I stopped drawing.") '())
                      (if (get result 'truncated-audio?) (rows 'note "That was a lot of sounds! I left some out.") '()))))))

    (define (room-scheme-console st cols) (map cdr (console-rows st cols)))

    ;; The rows that show: the newest ones, or others if it is scrolled back by `console-scroll`.
    (define (shown-console-rows st)
      (let* ((rows (console-rows st (console-cols)))
             (max-scroll (max 0 (- (length rows) (console-visible-rows))))
             (offset (clamp (room-scheme-console-scroll st) 0 max-scroll)))
        (take (list-tail rows (- max-scroll offset)) (console-visible-rows))))

    ;;; Layout & Toolbar

    (define (left-width) (exact (floor (* 0.55 (km/width)))))
    (define (prompt-height) (+ (* 2 pad) (* line-height (+ 1 shown-repl-history))))
    (define (prompt-top) (- (km/height) (prompt-height)))
    (define (editor-rows) (max 1 (quotient (- (prompt-top) header-height (* 2 pad)) line-height)))
    (define (columns width) (max 1 (quotient width char-width)))
    (define (editor-cols) (columns (- (left-width) gutter-width pad)))
    (define (editor-hit? mx my) (and (<= 0 mx) (< mx (left-width)) (<= header-height my) (< my (prompt-top))))
    (define prompt-text-x (+ pad (* 4 char-width)))
    (define (prompt-cols) (columns (- (left-width) prompt-text-x pad)))
    (define (prompt-hit? mx my) (and (<= 0 mx) (< mx (left-width)) (<= (prompt-top) my) (< my (km/height))))
    (define (right-x) (left-width))
    (define (right-width) (- (km/width) (right-x)))
    (define (cheat-top) (- (km/height) cheat-height))
    (define play-height 44) ; the buttons above the canvas
    (define canvas-top (+ header-height play-height))
    (define (console-top) (+ header-height (exact (floor (* 0.6 (- (cheat-top) header-height))))))
    (define (canvas-height) (- (console-top) canvas-top))
    (define (console-height) (- (cheat-top) (console-top)))
    (define (console-cols) (columns (- (right-width) (* 2 pad))))
    (define (console-visible-rows) (max 1 (quotient (- (console-height) (* 2 pad)) line-height)))
    (define (console-hit? mx my) (and (<= (right-x) mx) (< mx (km/width)) (<= (console-top) my) (< my (cheat-top))))

    (define header-hint "Esc: rooms")
    (define pill-y 10)
    (define pill-h 28)
    (define pill-gap 8)
    (define next-pill-w 120)
    (define new-pill-w 108)
    (define save-pill-w 168)
    (define blocks-pill-w 188)
    (define functions-pill-w 188)

    (define (text-width text scale) (* scale (max 0 (- (* 6 (string-length text)) 1))))

    ;; Clickable pills as (x y w h action), shared between drawing and hit-testing.
    (define (room-scheme-targets)
      (let* ((right (- (qb-header-right) (text-width header-hint 2) 14))
             (save-x (- right save-pill-w))
             (next-x (- save-x pill-gap next-pill-w))
             (new-x (- next-x pill-gap new-pill-w)))
        (append
         (list (list (- new-x pill-gap blocks-pill-w) pill-y blocks-pill-w pill-h 'blocks)
               (list new-x pill-y new-pill-w pill-h 'new)
               (list next-x pill-y next-pill-w pill-h 'program)
               (list save-x pill-y save-pill-w pill-h 'save)
               (list (- (km/width) pad functions-pill-w) (+ (cheat-top) (/ (- cheat-height pill-h) 2))
                     functions-pill-w pill-h 'functions))
         (player-targets (+ (right-x) pad) (+ header-height (/ (- play-height pill-h) 2)) (- (right-width) (* 2 pad))
                         pill-h))))

    ;; The Functions panel, from the top: the search box, the categories beside the list, and the chosen function.
    (define panel-row 28)
    (define panel-find-y (+ header-height pad))
    (define panel-list-y (+ panel-find-y pill-h pad))
    (define panel-list-x 240)
    (define panel-about-height 274)
    (define (panel-about-y) (- (km/height) panel-about-height))
    (define (panel-rows) (max 1 (quotient (- (panel-about-y) panel-list-y pad) panel-row)))

    ;; Where the friendly error beside the step that failed goes, as the arguments of draw-bubble, or #f.
    (define (failure-note st)
      (let* ((span (room-scheme-highlight st)) (b (editor st)) (row (and span (- (car span) 1))))
        (and span (not (panel st)) (player-failed? (room-scheme-player st)) (<= (scroll b) row (+ (scroll b) (editor-rows) -1))
             (let* ((end (min (- (list-ref span 2) 1) (+ (scroll b) (editor-rows) -1)))
                    (y (lambda (row) (+ header-height pad (* line-height (- row (scroll b)))))))
               (list (friendly-error (get (outcome st) 'error)) gutter-width (y row) (y (+ end 1))
                     (- (left-width) gutter-width pad) (prompt-top))))))

    (define (message-rect) (list pad (+ (prompt-top) 6) (- (left-width) (* 2 pad)) 28))

    ;; What leads to the guide: a message about a mistake, the note beside the step that failed, and a row of the console.
    (define (help-targets st)
      (let ((note (failure-note st)))
        (append
         (if (and (room-scheme-message st) (message-page st) (not (panel st))) (list (append (message-rect) '(help))) '())
         (if note (list (append (apply bubble-rect note) '(help))) '())
         (if (failure-shows? st)
             (let loop ((rows (shown-console-rows st)) (y (+ (console-top) pad)))
               (cond ((null? rows) '())
                     ((eq? (car (car rows)) 'link)
                      (list (list (+ (right-x) pad) y (* char-width (string-length see-how)) line-height 'help)))
                     (else (loop (cdr rows) (+ y line-height)))))
             '()))))

    ;; What can be clicked in the open panel, as (x y w h action [value]).
    (define (room-scheme-functions-targets st)
      (define (rows x w action values)
        (let loop ((values values) (y panel-list-y))
          (if (null? values)
              '()
              (cons (list x y w panel-row action (car values)) (loop (cdr values) (+ y panel-row))))))
      (define (indexes from to) (if (< from to) (cons from (indexes (+ from 1) to)) '()))
      (let ((p (panel st)) (entry (room-scheme-function st)) (y (- (km/height) pad pill-h)))
        (if (not p)
            '()
            (append
             (list (list (- (left-width) pad 156) panel-find-y 156 pill-h 'functions))
             (rows pad (- panel-list-x (* 2 pad)) 'category panel-categories)
             (rows panel-list-x (- (left-width) panel-list-x pad) 'entry
                   (indexes (panel-top p) (min (length (panel-shown p)) (+ (panel-top p) (panel-rows)))))
             (if entry (list (list pad y 196 pill-h 'insert)) '())
             (if (and entry (function-example entry)) (list (list (+ pad 196 pill-gap) y 172 pill-h 'try)) '())))))

    ;; Where the list goes, as (x y w), under the cursor, or above it when there is no room below. It stays off the drawing.
    (define (menu-place st shown)
      (let* ((b (active st))
             (editor? (eq? b (editor st)))
             (caret-x (+ (if editor? gutter-width prompt-text-x)
                         (* char-width (- (menu-start (menu st)) (skip-for b (if editor? (editor-cols) (prompt-cols)))))))
             (caret-y (if editor?
                          (+ header-height pad 4 (* line-height (- (row b) (scroll b))))
                          (+ (prompt-top) pad 4 (* line-height shown-repl-history))))
             (longest (lambda (part) (apply max (map (lambda (item) (string-length (part item))) shown))))
             (w (min (- (left-width) (* 2 pad))
                     (+ 16 (* char-width (+ 2 (longest suggestion-name) (longest suggestion-hint))))))
             (h (* menu-row (length shown)))
             (below (+ caret-y char-height 6)))
        (list (clamp (- caret-x 8) pad (- (left-width) pad w))
              (if (<= (+ below h) (km/height)) below (max header-height (- caret-y 6 h)))
              w)))

    (define menu-row 24)

    ;; The rows of the list of suggestions, as (x y w h suggestion index). It moves so that the chosen one shows. There
    ;; are none while the wheel has moved the cursor out of view.
    (define (room-scheme-suggestion-targets st)
      (let ((m (menu st)) (b (active st)))
        (if (or (not m)
                (and (eq? b (editor st)) (not (<= (scroll b) (row b) (+ (scroll b) (editor-rows) -1)))))
            '()
            (let* ((top (max 0 (- (menu-chosen m) menu-rows -1)))
                   (shown (take (list-tail (menu-items m) top) menu-rows))
                   (place (menu-place st shown)))
              (let loop ((rest shown) (i top) (y (cadr place)))
                (if (null? rest)
                    '()
                    (cons (list (car place) y (list-ref place 2) menu-row 'suggestion i)
                          (loop (cdr rest) (+ i 1) (+ y menu-row)))))))))

    (define (target-at targets x y)
      (cond ((null? targets) #f)
            ((let ((t (car targets)))
               (and (<= (car t) x) (< x (+ (car t) (list-ref t 2)))
                    (<= (cadr t) y) (< y (+ (cadr t) (list-ref t 3)))))
             (car targets))
            (else (target-at (cdr targets) x y))))

    (define (fit-text text max-width)
      (let ((max-chars (quotient max-width char-width)))
        (cond ((<= max-chars 0) "")
              ((<= (string-length text) max-chars) text)
              ((<= max-chars 3) (string-copy text 0 max-chars))
              (else (string-append (string-copy text 0 (- max-chars 3)) "...")))))

    ;;; Drawing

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

    ;; Marks the running expression behind the code, with its pass or answer after its first line.
    (define (draw-step st x skip cols start-row end-row row-y)
      (let* ((p (room-scheme-player st)) (span (room-scheme-highlight st)) (color (player-color p)))
        (when span
          (let loop ((r (max start-row (- (car span) 1))))
            (when (<= r (min end-row (- (list-ref span 2) 1)))
              (let ((part (span-on-line span r (line-at (editor st) r))))
                (when part
                  (let ((from (max (car part) skip)) (to (min (cdr part) (+ skip cols))))
                    (when (< from to)
                      (apply km/rect (+ x (* char-width (- from skip))) (- (row-y r) 4)
                             (* char-width (- to from)) line-height
                             (list (car color) (cadr color) (list-ref color 2) (if (player-new-step? p) 190 110)))))))
              (loop (+ r 1))))
          (let ((r (- (car span) 1)))
            (when (<= start-row r end-row)
              (let loop ((tags (filter-true (list (player-pass p) (player-answer p))))
                         (left (min (+ x 12 (* char-width (max 0 (- (string-length (line-at (editor st) r)) skip))))
                                    (- (left-width) 160))))
                (when (pair? tags)
                  (draw-tag (car tags) left (- (row-y r) 4) 72)
                  (loop (cdr tags) (+ left 76)))))))))

    (define (filter-true items) (apply append (map (lambda (item) (if item (list item) '())) items)))

    (define (draw-failure st)
      (let ((note (failure-note st))) (when note (apply draw-bubble note))))

    ;; Marks when each part of the program runs: a bar at the left edge, and a small label on its first row with room.
    (define (draw-parts st cols skip start-row end-row row-y)
      (for-each
       (lambda (part)
         (let* ((once? (car part))
                (text (if once? "runs once" "again and again"))
                (color (qb-palette-color (if once? 'accent-ochre 'accent-teal)))
                (from (max start-row (cadr part)))
                (to (min end-row (list-ref part 2)))
                (free (- cols (quotient (string-length text) 2) 2))) ; its letters are half as wide as the code's
           (when (<= from to)
             (apply km/rect 3 (- (row-y from) 4) 4 (* line-height (+ 1 (- to from))) color)
             (let loop ((row from))
               (cond ((> row to) #f)
                     ((< (- (string-length (line-at (editor st) row)) skip) free)
                      (apply km/text text (- (left-width) pad (* 6 (string-length text))) (+ (row-y row) 4) 1 color))
                     (else (loop (+ row 1))))))))
       (room-scheme-parts st)))

    (define (draw-editor st)
      (let* ((b (editor st))
             (x gutter-width)
             (cols (editor-cols))
             (skip (if (dragging? st) (drag-skip st) (skip-for b cols)))
             (start-row (clamp (scroll b) 0 (last-row b)))
             (end-row (min (last-row b) (+ start-row (editor-rows) -1)))
             (muted (qb-palette-color 'muted-ink))
             (all-toks (room-scheme-tokens st))
             (row-y (lambda (row) (+ header-height pad 4 (* line-height (- row start-row))))))
        ;; Selection highlight behind code and parens.
        (let ((sel (selection-bounds st)))
          (when sel
            (let* ((sky (qb-palette-color 'accent-sky))
                   (sel-color (list (car sky) (cadr sky) (list-ref sky 2) 80))
                   (r1 (car (car sel))) (c1 (cdr (car sel)))
                   (r2 (car (cdr sel))) (c2 (cdr (cdr sel))))
              (let loop ((r (max start-row r1)))
                (when (<= r (min end-row r2))
                  (let* ((s-col (if (= r r1) c1 0))
                         (e-col (if (= r r2) c2 (+ (string-length (line-at b r)) 1)))
                         (vis-s (max s-col skip))
                         (vis-e (min e-col (+ skip cols))))
                    (when (< vis-s vis-e)
                      (apply km/rect (+ x (* char-width (- vis-s skip)))
                             (- (row-y r) 3)
                             (* char-width (- vis-e vis-s))
                             (+ char-height 6)
                             sel-color)))
                  (loop (+ r 1)))))))
        (draw-step st x skip cols start-row end-row row-y)
        ;; Matching parenthesis highlight.
        (for-each
         (lambda (place)
           (let ((pr (car place))
                 (pc (cdr place)))
             (when (and (<= start-row pr end-row) (<= skip pc) (< pc (+ skip cols)))
               (apply km/rect (+ x (* char-width (- pc skip)) -1) (- (row-y pr) 3) char-width (+ char-height 6)
                      (qb-palette-color 'accent-ochre)))))
         (or (match st) '()))
        (draw-parts st cols skip start-row end-row row-y)
        ;; Line numbers and syntax-highlighted code.
        (let loop ((row start-row)
                   (toks (if (< start-row (length all-toks)) (list-tail all-toks start-row) '())))
          (when (<= row end-row)
            (let ((number (number->string (+ row 1)))
                  (line-toks (if (pair? toks) (car toks) '())))
              (apply km/text number (- x 12 (* 6 (string-length number))) (+ (row-y row) 4) 1 muted)
              (scheme-draw-highlighted-line (line-at b row) line-toks x (row-y row) skip cols 2))
            (loop (+ row 1) (if (pair? toks) (cdr toks) '()))))
        ;; Red squiggly underlines for undefined symbols.
        (for-each
         (lambda (sp)
           (let ((srow (car sp))
                 (scol (cadr sp))
                 (slen (list-ref sp 2)))
             (when (<= start-row srow end-row)
               (let ((vis-s (max scol skip))
                     (vis-e (min (+ scol slen) (+ skip cols))))
                 (when (< vis-s vis-e)
                   (scheme-draw-squiggly (+ x (* char-width (- vis-s skip)))
                                         (+ (row-y srow) char-height 1)
                                         (* char-width (- vis-e vis-s))))))))
         (room-scheme-undefined-spans st))
        (when (and (eq? (room-scheme-focus st) 'editor)
                   (<= start-row (row b) end-row)
                   (<= skip (col b) (+ skip cols)))
          (draw-caret (+ x (* char-width (- (col b) skip))) (row-y (row b))))
        (draw-frame 0 header-height (left-width) (- (prompt-top) header-height) (eq? (room-scheme-focus st) 'editor))))

    (define (draw-prompt st)
      (let* ((b (prompt st))
             (top (prompt-top))
             (x prompt-text-x)
             (y (+ top pad 4 (* line-height shown-repl-history)))
             (cols (prompt-cols))
             (skip (skip-for b cols)))
        (apply km/rect 0 top (left-width) (prompt-height) (qb-palette-color 'panel-bg))
        (let loop ((past (take (room-scheme-repl-history st) shown-repl-history)) (y (- y line-height)))
          (when (pair? past)
            (draw-code (car past) x y 0 cols (qb-palette-color 'muted-ink))
            (loop (cdr past) (- y line-height))))
        (draw-label "qb>" pad y (qb-palette-color 'accent-teal))
        (scheme-draw-highlighted-line (line b) (room-scheme-repl-tokens st) x y skip cols 2)
        (when (eq? (room-scheme-focus st) 'repl) (draw-caret (+ x (* char-width (- (col b) skip))) y))
        (draw-frame 0 top (left-width) (prompt-height) (eq? (room-scheme-focus st) 'repl))))

    ;; It covers old prompt lines, which are out of the way of the cursor.
    (define (draw-message st)
      (when (room-scheme-message st)
        (apply qb-draw-pill
               (append (message-rect)
                       (list (string-append (room-scheme-message st) (if (message-page st) (string-append "  " see-how) ""))
                             (qb-palette-color 'ink) (qb-palette-color 'canvas-bg))))))

    (define (draw-suggestions st)
      (let ((rows (room-scheme-suggestion-targets st)))
        (when (pair? rows)
          (let* ((first (car rows)) (x (car first)) (y (cadr first)) (w (list-ref first 2)) (h (* menu-row (length rows)))
                 (items (map (lambda (t) (list-ref (menu-items (menu st)) (list-ref t 5))) rows))
                 (hint-x (+ x 8 (* char-width (+ 2 (apply max (map (lambda (i) (string-length (suggestion-name i))) items)))))))
            (apply km/rect x y w h (qb-palette-color 'panel-bg))
            (for-each
             (lambda (t item)
               (let ((chosen? (= (list-ref t 5) (menu-chosen (menu st)))) (y (cadr t)))
                 (when chosen? (apply km/rect x y w menu-row (qb-palette-color 'panel-border)))
                 (draw-label (fit-text (suggestion-name item) (- w 16)) (+ x 8) (+ y 5)
                             (qb-palette-color (if chosen? 'ink 'accent-teal)))
                 (draw-label (fit-text (suggestion-hint item) (- (+ x w -8) hint-x)) hint-x (+ y 5)
                             (qb-palette-color 'muted-ink))))
             rows items)
            (draw-frame x y w h #t)))))

    (define (draw-panel st)
      (let* ((p (panel st))
             (entry (room-scheme-function st))
             (w (left-width))
             (cols (columns (- w (* 2 pad))))
             (ink (qb-palette-color 'ink))
             (muted (qb-palette-color 'muted-ink))
             (paper (qb-palette-color 'canvas-bg))
             (searching? (not (blank? (panel-query p))))
             (find-x (+ pad (* 6 char-width)))
             (find-w (- w find-x 156 (* 2 pad)))
             (query (let* ((text (panel-query p)) (n (string-length text)))
                      (string-copy text (max 0 (- n (columns (- find-w 18)))))))
             (about-y (panel-about-y)))
        ;; One row of text, or a list of them, in order down the page. Returns the next y.
        (define (put-rows rows x y color)
          (if (null? rows)
              y
              (begin (draw-label (car rows) x y color) (put-rows (cdr rows) x (+ y line-height) color))))
        (km/push-clip 0 header-height w (- (km/height) header-height))
        (draw-label "Find:" pad (+ panel-find-y 7) muted)
        (draw-frame find-x panel-find-y find-w pill-h #t)
        (draw-label query (+ find-x 8) (+ panel-find-y 7) ink)
        (draw-caret (+ find-x 8 (* char-width (string-length query))) (+ panel-find-y 7))
        (apply km/rect 0 about-y w panel-about-height (qb-palette-color 'panel-bg))
        (for-each
         (lambda (t)
           (let ((x (car t)) (y (cadr t)) (tw (list-ref t 2)) (th (list-ref t 3)))
             (define (row text chosen?)
               (when chosen? (apply km/rect x y tw th (qb-palette-color 'panel-border)))
               (draw-label (fit-text text (- tw 12)) (+ x 6) (+ y 7) (if chosen? ink muted)))
             (case (list-ref t 4)
               ((functions) (qb-draw-pill x y tw th "Close (Esc)" muted paper))
               ((category)
                (row (list-ref t 5) (and (not searching?) (string=? (list-ref t 5) (panel-category p)))))
               ((entry)
                (row (function-name (list-ref (panel-shown p) (list-ref t 5))) (= (list-ref t 5) (panel-chosen p))))
               ((insert) (qb-draw-pill x y tw th "Insert (Enter)" (qb-palette-color 'accent-teal) paper))
               ((try) (qb-draw-pill x y tw th "Try it (Tab)" (qb-palette-color 'accent-sage) paper)))))
         (room-scheme-functions-targets st))
        (if (not entry)
            (put-rows (wrap (if searching?
                                "Nothing has that name. Try a shorter word."
                                "Use define in your program to make your own functions.")
                            cols)
                      pad (+ about-y pad) muted)
            (let* ((y (put-rows (wrap (function-call entry) cols) pad (+ about-y pad) (qb-palette-color 'accent-teal)))
                   (y (put-rows (wrap (function-about entry) cols) pad (+ y 4) ink))
                   (y (if (null? (function-aliases entry))
                          y
                          (put-rows (list (apply string-append "Also:"
                                                 (map (lambda (name) (string-append " " name)) (function-aliases entry))))
                                    pad y muted))))
              (when (function-example entry)
                (let ((lines (vector->list (lines (text->buffer (function-example entry))))))
                  (let loop ((lines lines) (tokens (scheme-tokenize-lines lines)) (y (+ y 10)))
                    (when (pair? lines)
                      (scheme-draw-highlighted-line (car lines) (car tokens) (* 2 pad) y 0 (- cols 1) 2)
                      (loop (cdr lines) (cdr tokens) (+ y line-height))))))))
        (km/pop-clip)
        (draw-frame 0 header-height w (- (km/height) header-height) #t)))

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
        (let ((turtle (player-turtle (room-scheme-player st))))
          (turtle-marker (px (car turtle)) (py (cadr turtle)) (list-ref turtle 2)))))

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

    (define (draw-console st)
      (let loop ((rows (shown-console-rows st)) (y (+ (console-top) pad 4)))
        (when (pair? rows)
          (draw-label (cdr (car rows)) (+ (right-x) pad) y
                      (qb-palette-color (case (car (car rows))
                                          ((output) 'ink)
                                          ((result) 'accent-teal)
                                          ((hint) 'accent-plum)
                                          ((link) 'accent-sky)
                                          (else 'muted-ink))))
          (loop (cdr rows) (+ y line-height)))))

    (define (draw-toolbar-pills st)
      (let ((paper (qb-palette-color 'canvas-bg)))
        (for-each
         (lambda (t)
           (let ((tx (car t)) (ty (cadr t)) (tw (list-ref t 2)) (th (list-ref t 3)) (action (list-ref t 4)))
             (case action
               ((blocks)
                (qb-draw-pill tx ty tw th "Open in Blocks (F4)" (qb-palette-color 'accent-sky) paper))
               ((program) (qb-draw-pill tx ty tw th "Next (F2)" (qb-palette-color 'muted-ink) paper))
               ((new) (qb-draw-pill tx ty tw th "New (F9)" (qb-palette-color 'accent-teal) paper))
               ((save) (qb-draw-pill tx ty tw th "Save (Ctrl+S)" (qb-palette-color 'accent-sage) paper))
               ((functions) (qb-draw-pill tx ty tw th "Functions (F3)" (qb-palette-color 'accent-plum) paper))
               (else (apply player-draw-target (room-scheme-player st) t)))))
         (room-scheme-targets))))

    (define (room-scheme-draw st)
      (let* ((x (right-x))
             (w (right-width))
             (ct (cheat-top))
             (ch (canvas-height))
             (targets (room-scheme-targets))
             (sub-x (+ 32 (text-width "Code" 3)))
             (max-sub-w (max 0 (- (car (car targets)) 16 sub-x)))
             (raw-sub (or (and (panel st) (room-scheme-message st)) (room-scheme-undef-hint st) (room-scheme-title st))))
        (apply km/clear (qb-palette-color 'canvas-bg))
        (if (panel st)
            (draw-panel st)
            (begin (draw-editor st) (draw-prompt st) (draw-failure st) (draw-message st) (draw-suggestions st)))
        (apply km/rect x header-height w play-height (qb-palette-color 'panel-bg))
        (draw-canvas st x canvas-top w ch)
        (draw-console st)
        (apply km/rect x ct w cheat-height (qb-palette-color 'panel-bg))
        (let ((cheat-w (- w functions-pill-w (* 3 pad))))
          (draw-label (fit-text "forward turn-right color" cheat-w) (+ x pad) (+ ct 8) (qb-palette-color 'muted-ink))
          (draw-label (fit-text "repeat note drum gate-add" cheat-w) (+ x pad) (+ ct 30) (qb-palette-color 'muted-ink)))
        (qb-draw-room-header "Code" (fit-text raw-sub max-sub-w) header-hint)
        (draw-toolbar-pills st)))))
