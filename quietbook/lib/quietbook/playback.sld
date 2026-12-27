;;; (quietbook playback) — runs a program one step at a time, for the Blocks and Code rooms.
;;;
;;; A program runs all at once, between frames, and then the host plays its steps back; see qb/sandbox-playback in
;;; (quietbook host). Each room has a player, which keeps the kid's speed for that room and knows whether what the host
;;; plays is still that room's program. Everything a player says about a step is #f while there is none to show.
;;;
;;; A program with a function `draw` goes on after its setup: the host calls `draw` again and again until the player stops.
(define-library (quietbook playback)
  (export make-player player-update! player-run! player-halt! player-leave! player-act! player-speed
          player-own? player-active? player-paused? player-failed? player-stopped?
          player-draws player-step player-count player-span player-pass player-answer player-turtle player-status
          player-new-step? player-note-scroll! player-take-follow!
          player-targets player-draw-target player-about player-color
          span-on-line turtle-marker draw-tag draw-bubble bubble-rect wrap
          friendly-error error-details error-page error-pages see-how)
  (import (scheme base) (scheme inexact)
          (quietbook host) (quietbook komodo) (quietbook theme))
  (begin
    (define speeds '((slow . 0.8) (medium . 0.3) (instant . 0))) ; seconds per step
    (define flash-seconds 0.15)
    (define scroll-seconds 2)

    (define-record-type <player>
      (new-player speed mine waiting? view turtle age hold follow?)
      player?
      (speed player-speed set-speed!)
      (mine mine set-mine!) ; the number of this room's program, or #f
      (waiting? waiting? set-waiting!) ; for that program to run
      (view view set-view!) ; what (qb/sandbox-playback) said about it, or #f
      (turtle player-turtle set-turtle!) ; (x y heading) when the program was last seen
      (age age set-age!) ; seconds since a new step showed
      (hold hold set-hold!) ; seconds until the view may scroll by itself again
      (follow? follow? set-follow!)) ; whether there is a new step to scroll to

    (define (make-player speed) (new-player speed #f #f #f '(0 0 -90) 0 0 #f))

    (define (seen p key) (and (view p) (cdr (assq key (view p)))))
    (define (player-own? p) (and (view p) #t))
    (define (player-paused? p) (seen p 'paused?))
    (define (player-active? p) (or (seen p 'playing?) (player-paused? p))) ; playing or paused
    (define (player-failed? p) (seen p 'failed?)) ; and the step that failed is the one that shows
    (define (player-step p) (seen p 'step))
    (define (player-count p) (seen p 'count))
    ;; How many times its `draw` was called, or #f for a program that has none.
    (define (player-draws p) (seen p 'draws))
    ;; Whether it ended before its last step. One that draws again and again has no last step.
    (define (player-stopped? p)
      (and (view p) (not (player-active? p))
           (or (< (player-step p) (player-count p)) (and (player-draws p) (not (player-failed? p))))))

    (define (shown p key) (and (or (player-active? p) (player-failed? p)) (seen p key)))
    (define (player-span p) (shown p 'span)) ; (start-line start-column end-line end-column)
    (define (player-pass p) (shown p 'pass)) ; (number of-how-many)
    (define (player-answer p) (shown p 'answer)) ; yes or no

    (define (refresh! p)
      (let* ((result (qb/sandbox-result))
             (new (and (mine p) (= (mine p) (cdr (assq 'seq result))) (cons (assq 'draws result) (qb/sandbox-playback))))
             (old-step (player-step p))
             (old-draws (player-draws p)))
        (set-view! p new)
        (when new
          (set-turtle! p (cdr (assq 'turtle new)))
          (unless (and (eqv? old-step (player-step p)) (eqv? old-draws (player-draws p)))
            (set-age! p 0)
            (set-follow! p #t)))))

    (define (command! p . command)
      (apply qb/sandbox-playback-set! command)
      (refresh! p))

    ;; Call at the start of each frame.
    (define (player-update! p dt)
      (set-age! p (+ (age p) dt))
      (set-hold! p (max 0 (- (hold p) dt)))
      (let ((result (qb/sandbox-result)))
        (when (and (waiting? p) (not (cdr (assq 'pending? result))))
          (set-waiting! p #f)
          (set-mine! p (cdr (assq 'seq result)))))
      (refresh! p))

    ;; Queues a program at this player's speed; see qb/sandbox-run!. With paused?, it waits at its first step. Returns #f
    ;; if there was no room for it.
    (define (player-run! p source fresh? paused?)
      (let ((queued? (qb/sandbox-run! source fresh?)))
        (when queued?
          (qb/sandbox-playback-set! 'delay (cdr (assq (player-speed p) speeds)))
          (when paused? (qb/sandbox-playback-set! 'step))
          (set-waiting! p #t)
          (set-mine! p #f)
          (set-view! p #f)
          (set-hold! p 0))
        queued?))

    ;; Call when the program is edited. Its steps no longer fit what is on the screen.
    (define (player-halt! p)
      (when (player-active? p) (qb/sandbox-playback-set! 'stop))
      (set-waiting! p #f)
      (set-mine! p #f)
      (set-view! p #f))

    ;; Call when the kid leaves the room. Only a program that would go on without end stops.
    (define (player-leave! p)
      (when (and (player-active? p) (player-draws p)) (command! p 'stop)))

    ;; The one that (speed) picks.
    (define (next-speed p) (cadr (memq (player-speed p) '(slow medium instant slow))))

    ;; Does what one of the buttons is for: (run), (pause), (next), or (speed name). (speed) picks the next one.
    ;; Calls (run! paused?) when the room should run its program.
    (define (player-act! p action run!)
      (case (car action)
        ((run) (if (player-active? p) (command! p 'stop) (run! #f)))
        ((pause) (when (player-active? p) (command! p (if (player-paused? p) 'resume 'pause))))
        ((next) (if (player-active? p) (command! p 'step) (run! #t)))
        ((speed)
         (set-speed! p (if (pair? (cdr action)) (cadr action) (next-speed p)))
         (when (player-active? p) (command! p 'delay (cdr (assq (player-speed p) speeds)))))))

    ;; Whether the step has only just come. A flash then tells two steps at the same place apart.
    (define (player-new-step? p) (< (age p) flash-seconds))

    ;; Call when the kid moves the view.
    (define (player-note-scroll! p) (set-hold! p scroll-seconds))

    ;; Whether to scroll to the step now. That is once for each step, but not soon after the kid moved the view.
    (define (player-take-follow! p)
      (and (follow? p) (= (hold p) 0) (begin (set-follow! p #f) #t)))

    (define (pass-text pass) (string-append (number->string (car pass)) " of " (number->string (cadr pass))))

    ;; One line about the step.
    (define (player-status p)
      (cond
       ((not (player-active? p)) #f)
       ((and (player-draws p) (> (player-draws p) 0) (eq? (player-speed p) 'instant) (not (player-paused? p)))
        "Drawing again and again")
       (else
        (string-append (if (player-paused? p) "Paused at step " "Step ")
                       (pass-text (list (player-step p) (player-count p)))
                       (if (player-pass p) (string-append "  Repeat " (pass-text (player-pass p))) "")
                       (case (player-answer p) ((yes) "  Answer: yes") ((no) "  Answer: no") (else ""))))))

    ;;; The buttons

    ;; As (x y w h action argument ...), in a row this wide.
    (define gap 8)
    (define (player-targets x y w h)
      (let* ((rest (- w (* 3 h) (* 4 gap)))
             (run-w (* 0.27 rest))
             (pause-w (* 0.32 rest))
             (speed-x (+ x run-w gap))
             (pause-x (+ speed-x (* 3 h) (* 2 gap))))
        (list (list x y run-w h 'run)
              (list speed-x y h h 'speed 'slow)
              (list (+ speed-x h (/ gap 2)) y h h 'speed 'medium)
              (list (+ speed-x (* 2 h) gap) y h h 'speed 'instant)
              (list pause-x y pause-w h 'pause)
              (list (+ pause-x pause-w gap) y (- rest run-w pause-w) h 'next))))

    (define (player-draw-target p x y w h action . args)
      (define (pill text color) (qb-draw-pill x y w h text (qb-palette-color color) (qb-palette-color 'canvas-bg)))
      (case action
        ((run) (if (player-active? p) (pill "Stop (F5)" 'accent-terracotta) (pill "Run (F5)" 'accent-teal)))
        ((pause)
         (if (player-active? p)
             (pill (if (player-paused? p) "Go on (F6)" "Pause (F6)") 'accent-plum)
             (qb-draw-pill x y w h "Pause (F6)" (qb-palette-color 'panel-border) (qb-palette-color 'muted-ink))))
        ((next) (pill "Next Step (F7)" 'accent-sage))
        (else
         (let* ((chosen? (eq? (car args) (player-speed p)))
                (back (qb-palette-color (if chosen? 'accent-teal 'panel-border)))
                (color (qb-palette-color (if chosen? 'canvas-bg 'muted-ink))))
           (qb-draw-pill x y w h "" back color)
           (draw-speed (car args) (+ x (/ w 2)) (+ y (/ h 2)) (/ h 28) color back)))))

    ;; What the tip for a button says, as (title text key).
    (define (player-about p action . args)
      (case action
        ((run) (if (player-active? p) (list "Stop" "Stop your program." "F5") (list "Run" "Start your program." "F5")))
        ((pause)
         (cond ((player-paused? p) (list "Go on" "Keep going from here." "F6"))
               ((player-active? p) (list "Pause" "Wait at this step." "F6"))
               (else (list "Pause" "Make your program wait while it runs." "F6"))))
        ((next) (list "Next step" "Do one step, and then wait." "F7"))
        (else
         (append (case (car args)
                   ((slow) (list "Slow" "Show the steps at turtle speed."))
                   ((medium) (list "Quick" "Show the steps at rabbit speed."))
                   (else (list "Instant" "Do all the steps right away.")))
                 (list (and (eq? (car args) (next-speed p)) "F8"))))))

    ;; A turtle, a rabbit, or a bolt of lightning, around a point.
    (define (draw-speed speed cx cy unit color back)
      (define (at x) (+ cx (* unit x)))
      (define (down y) (+ cy (* unit y)))
      (define (ball x y r color) (apply km/circle (at x) (down y) (* unit r) color))
      (define (box x y w h color) (apply km/rect (at x) (down y) (* unit w) (* unit h) color))
      (case speed
        ((slow)
         (ball -2 0 6.5 color)
         (box -9 2 15 6 back) ; the shell is flat below
         (box -8 2 12 2 color)
         (box -7 4 3 3 color)
         (box 0 4 3 3 color)
         (ball 7 0 2.8 color))
        ((medium)
         (ball -2 3.5 5 color)
         (ball 4 0 3.5 color)
         (ball -7.5 3 2 color)
         (apply km/line (at 3) (down -1) (at 0) (down -8.5) (* unit 2.4) color)
         (apply km/line (at 5) (down -1) (at 4.5) (down -9) (* unit 2.4) color))
        (else
         (apply km/triangle (at 3) (down -9) (at -6) (down 2) (at 1) (down 2) color)
         (apply km/triangle (at -3) (down 9) (at 6) (down -2) (at -1) (down -2) color))))

    ;;; Drawing a step

    ;; The color to mark the step with.
    (define (player-color p) (qb-palette-color (if (player-failed? p) 'accent-terracotta 'accent-ochre)))

    ;; The part of a line that is in a span, as (from . to), or #f. Lines and characters count from 0.
    (define (span-on-line span line text)
      (define (indentation)
        (let loop ((i 0))
          (if (and (< i (string-length text)) (char=? (string-ref text i) #\space)) (loop (+ i 1)) i)))
      (let ((first (- (car span) 1)) (last (- (list-ref span 2) 1)))
        (and (<= first line last)
             (let ((from (if (= line first) (- (cadr span) 1) (indentation)))
                   (to (if (= line last) (- (list-ref span 3) 1) (string-length text))))
               (and (< from to) (cons from to))))))

    ;; An arrowhead that points the way the turtle does.
    (define (turtle-marker x y heading)
      (let* ((angle (* (/ (acos -1.0) 180) heading))
             (corner-x (lambda (turn r) (+ x (* r (cos (+ angle turn))))))
             (corner-y (lambda (turn r) (+ y (* r (sin (+ angle turn)))))))
        (apply km/triangle (corner-x 0 12) (corner-y 0 12) (corner-x 2.5 10) (corner-y 2.5 10)
               (corner-x -2.5 10) (corner-y -2.5 10) (qb-palette-color 'accent-teal))))

    ;; A small badge for a pass, as in player-pass, or an answer.
    (define tag-height 22)
    (define (draw-tag what x y w)
      (qb-draw-pill x y w tag-height
                    (cond ((pair? what) (pass-text what)) ((eq? what 'yes) "yes") (else "no"))
                    (qb-palette-color
                     (cond ((pair? what) 'accent-plum) ((eq? what 'yes) 'accent-teal) (else 'muted-ink)))
                    (qb-palette-color 'canvas-bg)))

    ;; Rows of at most `cols` characters, broken at a space where there is one.
    (define (wrap text cols)
      (if (<= (string-length text) cols)
          (list text)
          (let loop ((i cols))
            (cond ((= i 0) (cons (string-copy text 0 cols) (wrap (string-copy text cols) cols)))
                  ((char=? (string-ref text i) #\space)
                   (cons (string-copy text 0 i) (wrap (string-copy text (+ i 1)) cols)))
                  (else (loop (- i 1)))))))

    ;; A friendly error just below the line from `top` to `bottom`, or above it if it would end after `limit`. Its last
    ;; row leads to the guide, and a click anywhere on it does too.
    (define (bubble-rows text w) (wrap text (max 1 (exact (floor (/ (- w 20) 12))))))
    (define (bubble-rect text x top bottom w limit)
      (let ((h (+ 34 (* 20 (length (bubble-rows text w))))))
        (list x (if (<= (+ bottom 4 h) limit) (+ bottom 4) (- top 4 h)) w h)))
    (define (draw-bubble text x top bottom w limit)
      (let* ((rows (bubble-rows text w))
             (rect (bubble-rect text x top bottom w limit)) (y (cadr rect)) (h (list-ref rect 3)))
        (apply km/rect x y w h (qb-palette-color 'canvas-bg))
        (apply km/rect-lines x y w h 2 (qb-palette-color 'accent-terracotta))
        (let loop ((rows rows) (y (+ y 10)))
          (cond ((pair? rows)
                 (apply km/text (car rows) (+ x 10) y 2 (qb-palette-color 'ink))
                 (loop (cdr rows) (+ y 20)))
                (else (apply km/text see-how (+ x 10) y 2 (qb-palette-color 'accent-sky)))))))

    ;;; Errors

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
    (define (friendly-error message)
      (let ((name (after message "nbound variable: ")))
        (if name
            (string-append "I don't know \"" (string-copy message name)
                           "\" yet. Check the spelling, or use define to make it.")
            (let loop ((hints hints))
              (cond ((null? hints) "That didn't work yet, and that's okay. Change one small thing and try again.")
                    ((after message (car (car hints))) (cdr (car hints)))
                    (else (loop (cdr hints))))))))

    ;; What stands for the way from an error to its page in the guide.
    (define see-how "See how to fix it (F1)")

    ;; The page of the guide that explains the errors that contain a string. The first one that fits counts. The ones
    ;; that start with "has no matching" come from (quietbook code-reader).
    (define error-pages
      '(("input ended inside" . code-parens)
        ("unbalanced close" . code-parens)
        ("rong type to apply" . code-parens)
        ("has no matching )" . code-parens)
        ("has no matching (" . code-parens)
        ("too many parentheses" . code-parens)
        ("string was not closed" . code-quotes)
        ("has no matching \"" . code-quotes)
        ("nbound variable: " . code-squiggles)
        ("ran for too long" . code-draw)
        ("know the color" . blocks-mistakes)
        ("argument(s), got" . functions)
        ("must be" . functions)
        ("Try it like this" . functions)
        ("expects numeric" . functions-numbers)
        ("division by zero" . functions-numbers)
        ("" . mistakes))) ; every other one
    (define (error-page message)
      (let loop ((rest error-pages)) (if (after message (car (car rest))) (cdr (car rest)) (loop (cdr rest)))))

    ;; The message itself, without the name of the function inside the interpreter that it comes from.
    (define (error-details message)
      (let ((start (and (after message "summa_scheme_") (after message " - "))))
        (if start (string-copy message start) message)))))
