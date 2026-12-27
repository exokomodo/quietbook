;;; (quietbook room-music) — a keyboard with no wrong notes, drums, a looper, and No-Screen Music.
(define-library (quietbook room-music)
  (export room-music-init room-music-update! room-music-draw room-music-state-summary room-music-tips room-music-set-no-screen!
          room-music-message-strength room-music-sounds room-music-targets room-music-picker-targets
          room-music-close-picker! room-music-record-label music-key->midi music-key->drum)
  (import (scheme base) (scheme char) (scheme cxr)
          (quietbook komodo) (quietbook host) (quietbook theme) (quietbook input)
          (quietbook instrument-pictures) (quietbook tooltip))
  (begin
    ;;; The keyboard

    ;; Each row climbs the C major pentatonic scale, in which any notes sound good together.
    (define rows
      '(("qwertyuiop" 67 69 72 74 76 79 81 84 86 88)
        ("asdfghjkl" 64 67 69 72 74 76 79 81 84)
        ("zxcvbnm" 60 62 64 67 69 72 74)))
    (define key-notes (apply append (map (lambda (row) (map cons (string->list (car row)) (cdr row))) rows)))
    (define key-drums (map cons (string->list "1234567890") (qb/drums)))

    ;; `key` is a character or a key code. These return #f for any other key.
    (define (lookup key table)
      (let ((ch (cond ((char? key) (char-downcase key))
                      ((and (exact-integer? key) (< 31 key 127)) (char-downcase (integer->char key)))
                      (else #f))))
        (let ((entry (assv ch table))) (and entry (cdr entry)))))
    (define (music-key->midi key) (lookup key key-notes))
    (define (music-key->drum key) (lookup key key-drums))

    ;; Every note that the keys play, once.
    (define key-midis
      (let loop ((notes (map cdr key-notes)) (seen '()))
        (cond ((null? notes) (reverse seen))
              ((memv (car notes) seen) (loop (cdr notes) seen))
              (else (loop (cdr notes) (cons (car notes) seen))))))

    (define playable-keys (map car (append key-notes key-drums)))

    ;;; State

    ;; A loop of 4 bars of 2/4, where each step is an eighth note.
    (define steps 16)
    (define max-events 128)
    (define bloom-seconds 1.6)

    ;; `position` is the playhead in steps, from 0 up to 16. `last-step` is the last step it entered.
    ;; `events` is a list of (step key . instrument). The instrument is #f for a drum.
    ;; `waiting` holds events rounded up to the next step. They were just heard, so they skip that step once.
    ;; `sounds` is what the last update started. `blooms` is a list of (key . age in seconds).
    ;; `message-age` is how many seconds ago the No-Screen message was last called up.
    ;; `picked` is the instrument that the picker points at, or #f while it is closed.
    ;; `unmade` holds the notes of the instrument that are still to be made ahead of time.
    (define-record-type <music>
      (make-music mode instrument recording? bpm position last-step events waiting sounds blooms message-age
                  picked unmade)
      music?
      (mode mode set-mode!)
      (instrument instrument set-instrument!)
      (recording? recording? set-recording!)
      (bpm bpm set-bpm!)
      (position position set-position!)
      (last-step last-step set-last-step!)
      (events events set-events!)
      (waiting waiting set-waiting!)
      (sounds room-music-sounds set-sounds!)
      (blooms blooms set-blooms!)
      (message-age message-age set-message-age!)
      (picked picked set-picked!)
      (unmade unmade set-unmade!))

    (define (room-music-init) (make-music 'play "marimba" #f 100 0.0 0 '() '() '() '() 0 #f key-midis))

    (define message-seconds 4)
    (define fade-seconds 1)

    ;; How clearly the No-Screen message shows, from 1 down to 0.
    (define (room-music-message-strength state)
      (if (no-screen? state)
          (max 0 (min 1 (- 1 (/ (- (message-age state) message-seconds) fade-seconds))))
          0))

    (define (event-count state) (+ (length (events state)) (length (waiting state))))
    (define (no-screen? state) (eq? (mode state) 'no-screen))

    (define (room-music-state-summary state)
      `((mode . ,(mode state))
        (instrument . ,(instrument state))
        (loop-recording? . ,(recording? state))
        (loop-event-count . ,(event-count state))
        (beat . ,(last-step state))
        (bpm . ,(bpm state))
        (picker . ,(picked state))
        (no-screen? . ,(no-screen? state))
        (resting . ,(let ((strength (room-music-message-strength state)))
                      (cond ((not (no-screen? state)) #f)
                            ((= strength 1) 'message)
                            ((> strength 0) 'fading)
                            (else 'moon))))))

    (define (change-mode! state new-mode)
      (set-mode! state new-mode)
      (set-picked! state #f)
      (set-blooms! state '()))

    ;; Turning it on when it is already on shows the message again.
    (define (room-music-set-no-screen! state enabled?)
      (cond (enabled? (change-mode! state 'no-screen) (set-message-age! state 0))
            ((no-screen? state) (change-mode! state 'play))))

    ;;; Sound

    (define (add-sound! state sound) (set-sounds! state (append (room-music-sounds state) (list sound))))

    (define note-seconds 0.5)
    (define (play-note! state voice midi)
      (qb/sfx-note! voice midi note-seconds 0.5)
      (add-sound! state (list 'note voice midi)))

    ;; Makes one note of the instrument ahead of time. One in each frame is quick enough to go unnoticed.
    (define (make-next-note! state)
      (unless (null? (unmade state))
        (qb/sfx-prepare! (instrument state) (car (unmade state)) note-seconds)
        (set-unmade! state (cdr (unmade state)))))

    ;; Plays a key and starts its bloom. `voice` is the instrument, or #f for a drum.
    (define (play! state key voice)
      (if voice
          (let ((midi (music-key->midi key)))
            (play-note! state voice midi))
          (let ((drum (music-key->drum key)))
            (qb/sfx-drum! drum 0.5)
            (add-sound! state (list 'drum drum))))
      (set-blooms! state (cons (cons key 0.0) (blooms state))))

    (define (record! state key voice)
      (let* ((nearest (exact (floor (+ (position state) 0.5))))
             (event (cons (modulo nearest steps) (cons key voice))))
        (unless (or (>= (event-count state) max-events)
                    (member event (events state))
                    (member event (waiting state)))
          (if (> nearest (last-step state))
              (set-waiting! state (cons event (waiting state)))
              (set-events! state (cons event (events state)))))))

    (define (press-key! state key)
      (let ((voice (and (music-key->midi key) (instrument state))))
        (play! state key voice)
        (when (recording? state) (record! state key voice))))

    ;;; Top-right controls

    (define pill-y 60)
    (define pill-h 28)
    (define pill-gap 12)
    (define pill-margin 16)
    (define instrument-w 120)
    (define record-w 376)
    (define bpm-w 192)
    (define bpm-btn-w 28)
    (define clear-w 84)

    (define (instrument-x) (- (km/width) pill-margin instrument-w))
    (define (record-x) (- (instrument-x) pill-gap record-w))
    (define (bpm-x) (- (record-x) pill-gap bpm-w))
    (define (clear-x) (- (bpm-x) pill-gap clear-w))

    ;; Clickable top-right targets as (x y width height action), shared with room-music-draw.
    (define (room-music-targets)
      (let ((bx (bpm-x)))
        (list (list (instrument-x) pill-y instrument-w pill-h 'instrument)
              (list (record-x) pill-y record-w pill-h 'record)
              (list bx pill-y bpm-btn-w pill-h 'bpm-down)
              (list (+ bx (- bpm-w bpm-btn-w)) pill-y bpm-btn-w pill-h 'bpm-up)
              (list (clear-x) pill-y clear-w pill-h 'clear))))

    (define (target-at targets x y)
      (cond ((null? targets) #f)
            ((let ((t (car targets)))
               (and (<= (car t) x) (< x (+ (car t) (list-ref t 2)))
                    (<= (cadr t) y) (< y (+ (cadr t) (list-ref t 3)))))
             (car targets))
            (else (target-at (cdr targets) x y))))

    (define (toggle-recording! state)
      (set-recording! state (not (recording? state))))

    ;; What is happening now, and what a click will do.
    (define (room-music-record-label state)
      (if (recording? state) "Recording. Click to stop" "Not recording. Click to start"))

    (define slowest 60)
    (define fastest 140)
    (define (adjust-bpm! state delta)
      (set-bpm! state (max slowest (min fastest (+ (bpm state) delta)))))

    (define (clear-loop! state)
      (set-events! state '())
      (set-waiting! state '()))

    (define (mouse-click)
      (and (km/mouse-pressed? 0) (cons (km/mouse-x) (km/mouse-y))))

    ;;; The instrument picker

    (define groups (qb/instruments)) ; a list of (title instrument ...)
    (define picker-columns (apply max (map (lambda (group) (length (cdr group))) groups)))
    (define picker-label-h 22)

    (define (picker-row-height) (/ (- (grid-top) 56) (length groups)))

    ;; Clickable instruments as (x y width height name), a row for each group. Shared with draw-picker.
    (define (picker-rows)
      (let* ((row-h (picker-row-height))
             (tile-w (min 200 (/ (- (km/width) 32) picker-columns)))
             (left (/ (- (km/width) (* tile-w picker-columns)) 2)))
        (let next-row ((rest groups) (y (+ 52 picker-label-h)))
          (if (null? rest)
              '()
              (cons (let next-tile ((names (cdar rest)) (x left))
                      (if (null? names)
                          '()
                          (cons (list x y (- tile-w 8) (- row-h picker-label-h 4) (car names))
                                (next-tile (cdr names) (+ x tile-w)))))
                    (next-row (cdr rest) (+ y row-h)))))))

    (define (room-music-picker-targets state)
      (if (picked state) (apply append (picker-rows)) '()))

    ;; Returns whether it was open.
    (define (room-music-close-picker! state)
      (let ((open? (picked state)))
        (set-picked! state #f)
        (and open? #t)))

    ;; Where the picker points, as (row . column).
    (define (picked-place state)
      (let next-row ((rest groups) (row 0))
        (let ((found (member (picked state) (cdar rest))))
          (if found
              (cons row (- (length (cdar rest)) (length found)))
              (next-row (cdr rest) (+ row 1))))))

    ;; Left and Right go on into the next group. Up and Down stay in the column if the group has one there.
    (define (move-picked! state across down)
      (let* ((place (picked-place state)) (row (car place)) (column (+ (cdr place) across)) (to (+ row down)))
        (define (point-at! row column)
          (when (< -1 row (length groups))
            (let ((names (cdr (list-ref groups row))))
              (set-picked! state (list-ref names (max 0 (min column (- (length names) 1))))))))
        (cond ((< column 0) (point-at! (- row 1) picker-columns))
              ((and (= down 0) (>= column (length (cdr (list-ref groups row))))) (point-at! (+ row 1) 0))
              (else (point-at! to column)))))

    ;; The sample is not a key, so it has no bloom and the looper does not record it.
    (define (choose-instrument! state name)
      (set-instrument! state name)
      (set-unmade! state key-midis)
      (set-picked! state #f)
      (play-note! state name 72))

    (define (use-picker! state pressed? click)
      (let ((target (and click (target-at (room-music-picker-targets state) (car click) (cdr click)))))
        (when (pressed? key-left) (move-picked! state -1 0))
        (when (pressed? key-right) (move-picked! state 1 0))
        (when (pressed? key-up) (move-picked! state 0 -1))
        (when (pressed? key-down) (move-picked! state 0 1))
        (cond (target (choose-instrument! state (list-ref target 4)))
              ((pressed? key-enter) (choose-instrument! state (picked state)))
              ((or (pressed? key-escape) (pressed? key-f2)) (room-music-close-picker! state)))))

    ;;; The looper

    (define (enter-step! state step)
      (for-each (lambda (event) (when (= (car event) step) (play! state (cadr event) (cddr event))))
                (reverse (events state)))
      (set-events! state (append (waiting state) (events state)))
      (set-waiting! state '())
      (set-last-step! state step))

    ;; Enters each step that the playhead crosses, exactly once. A very long frame crosses each step at most once.
    (define (advance! state dt)
      (let ((end (+ (position state) (min steps (* (max 0 dt) (/ (bpm state) 30.0))))))
        (let loop ((next (+ (last-step state) 1)))
          (when (<= next end)
            (enter-step! state (modulo next steps))
            (loop (+ next 1))))
        (set-position! state (if (>= end steps) (- end steps) end))))

    ;;; One frame

    (define (age-blooms aged dt)
      (cond ((null? aged) '())
            ((< (+ (cdar aged) dt) bloom-seconds)
             (cons (cons (caar aged) (+ (cdar aged) dt)) (age-blooms (cdr aged) dt)))
            (else (age-blooms (cdr aged) dt))))

    (define (pressed-in keys pressed?)
      (cond ((null? keys) '())
            ((pressed? (char->integer (car keys))) (cons (car keys) (pressed-in (cdr keys) pressed?)))
            (else (pressed-in (cdr keys) pressed?))))

    (define (silent-key? pressed?)
      (let loop ((code 0))
        (and (< code 256)
             (or (and (pressed? code) (not (memv (integer->char code) playable-keys)))
                 (loop (+ code 1))))))

    ;; Call after sticky-input-update!. Tests can pass a list of the key codes pressed this frame,
    ;; and optionally a mouse click as (x . y) or #f.
    (define (room-music-update! state dt sticky . input)
      (define pressed?
        (if (pair? input)
            (lambda (code) (and (memv code (car input)) #t))
            km/key-pressed?))
      (define click
        (cond ((null? input) (mouse-click))
              ((pair? (cdr input)) (cadr input))
              (else #f)))
      (set-sounds! state '())
      (set-blooms! state (age-blooms (blooms state) (max 0 dt)))
      (advance! state dt)
      (when (no-screen? state)
        (set-message-age! state (if (or click (silent-key? pressed?)) 0 (+ (message-age state) (max 0 dt)))))
      (make-next-note! state)
      (if (picked state)
          (use-picker! state pressed? click)
          (use-keys! state pressed? click)))

    (define (use-keys! state pressed? click)
      (let* ((target (and click
                          (not (no-screen? state))
                          (target-at (room-music-targets) (car click) (cdr click))))
             (action (and target (list-ref target 4))))
        (when (or (pressed? 32) (eq? action 'record)) (toggle-recording! state))
        (when (or (pressed? 91) (eq? action 'bpm-down)) (adjust-bpm! state -10)) ; [
        (when (or (pressed? 93) (eq? action 'bpm-up)) (adjust-bpm! state 10))    ; ]
        (for-each (lambda (key) (press-key! state key))
                  (pressed-in playable-keys pressed?))
        (when (or (pressed? key-backspace) (eq? action 'clear)) (clear-loop! state))
        ;; There is nothing to see in the dark.
        (when (and (or (pressed? key-f2) (eq? action 'instrument)) (not (no-screen? state)))
          (set-picked! state (instrument state)))))

    ;;; Tips

    (define (control-tip state target)
      (let ((rect (list (car target) (cadr target) (caddr target) (cadddr target))))
        (case (list-ref target 4)
          ((instrument) (make-tip rect "Instrument" "Choose what plays your notes." "F2"))
          ((record)
           (make-tip rect "Record"
                     (if (recording? state)
                         "Stop saving what you play. Your loop keeps playing."
                         "Save what you play. It plays again and again.")
                     "Space"))
          ((bpm-down)
           (make-tip rect "Slower" (if (= (bpm state) slowest) "This is as slow as it goes." "Make your loop slower.") "["))
          ((bpm-up)
           (make-tip rect "Faster" (if (= (bpm state) fastest) "This is as fast as it goes." "Make your loop faster.") "]"))
          (else (make-tip rect "Clear" "Erase your loop and start again." "Backspace")))))

    ;; The open picker covers the keys and the controls.
    (define (room-music-tips state)
      (let* ((w (km/width))
             (notes-y (key-y (/ (+ drums-place top-letters-place) 2)))
             (grid (list (make-tip (list 0 (grid-top) w (- (grid-floor) (grid-top))) "Beats"
                                   "Orange bars play notes. Teal bars play only drums. Pale bars are empty." #f)
                         (make-tip (list 0 (grid-floor) w (- (km/height) (grid-floor))) "Dot"
                                   "The dot moves along to show which beat is playing." #f))))
        (if (picked state)
            (append grid
                    (map (lambda (tile)
                           (let ((name (list-ref tile 4)))
                             (make-tip (list (car tile) (cadr tile) (caddr tile) (cadddr tile)) name
                                       "Click to hear it and play it."
                                       (and (string=? name (picked state)) "Enter"))))
                         (room-music-picker-targets state)))
            (append (list (make-tip (list 0 notes-y w (- (grid-top) notes-y)) "Notes" "Press a letter to play a note." "A to Z")
                          (make-tip (list 0 48 w (- notes-y 48)) "Drums" "Press a number to hit a drum." "1 to 0"))
                    grid
                    (list (make-tip (list (bpm-x) pill-y bpm-w pill-h) "Speed" "A bigger number is a faster loop." #f))
                    (map (lambda (target) (control-tip state target)) (room-music-targets))))))

    ;;; Drawing

    (define (faded color alpha)
      (list (car color) (cadr color) (caddr color) (exact (round (max 0 (min 255 alpha))))))

    (define drums-place 0.14)
    (define top-letters-place 0.38)
    (define (key-y place) (+ 48 (* place (- (grid-top) 48))))

    ;; Where a key's bloom goes, as fractions of the play area: laid out like the keyboard. Returns (x . y).
    (define key-places
      (let ((place-row
             (lambda (keys y indent)
               (let loop ((keys (string->list keys)) (x indent))
                 (if (null? keys) '() (cons (cons (car keys) (cons x y)) (loop (cdr keys) (+ x 0.09))))))))
        (append (place-row "1234567890" drums-place 0.08)
                (place-row "qwertyuiop" top-letters-place 0.1)
                (place-row "asdfghjkl" 0.62 0.13)
                (place-row "zxcvbnm" 0.86 0.17))))

    (define grid-height 120)
    (define (grid-top) (- (km/height) grid-height))
    (define (grid-floor) (- (km/height) 34)) ; the bars stand on it, and the dot runs below it

    ;; A soft circle, with a ribbon running down to the beat grid. Both swell in quickly and fade slowly.
    (define (draw-bloom bloom)
      (let* ((place (cdr (assv (car bloom) key-places)))
             (x (* (car place) (km/width)))
             (y (key-y (cdr place)))
             (age (/ (cdr bloom) bloom-seconds))
             (strength (if (< age 0.1) (* age 10) (/ (- 1 age) 0.9)))
             (color (qb-key->color (car bloom))))
        (apply km/rect (- x 3) y 6 (- (grid-top) y) (faded color (* 70 strength)))
        (apply km/circle x y (+ 26 (* 44 age)) (faded color (* 90 strength)))
        (apply km/circle x y (+ 16 (* 20 age)) (faded color (* 170 strength)))))

    ;; One bar for each step: linen when empty, terracotta with notes, teal with only drums. Fuller steps are taller.
    (define (draw-grid state)
      (let* ((cell (/ (- (km/width) 64) steps))
             (floor-y (grid-floor))
             (all (append (waiting state) (events state))))
        (let loop ((step 0))
          (when (< step steps)
            (let count ((rest all) (n 0) (notes? #f))
              (cond ((null? rest)
                     (let ((h (min 70 (+ 16 (* 9 n))))
                           (color (cond (notes? 'accent-terracotta) ((> n 0) 'accent-teal) (else 'panel-border))))
                       (apply km/rect (+ 32 (* step cell) 4) (- floor-y h) (- cell 8) h (qb-palette-color color))))
                    ((= (caar rest) step) (count (cdr rest) (+ n 1) (or notes? (and (cddar rest) #t))))
                    (else (count (cdr rest) n notes?))))
            ;; A longer line under the first step of each bar.
            (when (= (modulo step 4) 0)
              (apply km/rect (+ 32 (* step cell)) (+ floor-y 4) (- (* 4 cell) 8) 2 (qb-palette-color 'panel-border)))
            (loop (+ step 1))))
        (apply km/circle (+ 32 (* (position state) cell)) (+ floor-y 16) 6 (qb-palette-color 'accent-teal))))

    (define (draw-controls state paper)
      (let ((ink (qb-palette-color 'ink)))
        (qb-draw-pill (bpm-x) pill-y bpm-w pill-h
                      (string-append "Speed " (number->string (bpm state)))
                      (qb-palette-color 'panel-bg) ink)
        (for-each
         (lambda (t)
           (let ((x (car t)) (y (cadr t)) (w (list-ref t 2)) (h (list-ref t 3)) (action (list-ref t 4)))
             (case action
               ((instrument)
                (qb-draw-pill x y w h (instrument state) (qb-palette-color 'accent-sage) paper))
               ((record)
                (qb-draw-pill x y w h (room-music-record-label state)
                              (qb-palette-color (if (recording? state) 'accent-terracotta 'accent-teal)) paper))
               ((bpm-down)
                (qb-draw-pill x y w h "-" (qb-palette-color 'panel-border) ink))
               ((bpm-up)
                (qb-draw-pill x y w h "+" (qb-palette-color 'panel-border) ink))
               ((clear)
                (qb-draw-pill x y w h "Clear" (qb-palette-color 'muted-ink) paper)))))
         (room-music-targets))))

    (define (draw-picker state)
      (let ((ink (qb-palette-color 'ink)) (top 48))
        (apply km/rect 0 top (km/width) (- (grid-top) top) (qb-palette-color 'canvas-bg))
        (for-each
         (lambda (group tiles)
           (let ((x (car (car tiles))) (y (cadr (car tiles))))
             (apply km/text (car group) x (- y 17) 2 (qb-palette-color 'muted-ink))
             (for-each
              (lambda (tile)
                (let* ((x (car tile)) (y (cadr tile)) (w (list-ref tile 2)) (h (list-ref tile 3)) (name (list-ref tile 4))
                       (picked? (string=? name (picked state)))
                       (scale (min 2 (/ (- w 8) (* 6 (string-length name))) (/ h 28)))
                       (size (min (- w 12) (- h (* 8 scale) 14))))
                  (apply km/rect x y w h (qb-palette-color (if (string=? name (instrument state)) 'panel-border 'panel-bg)))
                  (draw-instrument-picture name (+ x (/ (- w size) 2)) (+ y 5) size)
                  (qb-draw-centered name (+ x (/ w 2)) (- (+ y h) (* 7 scale) 7) scale ink)
                  (when picked? (apply km/rect-lines x y w h 4 (qb-palette-color 'accent-teal)))))
              tiles)))
         groups (picker-rows))))

    (define dark '(10 10 12 255))
    (define moonlight '(196 190 168))

    ;; A crescent: a disc with a dark disc over part of it.
    (define (draw-moon x y r alpha)
      (apply km/circle x y r (faded moonlight alpha))
      (apply km/circle (+ x (* 0.45 r)) (- y (* 0.25 r)) (* 0.85 r) dark))

    ;; The small moon comes up as the message fades, so the screen is never completely black.
    (define (draw-resting state)
      (let* ((strength (room-music-message-strength state))
             (middle (/ (km/width) 2))
             (y (/ (km/height) 2))
             (line (lambda (text dy scale alpha)
                     (qb-draw-centered text middle (+ y dy)
                                       (min scale (/ (* 0.9 (km/width)) (* 6 (string-length text))))
                                       (faded moonlight (* alpha strength))))))
        (apply km/clear dark)
        (when (< strength 1) (draw-moon (- (km/width) 36) 36 12 (* 80 (- 1 strength))))
        (when (> strength 0)
          (draw-moon middle (- y 90) 32 (* 200 strength))
          (line "Screen resting" -24 4 220)
          (line "The keys still play music" 32 2 180)
          (line "Parents: press F10 to turn the screen back on" 68 2 130))))

    (define (room-music-draw state)
      (if (no-screen? state)
          (draw-resting state)
          (let ((paper (qb-palette-color 'canvas-bg)))
            (apply km/clear paper)
            (for-each draw-bloom (reverse (blooms state)))
            (draw-grid state)
            (cond ((picked state)
                   (draw-picker state)
                   (qb-draw-room-header "Music" "Instruments" "Arrows: look  Enter: choose  Esc: close"))
                  (else
                   (qb-draw-room-header "Music" "Play" "F2: instruments  Space: record  Esc: rooms")
                   (draw-controls state paper))))))))
