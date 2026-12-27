;;; (quietbook room-music) — a keyboard with no wrong notes, drums, a looper, and No-Screen Music.
(define-library (quietbook room-music)
  (export room-music-init room-music-update! room-music-draw room-music-state-summary room-music-set-no-screen!
          room-music-message-strength room-music-sounds room-music-targets music-key->midi music-key->drum)
  (import (scheme base) (scheme char) (scheme cxr)
          (quietbook komodo) (quietbook host) (quietbook theme) (quietbook input))
  (begin
    ;;; The keyboard

    ;; Each row climbs the C major pentatonic scale, in which any notes sound good together.
    (define rows
      '(("qwertyuiop" 67 69 72 74 76 79 81 84 86 88)
        ("asdfghjkl" 64 67 69 72 74 76 79 81 84)
        ("zxcvbnm" 60 62 64 67 69 72 74)))
    (define key-notes (apply append (map (lambda (row) (map cons (string->list (car row)) (cdr row))) rows)))
    (define key-drums (map cons (string->list "12345") '("kick" "snare" "hihat" "bongo" "chime")))

    ;; `key` is a character or a key code. These return #f for any other key.
    (define (lookup key table)
      (let ((ch (cond ((char? key) (char-downcase key))
                      ((and (exact-integer? key) (< 31 key 127)) (char-downcase (integer->char key)))
                      (else #f))))
        (let ((entry (assv ch table))) (and entry (cdr entry)))))
    (define (music-key->midi key) (lookup key key-notes))
    (define (music-key->drum key) (lookup key key-drums))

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
    (define-record-type <music>
      (make-music mode instrument recording? bpm position last-step events waiting sounds blooms message-age)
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
      (message-age message-age set-message-age!))

    (define (room-music-init) (make-music 'play "marimba" #f 100 0.0 0 '() '() '() '() 0))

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
        (no-screen? . ,(no-screen? state))
        (resting . ,(let ((strength (room-music-message-strength state)))
                      (cond ((not (no-screen? state)) #f)
                            ((= strength 1) 'message)
                            ((> strength 0) 'fading)
                            (else 'moon))))))

    (define (change-mode! state new-mode)
      (set-mode! state new-mode)
      (set-blooms! state '()))

    ;; Turning it on when it is already on shows the message again.
    (define (room-music-set-no-screen! state enabled?)
      (cond (enabled? (change-mode! state 'no-screen) (set-message-age! state 0))
            ((no-screen? state) (change-mode! state 'play))))

    ;; The item after `item`, going around.
    (define (next-in cycle item)
      (let ((rest (cdr (member item cycle)))) (if (null? rest) (car cycle) (car rest))))

    ;;; Sound

    (define (add-sound! state sound) (set-sounds! state (append (room-music-sounds state) (list sound))))

    ;; Plays a key and starts its bloom. `voice` is the instrument, or #f for a drum.
    (define (play! state key voice)
      (if voice
          (let ((midi (music-key->midi key)))
            (qb/sfx-note! voice midi 0.5 0.5)
            (add-sound! state (list 'note voice midi)))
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
    (define record-w 120)
    (define bpm-w 168)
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

    (define (cycle-instrument! state)
      (set-instrument! state (next-in '("marimba" "bell" "synth") (instrument state))))

    (define (toggle-recording! state)
      (set-recording! state (not (recording? state))))

    (define (adjust-bpm! state delta)
      (set-bpm! state (max 60 (min 140 (+ (bpm state) delta)))))

    (define (clear-loop! state)
      (set-events! state '())
      (set-waiting! state '()))

    (define (mouse-click)
      (and (km/mouse-pressed? 0) (cons (km/mouse-x) (km/mouse-y))))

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
      (let* ((target (and click
                          (not (no-screen? state))
                          (target-at (room-music-targets) (car click) (cdr click))))
             (action (and target (list-ref target 4))))
        (when (or (pressed? 32) (eq? action 'record)) (toggle-recording! state))
        (when (or (pressed? 91) (eq? action 'bpm-down)) (adjust-bpm! state -10)) ; [
        (when (or (pressed? 93) (eq? action 'bpm-up)) (adjust-bpm! state 10))    ; ]
        (for-each (lambda (key) (press-key! state key))
                  (pressed-in playable-keys pressed?))
        ;; After the notes, so that they keep the instrument that was on show when they were pressed.
        (when (or (pressed? key-f2) (eq? action 'instrument)) (cycle-instrument! state))
        (when (or (pressed? key-backspace) (eq? action 'clear)) (clear-loop! state))))

    ;;; Drawing

    (define (faded color alpha)
      (list (car color) (cadr color) (caddr color) (exact (round (max 0 (min 255 alpha))))))

    ;; Where a key's bloom goes, as fractions of the play area: laid out like the keyboard. Returns (x . y).
    (define key-places
      (let ((place-row
             (lambda (keys y indent)
               (let loop ((keys (string->list keys)) (x indent))
                 (if (null? keys) '() (cons (cons (car keys) (cons x y)) (loop (cdr keys) (+ x 0.09))))))))
        (append (place-row "12345" 0.14 0.08)
                (place-row "qwertyuiop" 0.38 0.1)
                (place-row "asdfghjkl" 0.62 0.13)
                (place-row "zxcvbnm" 0.86 0.17))))

    (define grid-height 120)
    (define (grid-top) (- (km/height) grid-height))

    ;; A soft circle, with a ribbon running down to the beat grid. Both swell in quickly and fade slowly.
    (define (draw-bloom bloom)
      (let* ((place (cdr (assv (car bloom) key-places)))
             (x (* (car place) (km/width)))
             (y (+ 48 (* (cdr place) (- (grid-top) 48))))
             (age (/ (cdr bloom) bloom-seconds))
             (strength (if (< age 0.1) (* age 10) (/ (- 1 age) 0.9)))
             (color (qb-key->color (car bloom))))
        (apply km/rect (- x 3) y 6 (- (grid-top) y) (faded color (* 70 strength)))
        (apply km/circle x y (+ 26 (* 44 age)) (faded color (* 90 strength)))
        (apply km/circle x y (+ 16 (* 20 age)) (faded color (* 170 strength)))))

    ;; One bar for each step: linen when empty, terracotta with notes, teal with only drums. Fuller steps are taller.
    (define (draw-grid state)
      (let* ((cell (/ (- (km/width) 64) steps))
             (floor-y (- (km/height) 34))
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
                      (string-append (number->string (bpm state)) " BPM")
                      (qb-palette-color 'panel-bg) ink)
        (for-each
         (lambda (t)
           (let ((x (car t)) (y (cadr t)) (w (list-ref t 2)) (h (list-ref t 3)) (action (list-ref t 4)))
             (case action
               ((instrument)
                (qb-draw-pill x y w h (instrument state) (qb-palette-color 'accent-sage) paper))
               ((record)
                (if (recording? state)
                    (qb-draw-pill x y w h "recording" (qb-palette-color 'accent-terracotta) paper)
                    (qb-draw-pill x y w h "playing" (qb-palette-color 'accent-teal) paper)))
               ((bpm-down)
                (qb-draw-pill x y w h "-" (qb-palette-color 'panel-border) ink))
               ((bpm-up)
                (qb-draw-pill x y w h "+" (qb-palette-color 'panel-border) ink))
               ((clear)
                (qb-draw-pill x y w h "Clear" (qb-palette-color 'muted-ink) paper)))))
         (room-music-targets))))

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
            (qb-draw-room-header "Music" "Play" "F2: sound  Space: record  Esc: rooms")
            (draw-controls state paper))))))
