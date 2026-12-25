;;; (quietbook room-music) — a keyboard with no wrong notes, drums, a looper, spoken letters, and No-Screen Music.
(define-library (quietbook room-music)
  (export room-music-init room-music-update! room-music-draw room-music-state-summary room-music-set-no-screen!
          room-music-sounds music-key->midi music-key->drum music-letter-phonics)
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

    ;; What to say for each letter: its name, then its sound, or a word where the sound alone would be misread.
    (define music-letter-phonics
      '((#\a . "A, as in apple") (#\b . "B, buh") (#\c . "C, kuh") (#\d . "D, duh") (#\e . "E, as in egg")
        (#\f . "F, fuh") (#\g . "G, guh") (#\h . "H, huh") (#\i . "I, as in igloo") (#\j . "J, juh") (#\k . "K, kuh")
        (#\l . "L, luh") (#\m . "M, muh") (#\n . "N, nuh") (#\o . "O, as in octopus") (#\p . "P, puh")
        (#\q . "Q, kwuh") (#\r . "R, ruh") (#\s . "S, suh") (#\t . "T, tuh") (#\u . "U, as in umbrella")
        (#\v . "V, vuh") (#\w . "W, wuh") (#\x . "X, as in box") (#\y . "Y, yuh") (#\z . "Z, zuh")))

    (define playable-keys (map car (append key-drums key-notes)))
    (define letter-keys (map car music-letter-phonics))

    ;;; State

    ;; A loop of 4 bars of 2/4, where each step is an eighth note.
    (define steps 16)
    (define max-events 128)
    (define bloom-seconds 1.6)

    ;; `position` is the playhead in steps, from 0 up to 16. `last-step` is the last step it entered.
    ;; `events` is a list of (step key . instrument). The instrument is #f for a drum.
    ;; `waiting` holds events rounded up to the next step. They were just heard, so they skip that step once.
    ;; `sounds` is what the last update started. `blooms` is a list of (key . age in seconds).
    (define-record-type <music>
      (make-music mode instrument recording? bpm position last-step events waiting sounds blooms letter)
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
      (letter letter set-letter!)) ; the character on show in letters mode, or #f

    (define (room-music-init) (make-music 'play "marimba" #f 100 0.0 0 '() '() '() '() #f))

    (define (event-count state) (+ (length (events state)) (length (waiting state))))
    (define (no-screen? state) (eq? (mode state) 'no-screen))

    (define (room-music-state-summary state)
      `((mode . ,(mode state))
        (instrument . ,(instrument state))
        (loop-recording? . ,(recording? state))
        (loop-event-count . ,(event-count state))
        (beat . ,(last-step state))
        (bpm . ,(bpm state))
        (no-screen? . ,(no-screen? state))))

    (define (change-mode! state new-mode)
      (set-mode! state new-mode)
      (set-letter! state #f)
      (set-blooms! state '()))

    (define (room-music-set-no-screen! state enabled?)
      (cond (enabled? (change-mode! state 'no-screen))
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

    (define (say-letter! state key sticky)
      (let ((cue (cdr (assv key music-letter-phonics))))
        (set-letter! state (sticky-input-apply-shift sticky (if (odd? (km/mods)) (char-upcase key) key)))
        (qb/speak! cue)
        (add-sound! state (list 'speech cue))))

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

    ;; Call after sticky-input-update!. Tests can pass a list of the key codes pressed this frame.
    (define (room-music-update! state dt sticky . keys)
      (define (pressed? code) (if (pair? keys) (and (memv code (car keys)) #t) (km/key-pressed? code)))
      (set-sounds! state '())
      (set-blooms! state (age-blooms (blooms state) (max 0 dt)))
      (advance! state dt)
      (when (pressed? key-tab) (change-mode! state (next-in '(play letters no-screen) (mode state))))
      (when (pressed? 32) (set-recording! state (not (recording? state))))
      (when (pressed? 91) (set-bpm! state (max 60 (- (bpm state) 10))))  ; [
      (when (pressed? 93) (set-bpm! state (min 140 (+ (bpm state) 10)))) ; ]
      (if (eq? (mode state) 'letters)
          (let ((letters (pressed-in letter-keys pressed?)))
            ;; Speech cuts off the speech before it, so only one letter in a frame can be heard.
            (when (pair? letters) (say-letter! state (car letters) sticky))
            (for-each (lambda (key) (press-key! state key)) (pressed-in (map car key-drums) pressed?)))
          (for-each (lambda (key) (press-key! state key))
                    (pressed-in (append (map car key-notes) (map car key-drums)) pressed?)))
      ;; After the notes, so that they keep the instrument that was on show when they were pressed.
      (when (pressed? key-f2) (set-instrument! state (next-in '("marimba" "bell" "synth") (instrument state))))
      (when (pressed? key-backspace)
        (set-events! state '())
        (set-waiting! state '())))

    ;;; Drawing

    (define (faded color alpha)
      (list (car color) (cadr color) (caddr color) (exact (round (max 0 (min 255 alpha))))))

    (define (draw-centered text y scale color)
      (apply km/text text (/ (- (km/width) (* scale (- (* 6 (string-length text)) 1))) 2) y scale color))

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

    (define (draw-letter state)
      (let* ((ch (letter state))
             (scale (/ (- (grid-top) 48) 13)))
        (if ch
            (begin
              (draw-centered (string ch) (+ 48 (* 2 scale)) scale (qb-key->color ch))
              (draw-centered (cdr (assv (char-downcase ch) music-letter-phonics)) (+ 48 (* 10.5 scale)) 4
                             (qb-palette-color 'muted-ink)))
            (draw-centered "Press a letter" (+ 48 (* 6 scale)) 4 (qb-palette-color 'muted-ink)))))

    (define (room-music-draw state)
      (if (no-screen? state)
          (km/clear 10 10 12 255)
          (let ((paper (qb-palette-color 'canvas-bg))
                (letters? (eq? (mode state) 'letters)))
            (apply km/clear paper)
            (if letters? (draw-letter state) (for-each draw-bloom (reverse (blooms state))))
            (draw-grid state)
            (qb-draw-room-header "Music" (if letters? "Letters" "Play") "Tab: mode  F2: sound  Space: record")
            (qb-draw-pill (- (km/width) 136) 60 120 28 (instrument state) (qb-palette-color 'accent-sage) paper)
            (if (recording? state)
                (qb-draw-pill (- (km/width) 272) 60 120 28 "recording" (qb-palette-color 'accent-terracotta) paper)
                (qb-draw-pill (- (km/width) 272) 60 120 28 "playing" (qb-palette-color 'accent-teal) paper)))))))
