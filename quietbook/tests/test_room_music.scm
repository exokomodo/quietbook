;;; Tests for (quietbook room-music).
(import (scheme base)
        (scheme char)
        (scheme write)
        (quietbook input)
        (quietbook room-music))

(define (check name got want)
  (unless (equal? got want)
    (let ((out (open-output-string)))
      (write got out)
      (display ", not " out)
      (write want out)
      (error (string-append name ": got " (get-output-string out))))))

(define (for-all? ok? items) (or (null? items) (and (ok? (car items)) (for-all? ok? (cdr items)))))

(define bottom (string->list "zxcvbnm"))
(define home (string->list "asdfghjkl"))
(define top (string->list "qwertyuiop"))
(define letters (string->list "abcdefghijklmnopqrstuvwxyz"))

;;; Keyboard

(define (pentatonic? midi) (and (exact-integer? midi) (<= 48 midi 88) (memv (modulo midi 12) '(0 2 4 7 9)) #t))
(check "every letter is in the scale" (for-all? pentatonic? (map music-key->midi letters)) #t)
(check "bottom row" (map music-key->midi bottom) '(60 62 64 67 69 72 74))
(for-each (lambda (row) (check "rows rise" (apply < (map music-key->midi row)) #t)) (list bottom home top))
(check "each row starts higher" (apply < (map music-key->midi '(#\z #\a #\q))) #t)
(check "upper case and key codes" (map music-key->midi '(#\Z 122 #\1 200 -1)) '(60 60 #f #f #f))
(check "drums" (map music-key->drum (string->list "123456z")) '("kick" "snare" "hihat" "bongo" "chime" #f #f))

;;; Driving the room: `keys` are pressed in a frame of length dt.

(define sticky (make-sticky-input))
(define (press! state dt . keys)
  (room-music-update! state dt sticky (map (lambda (key) (if (char? key) (char->integer key) key)) keys)))
(define (get state key) (cdr (assq key (room-music-state-summary state))))
(define (step-seconds bpm) (/ 30.0 bpm)) ; an eighth note

;; Runs `frames` frames of dt and returns (step . sounds) for each frame that made a sound.
(define (run! state frames dt)
  (let loop ((n frames) (heard '()))
    (if (= n 0)
        (reverse heard)
        (begin
          (press! state dt)
          (loop (- n 1)
                (if (null? (room-music-sounds state))
                    heard
                    (cons (cons (get state 'beat) (room-music-sounds state)) heard)))))))

(define s (room-music-init))
(check "first summary" (room-music-state-summary s)
       '((mode . play) (instrument . "marimba") (loop-recording? . #f) (loop-event-count . 0) (beat . 0) (bpm . 100)
         (no-screen? . #f) (resting . #f)))

;;; Instruments and sounds

(define cycled
  (map (lambda (n) (press! s 0 key-f2) (get s 'instrument)) '(1 2 3)))
(check "F2" cycled '("bell" "synth" "marimba"))
(press! s 0 #\z #\1)
(check "sounds" (room-music-sounds s) '((note "marimba" 60) (drum "kick")))
(check "only recorded while recording" (get s 'loop-event-count) 0)
(press! s 0)
(check "sounds last one frame" (room-music-sounds s) '())

;;; Looper

(define dt (/ (step-seconds 100) 10)) ; ten frames to a step, 160 to the loop

(press! s 0 #\space)
(check "recording" (get s 'loop-recording?) #t)
(press! s 0 #\z)
(run! s 22 dt) ; 2.2 steps: rounds down to 2
(press! s 0 #\1)
(run! s 5 dt)  ; 2.7 steps: rounds up to 3
(press! s 0 #\a key-f2)
(check "stored" (get s 'loop-event-count) 3)
(check "a key rounded up does not sound twice" (run! s 10 dt) '())
(press! s 0 #\space)
(check "playing" (get s 'loop-recording?) #f)
(run! s 118 dt) ; to 15.5 steps
(check "end of the loop" (get s 'beat) 15)
(define whole-loop
  '((0 (note "marimba" 60)) (2 (drum "kick")) (3 (note "marimba" 64))))
(check "one whole loop, with the instrument it was played on" (run! s 160 dt) whole-loop)
(check "the next one is the same" (run! s 160 dt) whole-loop)

(define (uneven-loop! state)
  (let loop ((n 0) (heard '()))
    (if (= n 160)
        (apply append (reverse heard))
        (loop (+ n 2)
              (cons (append (run! state 1 (* dt 0.13)) (run! state 1 (* dt 1.87))) heard)))))
(check "uneven frames" (uneven-loop! s) whole-loop)
(check "a very long frame plays the loop once" (length (cdar (run! s 1 1000.0))) 3)
(check "time never runs back" (run! s 1 -5.0) '())

(define before (get s 'loop-event-count))
(press! s 0 #\space #\z)
(press! s 0 #\z)
(check "a repeat on the same step is stored once" (<= (- (get s 'loop-event-count) before) 1) #t)

(press! s 0 key-backspace)
(check "Backspace" (get s 'loop-event-count) 0)
(check "nothing left to hear" (run! s 160 dt) '())

(define (record-everything! n)
  (unless (= n 0)
    (apply press! s (step-seconds 100) letters)
    (record-everything! (- n 1))))
(record-everything! 16)
(check "at most 128 events" (get s 'loop-event-count) 128)
(press! s 0 #\z key-backspace)
(check "Backspace wins" (get s 'loop-event-count) 0)

;; Rounding up at the end of the loop lands on step 0.
(let ((wrap (room-music-init)))
  (press! wrap 0 #\space)
  (run! wrap 157 dt)
  (press! wrap 0 #\2)
  (check "wraps silently" (run! wrap 10 dt) '())
  (check "then plays at the start" (run! wrap 160 dt) '((0 (drum "snare")))))

;;; Tempo

(define (repeat! n key) (unless (= n 0) (press! s 0 key) (repeat! (- n 1) key)))
(repeat! 20 #\])
(check "fastest" (get s 'bpm) 140)
(repeat! 20 #\[)
(check "slowest" (get s 'bpm) 60)

;;; Modes

(define m (room-music-init))
(define at-first (room-music-state-summary m))
(press! m 0 key-tab)
(check "Tab does nothing" (room-music-state-summary m) at-first)
(check "no message while the screen is on" (room-music-message-strength m) 0)
(room-music-set-no-screen! m #t)
(check "No-Screen" (list (get m 'mode) (get m 'no-screen?)) '(no-screen #t))
(press! m 0 #\space #\z)
(check "No-Screen still plays and records" (list (room-music-sounds m) (get m 'loop-event-count))
       '(((note "marimba" 60)) 1))
(press! m 0 key-tab)
(check "Tab does not leave No-Screen" (get m 'mode) 'no-screen)
(room-music-set-no-screen! m #f)
(check "back to play" (get m 'mode) 'play)
(room-music-set-no-screen! m #f)
(check "turning it off when it is off changes nothing" (get m 'mode) 'play)

;;; The No-Screen message

(define n (room-music-init))
(define (resting) (list (get n 'resting) (exact (round (* 100 (room-music-message-strength n)))))) ; in percent
(define (rest-until-moon! name)
  (check name (resting) '(message 100))
  (press! n 3.75)
  (check (string-append name ": still there") (resting) '(message 100))
  (press! n 0.75)
  (check (string-append name ": halfway through the fade") (resting) '(fading 50))
  (press! n 0.5)
  (check (string-append name ": only the moon") (resting) '(moon 0)))

(room-music-set-no-screen! n #t)
(rest-until-moon! "turning it on shows the message")
(press! n 1000.0)
(check "the moon stays" (resting) '(moon 0))
(press! n 0 #\z #\q #\1)
(check "keys that play do not bring the message back" (resting) '(moon 0))
(for-each (lambda (key)
            (press! n 0 key)
            (rest-until-moon! "a key that plays nothing"))
          (list key-tab key-f1 key-left #\6 #\. #\space))
(press! n 0 #\z #\6)
(rest-until-moon! "a silent key pressed with one that plays")
(room-music-update! n 0 sticky '() '(10 . 200))
(rest-until-moon! "a click")
(press! n 0 #\6)
(press! n 3.0)
(press! n 0 #\z)
(press! n 1.5)
(check "a note does not hold the message up" (resting) '(fading 50))
(press! n 0 #\6)
(check "a silent key stops the fade" (resting) '(message 100))
(press! n 1000.0)
(room-music-set-no-screen! n #t)
(rest-until-moon! "turning it on again")
(room-music-set-no-screen! n #f)
(check "turning it off" (resting) '(#f 0))

;;; Clickable controls

(define (click-at! state dt point) (room-music-update! state dt sticky '() point))
(define (target-of action)
  (let loop ((targets (room-music-targets)))
    (cond ((null? targets) (error "No target for action" action))
          ((eq? (list-ref (car targets) 4) action) (car targets))
          (else (loop (cdr targets))))))
(define (target-center action)
  (let ((t (target-of action)))
    (cons (+ (car t) (/ (list-ref t 2) 2)) (+ (cadr t) (/ (list-ref t 3) 2)))))
(define (click-pill! state action) (click-at! state 0 (target-center action)))
(define (repeat-click! n state action)
  (unless (= n 0)
    (click-pill! state action)
    (repeat-click! (- n 1) state action)))

(for-each (lambda (action)
            (let ((t (target-of action)))
              (check "pill geometry" (list action (cadr t) (list-ref t 3)) (list action 60 28))))
          '(instrument record bpm-down bpm-up clear))

(define c (room-music-init))
(check "click instrument cycles"
       (map (lambda (_) (click-pill! c 'instrument) (get c 'instrument)) '(1 2 3))
       '("bell" "synth" "marimba"))
(click-pill! c 'record)
(check "click record on" (get c 'loop-recording?) #t)
(click-pill! c 'record)
(check "click record off" (get c 'loop-recording?) #f)
(click-pill! c 'bpm-up)
(check "click bpm +" (get c 'bpm) 110)
(repeat-click! 5 c 'bpm-up)
(check "click bpm + clamps" (get c 'bpm) 140)
(click-pill! c 'bpm-down)
(check "click bpm -" (get c 'bpm) 130)
(repeat-click! 10 c 'bpm-down)
(check "click bpm - clamps" (get c 'bpm) 60)

(define before-miss (room-music-state-summary c))
(let ((down (target-of 'bpm-down)) (up (target-of 'bpm-up)))
  (click-at! c 0 (cons (/ (+ (+ (car down) (list-ref down 2)) (car up)) 2) 74)))
(click-at! c 0 (cons 10 200))
(check "clicks outside pills do nothing" (room-music-state-summary c) before-miss)
(room-music-update! c 0 sticky '())
(room-music-update! c 0 sticky '() #f)
(check "1-arg quiet and 2-arg #f click do nothing" (room-music-state-summary c) before-miss)

(let ((cl (room-music-init)))
  (press! cl 0 #\space)
  (press! cl 0 #\z)
  (run! cl 6 dt) ; 0.6 steps: next press rounds up to step 1 (waiting)
  (press! cl 0 #\1)
  (check "events and waiting before clear" (get cl 'loop-event-count) 2)
  (click-pill! cl 'clear)
  (check "click clear empties loop" (get cl 'loop-event-count) 0)
  (check "nothing left after click clear" (run! cl 160 dt) '()))

(let ((d (room-music-init)))
  (press! d 0 #\space #\z)
  (press! d 0 #\space)
  (room-music-set-no-screen! d #t)
  (define dark-before (room-music-state-summary d))
  (for-each (lambda (action) (click-pill! d action))
            '(instrument record bpm-up bpm-down clear))
  (check "clicks ignored in no-screen mode" (room-music-state-summary d) dark-before))

;;; Drawing must run without errors in a real frame, as must reading the real keyboard.

(define (km-update dt) (room-music-update! m dt sticky))

(define (km-draw)
  (press! m 0.2 #\b)
  (room-music-draw m)
  (press! m 0 #\space)
  (room-music-draw m)
  (room-music-set-no-screen! m #t)
  (room-music-draw m)
  (press! m 4.5)
  (room-music-draw m)
  (press! m 1)
  (room-music-draw m)
  (room-music-set-no-screen! m #f)
  (press! m 0 #\q #\5)
  (press! m 0.2)
  (room-music-draw m))
