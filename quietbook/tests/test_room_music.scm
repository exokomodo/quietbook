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

(check "phonics cover the alphabet" (map car music-letter-phonics) letters)
(check "phonics start with the letter's name"
       (for-all? (lambda (entry) (and (char=? (string-ref (cdr entry) 0) (char-upcase (car entry)))
                                      (> (string-length (cdr entry)) 3)))
                 music-letter-phonics)
       #t)
(check "phonics" (cdr (assv #\b music-letter-phonics)) "B, buh")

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
         (no-screen? . #f)))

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
(define (tab!) (press! m 0 key-tab) (get m 'mode))
(check "Tab to letters" (tab!) 'letters)
(press! m 0 #\b)
(check "letters speak" (room-music-sounds m) '((speech "B, buh")))
(press! m 0 #\a #\3)
(check "drums still play" (room-music-sounds m) '((speech "A, as in apple") (drum "hihat")))
(check "Tab to No-Screen" (list (tab!) (get m 'no-screen?)) '(no-screen #t))
(press! m 0 #\space #\z)
(check "No-Screen still plays and records" (list (room-music-sounds m) (get m 'loop-event-count))
       '(((note "marimba" 60)) 1))
(check "Tab to play" (tab!) 'play)
(room-music-set-no-screen! m #t)
(check "straight to No-Screen" (get m 'mode) 'no-screen)
(room-music-set-no-screen! m #f)
(check "back to play" (get m 'mode) 'play)
(tab!)
(room-music-set-no-screen! m #f)
(check "turning it off when it is off changes nothing" (get m 'mode) 'letters)

;;; Drawing must run without errors in a real frame, as must reading the real keyboard.

(define (km-update dt) (room-music-update! m dt sticky))

(define (km-draw)
  (press! m 0.2 #\b)
  (room-music-draw m)
  (room-music-set-no-screen! m #t)
  (room-music-draw m)
  (room-music-set-no-screen! m #f)
  (press! m 0 #\q #\5)
  (press! m 0.2)
  (room-music-draw m))
