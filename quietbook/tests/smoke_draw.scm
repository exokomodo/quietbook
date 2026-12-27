;;; Runs a program with a `draw` in the Code room. Its test runs this twice and compares the pictures.
(import (scheme base) (quietbook host) (quietbook input) (quietbook room-scheme))

(define room (room-scheme-init))
(define sticky (make-sticky-input))
(room-scheme-load-code! room "Confetti"
                        "(define n 0)
(define (draw)
  (set! n (+ n 1))
  (repeat 12
    (lambda ()
      (goto (random-between -200 200) (random-between -200 200))
      (color (random-between 0 255) 120 n)
      (dot n))))")

(define (km-update dt)
  (room-scheme-update! room dt sticky '() '() 0 "")
  (km/set-state! "draws" (cdr (assq 'draws (qb/sandbox-result)))))
(define (km-draw) (room-scheme-draw room))
