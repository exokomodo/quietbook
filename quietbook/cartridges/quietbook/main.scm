;;; QuietBook — boot cartridge. A calm splash screen that proves every library loads.
(import (scheme base)
        (quietbook host)
        (summa color)
        (summa fuzzy)
        (summa expr)
        (summa path)
        (summa pdf)
        (simplogic kernel))

(define (config key) (cdr (assq key (qb/config))))

(define room (config 'initial-room))
(define littles? (config 'littles?))

(define (km-update dt)
  (km/set-state! "room" room)
  (km/set-state! "littles" littles?)
  (km/set-state! "frame" (km/frame))
  (km/set-state! "profile" "explorer"))

;; In the built-in font a character is 5 units wide at scale 1, with 1 more between characters.
(define (draw-centered text y scale r g b)
  (let ((width (* scale (- (* 6 (string-length text)) 1))))
    (km/text text (/ (- (km/width) width) 2) y scale r g b 255)))

(define (km-draw)
  (let ((middle (/ (km/height) 2)))
    (km/clear 246 241 231 255)
    (draw-centered "QuietBook" (- middle 60) 7 45 48 56)
    (draw-centered room (+ middle 24) 3 126 120 108)))
