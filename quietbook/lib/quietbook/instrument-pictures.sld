;;; (quietbook instrument-pictures) — a small drawn picture of each instrument, for the picker in Music.
(define-library (quietbook instrument-pictures)
  (export instrument-picture draw-instrument-picture)
  (import (scheme base) (quietbook komodo) (quietbook theme))
  (begin
    ;; A picture is a list of shapes in a square of 100 by 100, drawn in order:
    ;;   (box color x y width height)      (disc color x y radius)      (ring color x y radius thickness)
    ;;   (line color x0 y0 x1 y1 thickness)      (tri color x0 y0 x1 y1 x2 y2)
    ;; A color is a name from (quietbook theme), or one of these.
    (define colors
      `((wood . ,(qb-hex->color "#a8703f")) (dark-wood . ,(qb-hex->color "#74472a")) (pale . ,(qb-hex->color "#f6f1e7"))
        (steel . ,(qb-hex->color "#9aa3a8")) (brass . ,(qb-hex->color "#d4a348"))))

    ;; `make` is called with 0, 1, ... n-1 and returns a shape.
    (define (each n make)
      (let loop ((i (- n 1)) (shapes '()))
        (if (< i 0) shapes (loop (- i 1) (cons (make i) shapes)))))
    (define (row n x step shape) ; copies of (kind color y ...) moved right
      (each n (lambda (i) (cons (car shape) (cons (cadr shape) (cons (+ x (* i step)) (cddr shape)))))))

    ;; A body of two discs and a neck, leaning to the right: every bowed or plucked instrument starts here.
    (define (fiddle color size)
      (list (list 'line 'ink 44 60 84 14 6)
            (list 'line 'ink 78 10 90 20 5)
            (list 'disc color 34 70 size)
            (list 'disc color 50 52 (* 0.75 size))
            '(line pale 30 74 80 18 1)))

    (define pictures
      `(("piano" (box ink 8 24 84 56) (box pale 12 44 76 32) ,@(row 6 23 12.6 '(box ink 44 2 32)) ,@(row 5 19 14 '(box ink 44 9 18)))
        ("organ" ,@(row 5 14 16 '(box steel 14 10 50)) (box dark-wood 8 58 84 30)
                 (box pale 14 66 72 10) ,@(row 7 22 9 '(box ink 66 2 10)))
        ("accordion" (box accent-terracotta 8 22 20 56) (box accent-terracotta 72 22 20 56)
                     ,@(row 6 29 7.2 '(box ink 26 3 48)) ,@(row 6 32 7.2 '(box pale 26 4 48))
                     (disc pale 18 36 4) (disc pale 18 50 4) (disc pale 18 64 4) (box pale 76 28 12 44))
        ("violin" ,@(fiddle 'wood 17) (line dark-wood 16 22 62 92 3))
        ("cello" (line steel 26 84 14 98 3) ,@(fiddle 'dark-wood 24))
        ("guitar" ,@(fiddle 'wood 23) (disc ink 40 63 8))
        ("banjo" (line dark-wood 46 58 86 14 7) (disc wood 34 68 26) (disc pale 34 68 21) (line ink 26 78 84 18 2))
        ("harp" (line brass 20 12 20 90 7) (line brass 20 14 80 30 7) (line brass 22 88 80 32 8)
                ,@(each 5 (lambda (i) (list 'line 'muted-ink (+ 30 (* i 9)) (+ 18 (* i 2.4)) (+ 30 (* i 9)) (- 80 (* i 9)) 1.5))))
        ("bass" ,@(fiddle 'accent-teal 19) (disc accent-teal 58 66 8) (box ink 30 66 14 5))
        ("flute" (line steel 8 74 92 30 9) (disc ink 22 67 3) ,@(each 5 (lambda (i) (list 'disc 'ink (+ 46 (* i 9)) (- 54 (* i 4.7)) 3))))
        ("whistle" (disc accent-terracotta 34 58 22) (box accent-terracotta 34 36 56 18) (box pale 48 36 8 9) (disc pale 34 58 9))
        ("clarinet" (line ink 18 12 68 78 9) (tri ink 58 78 78 62 90 94) ,@(each 5 (lambda (i) (list 'disc 'steel (+ 32 (* i 8)) (+ 30 (* i 10.6)) 3))))
        ("trumpet" (line brass 8 42 78 42 6) (tri brass 66 42 94 18 94 66) (ring brass 44 54 13 5) ,@(row 3 34 10 '(box brass 26 5 32))
                   (box steel 4 36 6 12))
        ("choir" ,@(each 3 (lambda (i)
                             (let ((x (+ 22 (* i 28))) (y (if (= i 1) 34 44)) (color (list-ref '(accent-plum accent-teal accent-terracotta) i)))
                               (list 'tri color x (+ y 4) (- x 15) 92 (+ x 15) 92))))
                 (disc brass 22 44 12) (disc wood 50 34 12) (disc brass 78 44 12)
                 (disc ink 22 48 4) (disc ink 50 38 4) (disc ink 78 48 4))
        ("marimba" (box dark-wood 8 46 84 5) ,@(each 6 (lambda (i) (list 'box 'wood (+ 8 (* i 14.4)) (+ 22 (* i 2.5)) 11 (- 56 (* i 5)))))
                   (line ink 40 96 66 66 3) (disc accent-terracotta 66 64 7))
        ("xylophone" ,@(each 6 (lambda (i)
                                 (list 'box (list-ref '(accent-terracotta accent-ochre accent-sage accent-teal accent-sky accent-plum) i)
                                       (+ 8 (* i 14.4)) (+ 18 (* i 4)) 11 (- 64 (* i 8)))))
                     (line ink 40 96 66 68 3) (disc ink 66 66 6))
        ("bell" (disc brass 50 38 22) (box brass 28 38 44 28) (tri brass 28 48 16 76 50 76) (tri brass 72 48 84 76 50 76)
                (box brass 28 62 44 14) (disc dark-wood 50 82 8) (ring brass 50 13 6 3))
        ("music-box" (box accent-plum 12 46 66 40) (box accent-plum 12 18 66 8) (line accent-plum 14 22 14 50 4) (box brass 22 56 46 20)
                     ,@(row 6 27 7 '(disc ink 66 2)) (line steel 78 66 92 66 4) (line steel 92 66 92 50 4) (disc accent-terracotta 92 48 5))
        ("kalimba" (box wood 16 34 68 56) (disc ink 50 72 9) (box dark-wood 20 44 60 5)
                   ,@(each 7 (lambda (i) (list 'box 'steel (+ 22 (* i 8.5)) (+ 10 (* 5 (abs (- i 3)))) 5 (- 48 (* 5 (abs (- i 3))))))))
        ("steel-drum" (line muted-ink 26 60 18 96 4) (line muted-ink 74 60 82 96 4) (box steel 12 34 76 32) (disc steel 50 36 38)
                      (disc muted-ink 50 36 34) (disc steel 34 30 9) (disc steel 60 22 8) (disc steel 68 42 9) (disc steel 44 50 8))
        ("synth" (box ink 6 30 88 46) (box pale 10 52 80 20) ,@(row 7 20 10 '(box ink 52 2 20)) (disc accent-teal 18 41 5)
                 (disc accent-terracotta 32 41 5) (box accent-sky 46 36 40 10))))

    ;; What to draw for something with no picture of its own: a music note.
    (define plain-note '((disc accent-teal 38 74 15) (box accent-teal 47 18 6 58) (box accent-teal 47 18 28 10)))

    (define (instrument-picture name)
      (let ((entry (assoc name pictures))) (and entry (cdr entry))))

    (define (color-of name)
      (let ((entry (assq name colors))) (if entry (cdr entry) (qb-palette-color name))))

    (define (draw-instrument-picture name x y size)
      (define (at-x n) (+ x (* n 0.01 size)))
      (define (at-y n) (+ y (* n 0.01 size)))
      (define (long n) (* n 0.01 size))
      (for-each
       (lambda (shape)
         (let ((color (color-of (cadr shape))) (n (cddr shape)))
           (case (car shape)
             ((box) (apply km/rect (at-x (car n)) (at-y (cadr n)) (long (list-ref n 2)) (long (list-ref n 3)) color))
             ((disc) (apply km/circle (at-x (car n)) (at-y (cadr n)) (long (list-ref n 2)) color))
             ((ring) (apply km/circle-lines (at-x (car n)) (at-y (cadr n)) (long (list-ref n 2)) (long (list-ref n 3)) color))
             ((line) (apply km/line (at-x (car n)) (at-y (cadr n)) (at-x (list-ref n 2)) (at-y (list-ref n 3))
                            (max 1 (long (list-ref n 4))) color))
             ((tri) (apply km/triangle (at-x (car n)) (at-y (cadr n)) (at-x (list-ref n 2)) (at-y (list-ref n 3))
                           (at-x (list-ref n 4)) (at-y (list-ref n 5)) color)))))
       (or (instrument-picture name) plain-note)))))
