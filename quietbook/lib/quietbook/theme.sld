;;; (quietbook theme) — the calm paper palette, key colors, OKLab mixing, and small shared drawings.
;;; A color is a list (r g b a) of integers from 0 to 255, ready for the km/ drawing natives.
(define-library (quietbook theme)
  (export qb-hex->color qb-palette-color qb-key->color qb-mix-colors qb-apply-ui-theme! qb-draw-pill qb-draw-centered
          qb-draw-room-header qb-header-right qb-help-rect qb-draw-help qb-draw-text-field qb-text-field-columns qb-text-field-width qb-text-field-column)
  (import (scheme base) (scheme char) (quietbook komodo) (summa color))
  (begin
    ;; (summa color) uses 0 to 1 for every part, alpha included.
    (define (color->unit color) (map (lambda (n) (/ n 255.0)) color))
    (define (unit->color unit) (map (lambda (n) (exact (round (* n 255)))) unit))
    (define (qb-hex->color hex) (unit->color (color-parse hex)))

    (define palette
      (map (lambda (entry) (cons (car entry) (qb-hex->color (cdr entry))))
           '((canvas-bg . "#f6f1e7")
             (panel-bg . "#ebe3d5")
             (panel-border . "#d6cbb8")
             (ink . "#2b2723")
             (muted-ink . "#6f665c")
             (accent-teal . "#3d6b66")
             (accent-terracotta . "#c46d45")
             (accent-plum . "#6c5b7b")
             (accent-ochre . "#d4a348")
             (accent-sage . "#6b8e78")
             (accent-sky . "#5b82a3"))))

    (define (qb-palette-color name)
      (let ((entry (assq name palette)))
        (if entry (cdr entry) (error "qb-palette-color: no such color" name))))

    (define key-colors
      (apply append
             (map (lambda (row) (map (lambda (ch hex) (cons ch (qb-hex->color hex))) (string->list (car row)) (cdr row)))
                  '(("1234567890" ; warm grays into slate
                     "#cfc6b8" "#beb4a6" "#ada396" "#9c9388" "#8c847b" "#7d7871" "#6f6e6c" "#626668" "#565e64" "#4a555e")
                    ("qwertyuiop" ; reds, terracotta, and rose
                     "#9b3f3a" "#ae4a3f" "#bd5a43" "#c46d45" "#d08158" "#d8956f" "#d98a80" "#cf7680" "#bf6275" "#a94f66")
                    ("asdfghjkl" ; golds, ochre, and sage
                     "#e0bc6a" "#d4a348" "#c2923c" "#ad8a3e" "#9a8d4c" "#8b9560" "#7a9470" "#6b8e78" "#557a66")
                    ("zxcvbnm" ; sky, cerulean, indigo, and plum
                     "#8fb4cc" "#6f9dbd" "#5b82a3" "#4a6f9c" "#50609a" "#5f5a8c" "#6c5b7b")))))

    ;; `key` is a character, a one-character string, or a key code. #f when the key has no color.
    (define (qb-key->color key)
      (cond ((char? key)
             (let ((entry (assv (char-downcase key) key-colors))) (and entry (cdr entry))))
            ((string? key) (and (= (string-length key) 1) (qb-key->color (string-ref key 0))))
            ((and (exact-integer? key) (< 31 key 127)) (qb-key->color (integer->char key)))
            (else #f)))

    ;; The equal mix of every color in the list, in OKLab space. An empty list gives a clear color.
    (define (qb-mix-colors colors)
      (if (null? colors)
          '(0 0 0 0)
          (let loop ((mix (color->unit (car colors))) (rest (cdr colors)) (n 2))
            (if (null? rest)
                (unit->color mix)
                (loop (color-mix mix (color->unit (car rest)) (/ 1.0 n)) (cdr rest) (+ n 1))))))

    (define (qb-apply-ui-theme!)
      (km/ui-set-theme!
       (cons '(preset . "paper")
             (map (lambda (entry) (cons (car entry) (qb-palette-color (cdr entry))))
                  '((panel-bg . panel-bg)
                    (panel-border . panel-border)
                    (header-bg . panel-border)
                    (header-text . ink)
                    (widget-bg . canvas-bg)
                    (widget-hover . panel-bg)
                    (widget-active . panel-border)
                    (widget-border . panel-border)
                    (widget-hover-border . accent-teal)
                    (accent . accent-teal)
                    (slider-fill . accent-sage)
                    (input-bg . canvas-bg)
                    (swatch-selected-border . ink)
                    (text . ink)
                    (muted-text . muted-ink))))))

    ;; In the built-in font a character is 5 by 7 units at scale 1, with 1 unit between characters.
    (define (text-width text scale) (* scale (max 0 (- (* 6 (string-length text)) 1))))

    (define (draw-text text x y scale color) (apply km/text text x y scale color))

    ;; One line of text whose middle is at `x` and whose top is at `y`.
    (define (qb-draw-centered text x y scale color)
      (draw-text text (- x (/ (text-width text scale) 2)) y scale color))

    ;; A rounded badge with centered text, which shrinks if it does not fit.
    ;; ponytail: the circles overlap the middle, so a see-through `bg` shows seams; draw arcs if that matters.
    (define (qb-draw-pill x y w h text bg fg)
      (let* ((r (/ (min w h) 2))
             (scale (min 2 (/ (* 0.6 h) 7) (/ (max 1 (- w r)) (max 1 (text-width text 1))))))
        (apply km/rect (+ x r) y (- w (* 2 r)) h bg)
        (apply km/rect x (+ y r) w (- h (* 2 r)) bg)
        (for-each (lambda (cx cy) (apply km/circle cx cy r bg))
                  (list (+ x r) (- (+ x w) r) (+ x r) (- (+ x w) r))
                  (list (+ y r) (+ y r) (- (+ y h) r) (- (+ y h) r)))
        (draw-text text (+ x (/ (- w (text-width text scale)) 2)) (+ y (/ (- h (* 7 scale)) 2)) scale fg)))

    ;; A box to type in, with text at scale 2. `text` is the part that shows, the caret is before its character `at`, and
    ;; `all?` is whether it is selected.
    (define field-pad 8)
    (define char-width 12)
    (define (qb-text-field-width columns) (+ (* 2 field-pad) (* char-width columns)))
    (define (qb-text-field-columns w) (max 1 (exact (floor (/ (- w (* 2 field-pad)) char-width)))))
    ;; The character that a press at mx is before, in a box whose left edge is at x.
    (define (qb-text-field-column x mx) (exact (round (/ (- mx x field-pad) char-width))))

    (define (qb-draw-text-field x y w h text at all?)
      (let ((left (+ x field-pad)) (text-y (+ y (/ (- h 14) 2))) (sky (qb-palette-color 'accent-sky)))
        (apply km/rect x y w h (qb-palette-color 'canvas-bg))
        (when all?
          (km/rect left (- text-y 3) (* char-width (string-length text)) 20 (car sky) (cadr sky) (list-ref sky 2) 90))
        (draw-text text left text-y 2 (qb-palette-color 'ink))
        (apply km/rect (+ left -2 (* char-width at)) (- text-y 3) 2 20 (qb-palette-color 'accent-teal))
        (apply km/rect-lines x y w h 2 (qb-palette-color 'ink))))

    ;; The "?" in the top right corner of every room, as (x y w h). The shell opens the guide when it is clicked.
    (define (qb-help-rect) (list (- (km/width) 44) 8 32 32))
    (define (qb-draw-help)
      (let ((rect (qb-help-rect)))
        (qb-draw-pill (car rect) (cadr rect) 32 32 "?" (qb-palette-color 'accent-teal) (qb-palette-color 'canvas-bg))))

    ;; Where the rest of a header ends.
    (define (qb-header-right) (- (km/width) 56))

    ;; Without the first of the parts between double spaces, or empty for the last one.
    (define (drop-part hint)
      (let loop ((i 0))
        (cond ((>= (+ i 1) (string-length hint)) "")
              ((and (char=? (string-ref hint i) #\space) (char=? (string-ref hint (+ i 1)) #\space)) (string-copy hint (+ i 2)))
              (else (loop (+ i 1))))))

    ;; A 48-pixel bar across the top: title and subtitle on the left, and hint and "?" on the right. Double spaces
    ;; separate the parts of the hint, and the first ones are left out if there is no room for all.
    (define (qb-draw-room-header title subtitle hint)
      (let* ((muted (qb-palette-color 'muted-ink))
             (left (+ 32 (text-width title 3)))
             (room (- (qb-header-right) left (text-width subtitle 2) 24)))
        (apply km/rect 0 0 (km/width) 48 (qb-palette-color 'panel-bg))
        (apply km/rect 0 47 (km/width) 1 (qb-palette-color 'panel-border))
        (draw-text title 16 13 3 (qb-palette-color 'ink))
        (draw-text subtitle left 19 2 muted)
        (let loop ((hint hint))
          (if (and (> (text-width hint 2) room) (not (string=? hint "")))
              (loop (drop-part hint))
              (draw-text hint (- (qb-header-right) (text-width hint 2)) 19 2 muted)))
        (qb-draw-help)))))
