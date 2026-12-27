;;; (quietbook tooltip) — says what a control does before it is pressed.
;;;
;;; A tip is a rectangle, a short title, one plain sentence, and the key that does the same, or #f. Lines after the
;;; sentence, such as the rows of a table, stay as they are. A room lists the tips for what is on screen now, from bottom to top, and the shell shows them: one when the pointer rests, or a label
;;; on every control while F1 is held.
(define-library (quietbook tooltip)
  (export make-tip tip-rect tip-title tip-text tip-key tip-at target-tips
          make-tooltip tooltip-update! tooltip-shown tooltip-labels? tooltip-tapped? tooltip-draw
          tooltip-draw-labels tooltip-box tooltip-label-rects)
  (import (scheme base) (quietbook komodo) (quietbook theme) (quietbook input) (only (quietbook playback) wrap))
  (begin
    (define-record-type <tip>
      (make-tip rect title text key)
      tip?
      (rect tip-rect) ; (x y w h)
      (title tip-title)
      (text tip-text)
      (key tip-key))

    ;; `x` and `y` are where the pointer came to rest, or #f before the first frame. `rest` is for how long, or #f after
    ;; a click or a key until the pointer moves. `f1` is how long F1 has been down, and `tapped?` is whether it was just
    ;; let go before any labels showed.
    (define-record-type <tooltip>
      (new-tooltip tips x y rest f1 tapped?)
      tooltip?
      (tips tips set-tips!)
      (x x set-x!)
      (y y set-y!)
      (rest rest set-rest!)
      (f1 f1 set-f1!)
      (tapped? tooltip-tapped? set-tapped!))

    (define (make-tooltip) (new-tooltip '() #f #f #f 0 #f))

    (define delay-seconds 0.5)
    (define wobble 4) ; how far a small hand may move the pointer while it rests

    (define (inside? rect x y)
      (and (<= (car rect) x) (< x (+ (car rect) (list-ref rect 2)))
           (<= (cadr rect) y) (< y (+ (cadr rect) (list-ref rect 3)))))

    ;; The topmost tip there, or #f.
    (define (tip-at tips x y)
      (let loop ((tips tips) (found #f))
        (cond ((null? tips) found)
              ((inside? (tip-rect (car tips)) x y) (loop (cdr tips) (car tips)))
              (else (loop (cdr tips) found)))))

    ;; The tips for a room's targets, which are (x y w h action argument ...), with the topmost one first. `about` takes an
    ;; action and its arguments, and returns (title text key), or #f for no tip.
    (define (target-tips targets about)
      (let loop ((targets targets) (tips '()))
        (if (null? targets)
            tips
            (let* ((t (car targets)) (words (apply about (list-tail t 4))))
              (loop (cdr targets)
                    (if words
                        (cons (apply make-tip (list (car t) (cadr t) (list-ref t 2) (list-ref t 3)) words) tips)
                        tips))))))

    (define (any-button?)
      (let loop ((button 0))
        (and (< button 3)
             (or (km/mouse-pressed? button) (km/mouse-down? button) (loop (+ button 1))))))

    ;; Call once per frame with the tips for what is on screen. Tests can pass the pointer's x and y, whether a mouse
    ;; button is down, whether a key was pressed this frame, and whether F1 is down.
    (define (tooltip-update! tt dt tips . input)
      (let* ((test? (pair? input))
             (mx (if test? (car input) (km/mouse-x)))
             (my (if test? (cadr input) (km/mouse-y)))
             (moved? (and (x tt) (or (> (abs (- mx (x tt))) wobble) (> (abs (- my (y tt))) wobble)))))
        (set-tips! tt tips)
        (let ((down? (if test? (list-ref input 4) (km/key-down? key-f1))))
          ;; A quick tap can start and end between two frames.
          (set-tapped! tt (and (not down?)
                               (or (< 0 (f1 tt) delay-seconds) (and (not test?) (km/key-pressed? key-f1)))))
          (set-f1! tt (if down? (+ (f1 tt) dt) 0)))
        (when (or moved? (not (x tt)))
          (set-x! tt mx)
          (set-y! tt my))
        (cond ((if test? (list-ref input 2) (any-button?)) (set-rest! tt #f))
              (moved? (set-rest! tt 0))
              ((not (rest tt)) #f)
              ((if test? (list-ref input 3) (any-key-pressed?)) (set-rest! tt #f))
              (else (set-rest! tt (+ (rest tt) dt))))))

    (define (tooltip-labels? tt) (>= (f1 tt) delay-seconds))

    ;; The tip to show at the pointer, or #f.
    (define (tooltip-shown tt)
      (and (not (tooltip-labels? tt)) (rest tt) (>= (rest tt) delay-seconds) (tip-at (tips tt) (x tt) (y tt))))

    ;;; Layout

    (define edge 8) ; the space kept at the sides of the screen
    (define pad 10)
    (define char-width 12) ; at scale 2
    (define row-height 20)
    (define label-height 24)
    (define low-label-height 18) ; for a control that is less high, so that rows of them keep their labels inside
    (define max-columns 28)

    (define (clamp n low high) (max low (min high n)))
    (define (fit-x x w) (clamp x edge (max edge (- (km/width) w edge))))
    (define (fit-y y h) (clamp y edge (max edge (- (km/height) h edge))))

    ;; The title, and the key in a badge after it.
    (define (heading-width tip)
      (+ (* char-width (string-length (tip-title tip)))
         (if (tip-key tip) (+ 14 (* char-width (string-length (tip-key tip)))) 0)))

    (define (tip-rows tip)
      (let ((columns (clamp (exact (floor (/ (- (km/width) (* 2 (+ edge pad))) char-width))) 1 max-columns)))
        (apply append (map (lambda (line) (wrap line columns)) (split-lines (tip-text tip))))))

    (define (split-lines text)
      (let loop ((chars (reverse (string->list text))) (line '()) (lines '()))
        (cond ((null? chars) (cons (list->string line) lines))
              ((char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string line) lines)))
              (else (loop (cdr chars) (cons (car chars) line) lines)))))

    ;; The (x y w h) of a tip for a pointer at mx and my: below it and to the right, or else on the side with room.
    (define (tooltip-box tip mx my)
      (let* ((rows (tip-rows tip))
             (w (+ (* 2 pad) (apply max (heading-width tip)
                                    (map (lambda (row) (* char-width (string-length row))) rows))))
             (h (+ (* 2 pad) 20 (* row-height (length rows))))
             (below (+ my 24)))
        (list (fit-x (+ mx 12) w)
              (fit-y (if (<= (+ below h edge) (km/height)) below (- my h 12)) h)
              w h)))

    (define (overlap? a b)
      (and (< (car a) (+ (car b) (list-ref b 2))) (< (car b) (+ (car a) (list-ref a 2)))
           (< (cadr a) (+ (cadr b) (list-ref b 3))) (< (cadr b) (+ (cadr a) (list-ref a 3)))))

    (define (overlaps-any? rect others)
      (and (pair? others) (or (overlap? rect (car others)) (overlaps-any? rect (cdr others)))))

    ;; A label goes in its control if it fits, or else beside it, and moves away from the ones in `placed`: up from a
    ;; control in the lower half of the screen, and down from one in the upper half, or the other way if that is full.
    (define (label-rect tip placed)
      (let* ((rect (tip-rect tip))
             (top (cadr rect))
             (rw (list-ref rect 2))
             (rh (list-ref rect 3))
             (w (+ 12 (heading-width tip)))
             (h (if (>= rw w) (clamp rh low-label-height label-height) label-height))
             (x (fit-x (+ (car rect)
                          (if (and (>= rw w) (<= h rh (* 3 h)))
                              (- rw w 4) ; at the right end, clear of most of what the control says
                              (/ (- rw w) 2)))
                       w))
             (low? (> (+ top (/ rh 2)) (/ (km/height) 2)))
             (start (fit-y (cond ((or (< rw w) (< rh h)) (if low? (- top h 4) (+ top rh 4)))
                                 ((> rh (* 3 h)) (- (+ top rh) h 6)) ; under what a big control shows
                                 (else (+ top (/ (- rh h) 2))))
                           h)))
        (define (search step)
          (let loop ((y start))
            (and (= y (fit-y y h))
                 (let ((place (list x y w h)))
                   (if (overlaps-any? place placed) (loop (+ y step)) place)))))
        (or (search (if low? -4 4)) (search (if low? 4 -4)) (list x start w h))))

    ;; One (x y w h) for each tip, in order.
    (define (tooltip-label-rects tips)
      (let loop ((tips tips) (placed '()))
        (if (null? tips)
            (reverse placed)
            (loop (cdr tips) (cons (label-rect (car tips) placed) placed)))))

    ;;; Drawing

    (define ink (qb-palette-color 'ink))
    (define paper (qb-palette-color 'canvas-bg))

    (define (draw-paper rect)
      (let ((x (car rect)) (y (cadr rect)) (w (list-ref rect 2)) (h (list-ref rect 3)))
        (apply km/rect x y w h paper)
        (apply km/rect-lines x y w h 2 ink)))

    (define (draw-heading tip x y)
      (let ((key (tip-key tip)) (key-x (+ x (* char-width (string-length (tip-title tip))) 12)))
        (apply km/text (tip-title tip) x y 2 ink)
        (when key
          (apply km/rect (- key-x 4) (- y 2) (+ 6 (* char-width (string-length key))) 18 ink)
          (apply km/text key key-x y 2 paper))))

    (define (draw-tip tip mx my)
      (let* ((box (tooltip-box tip mx my)) (left (+ (car box) pad)) (top (+ (cadr box) pad)))
        (draw-paper box)
        (draw-heading tip left top)
        (let loop ((rows (tip-rows tip)) (y (+ top 23)))
          (when (pair? rows)
            (apply km/text (car rows) left y 2 ink)
            (loop (cdr rows) (+ y row-height))))))

    ;; A line joins each label to the middle of its control, under all of the labels.
    (define (tooltip-draw-labels tips)
      (let ((places (tooltip-label-rects tips)))
        (for-each (lambda (tip place)
                    (let ((rect (tip-rect tip)))
                      (unless (overlap? rect place)
                        (apply km/line (+ (car place) (/ (list-ref place 2) 2)) (+ (cadr place) (/ (list-ref place 3) 2))
                               (+ (car rect) (/ (list-ref rect 2) 2)) (+ (cadr rect) (/ (list-ref rect 3) 2)) 2 ink))))
                  tips places)
        (for-each (lambda (tip place)
                    (draw-paper place)
                    (draw-heading tip (+ (car place) 6) (+ (cadr place) (/ (- (list-ref place 3) 14) 2))))
                  tips places)))

    (define (tooltip-draw tt)
      (if (tooltip-labels? tt)
          (tooltip-draw-labels (tips tt))
          (let ((tip (tooltip-shown tt)))
            (when tip (draw-tip tip (x tt) (y tt))))))))
