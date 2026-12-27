;;; (quietbook room-art) — paint with keys, blend held keys, type on the canvas, draw with a turtle, and Time Travel.
;;; A mark is one of these lists, where `color` is (r g b a). A picture keeps its marks newest first, so that every
;;; step of history shares the older ones.
;;;   (tile x y color) (circle x y color) (diamond x y color) (star x y color)
;;;   (text string x y color) (line x0 y0 x1 y1 color) (ring x y radius color)
;;;   (stroke x0 y0 x1 y1 color)
(define-library (quietbook room-art)
  (export room-art-init room-art-update! room-art-draw room-art-state-summary room-art-tips
          room-art-mode room-art-bar room-art-message room-art-marks room-art-history-cursor room-art-history-count
          room-art-preview art-parse-command art-chord-color)
  (import (scheme base) (scheme char) (scheme cxr) (scheme inexact) (scheme write)
          (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input) (quietbook history)
          (quietbook tooltip))
  (begin
    (define header-height 48)
    (define strip-height 40)
    (define bar-height 44)
    (define max-steps 200)
    (define max-marks 2048)
    (define marks-dropped-at-once 256) ; so that a full canvas is not copied for every new mark
    (define glide-speed 320) ; pixels a second
    (define stamp-radius 22)
    (define brush-thickness 12)
    (define drag-threshold-sq 36)
    (define stroke-step-sq 9)
    (define line-thickness 4)
    (define text-scale 4)
    (define letter-width (* 6 text-scale))
    (define letter-height (* 7 text-scale))
    (define line-height (* 10 text-scale))
    (define max-command-length 80)
    (define heading-up 270.0) ; degrees clockwise from the right, as in the sandbox turtle
    (define message-seconds 3)

    ;; Never changed after it is made: each one is a step of history. `margin` is where a new line of typing starts.
    (define-record-type <picture>
      (make-picture marks count x y heading color margin)
      picture?
      (marks picture-marks)
      (count picture-count)
      (x picture-x)
      (y picture-y)
      (heading picture-heading)
      (color picture-color)
      (margin picture-margin))

    ;; `picture` is what is on the canvas now. It differs from the current step of `history` only in where the brush is.
    ;; `bar` is the command being typed, or #f when the bar is closed. `held` is the color keys that are down.
    ;; `drag` is #f, 'scrub, or (list 'paint base sx sy lx ly color stroke-started?).
    ;; `pointer-away?` is whether the mouse was used last, and is over the top bar or Time Travel.
    (define-record-type <art>
      (make-art profile history picture mode shape bar held shortcut? message message-time drag pointer-away?)
      art?
      (profile profile)
      (history history)
      (picture picture set-picture!)
      (mode room-art-mode set-mode!)
      (shape shape set-shape!)
      (bar room-art-bar set-bar!)
      (held held set-held!)
      (shortcut? shortcut? set-shortcut!)
      (message room-art-message set-message!)
      (message-time message-time set-message-time!)
      (drag drag set-drag!)
      (pointer-away? pointer-away? set-pointer-away!))

    (define (home marks color)
      (let ((x (/ (km/width) 2)))
        (make-picture marks (length marks) x (/ (+ header-height (- (km/height) strip-height)) 2) heading-up color x)))

    ;; Work is saved for `profile`, a slug.
    (define (room-art-init . profile)
      (let ((blank (home '() (qb-palette-color 'accent-teal))))
        (make-art (if (pair? profile) (car profile) "explorer")
                  (history-new blank max-steps) blank 'paint 'tile #f '() #f #f 0 #f #f)))

    (define (room-art-marks art) (picture-marks (picture art)))
    (define (room-art-history-cursor art) (history-cursor (history art)))
    (define (room-art-history-count art) (history-count (history art)))

    (define (int n) (exact (round n)))
    (define (clamp n low high) (max low (min high n)))
    (define (canvas-x x) (clamp x stamp-radius (- (km/width) stamp-radius)))
    (define (canvas-y y)
      (clamp y (+ header-height stamp-radius) (- (km/height) strip-height stamp-radius)))

    ;; `p` with the brush there, or at the nearest place it can be seen: the open command bar covers some of the canvas.
    (define (glide-to art p x y)
      (let ((bottom (- (canvas-y (km/height)) (if (room-art-bar art) bar-height 0))))
        (glide p (canvas-x x) (min bottom (canvas-y y)))))

    (define (take items n)
      (let loop ((items items) (n n) (taken '()))
        (if (= n 0) (reverse taken) (loop (cdr items) (- n 1) (cons (car items) taken)))))

    (define (with-brush p x y)
      (make-picture (picture-marks p) (picture-count p) x y (picture-heading p) (picture-color p) (picture-margin p)))

    ;; Moves the brush by hand, which also starts a new column for typing.
    (define (glide p x y)
      (make-picture (picture-marks p) (picture-count p) x y (picture-heading p) (picture-color p) x))

    (define (with-mark p mark)
      (let* ((full? (>= (picture-count p) max-marks))
             (kept (- max-marks marks-dropped-at-once)))
        (make-picture (cons mark (if full? (take (picture-marks p) kept) (picture-marks p)))
                      (+ 1 (if full? kept (picture-count p)))
                      (picture-x p) (picture-y p) (picture-heading p) (picture-color p) (picture-margin p))))

    (define (with-pen p heading color)
      (make-picture (picture-marks p) (picture-count p) (picture-x p) (picture-y p) heading color (picture-margin p)))

    (define (commit! art p)
      (set-picture! art p)
      (history-push! (history art) p))

    ;; Layout shared by drawing and hit-testing.
    (define (in-rect? x y rx ry rw rh)
      (and (<= rx x) (< x (+ rx rw)) (<= ry y) (< y (+ ry rh))))

    (define (canvas-bottom art)
      (- (km/height) strip-height (if (room-art-bar art) bar-height 0)))

    (define (in-canvas? art x y)
      (and (<= 0 x) (< x (km/width)) (<= header-height y) (< y (canvas-bottom art))))

    ;; Covers "Paint" / "Type" drawn by qb-draw-room-header starting at x=83.
    (define header-mode-rect '(75 0 90 48))

    (define swatch-colors
      (list (qb-palette-color 'accent-teal)
            (qb-palette-color 'accent-terracotta)
            (qb-palette-color 'accent-ochre)
            (qb-palette-color 'accent-sage)
            (qb-palette-color 'accent-sky)
            (qb-palette-color 'accent-plum)
            (qb-key->color #\q)
            (qb-palette-color 'ink)))
    ;; What to call each one, and the key that paints with it, if there is one.
    (define swatch-names
      '(("teal" #f) ("orange" "R") ("gold" "S") ("green" "K") ("blue" "C") ("purple" "M") ("red" "Q") ("black" #f)))
    (define swatch-left 12)
    (define swatch-size 24)
    (define swatch-step 30)

    (define (strip-top) (- (km/height) strip-height))
    (define (swatch-hit-rect i top)
      (list (+ swatch-left (* i swatch-step) -2) (+ top 4) 28 32))
    (define (shape-button-rect top) (list 262 (+ top 5) 30 30))
    (define (rewind-button-rect top) (list 306 (+ top 5) 28 30))
    (define (strip-bar-x) 342)
    (define (strip-bar-width) (max 80 (- (km/width) 342 440)))
    (define (scrubber-hit-rect top) (list (strip-bar-x) top (strip-bar-width) strip-height))
    (define (forward-button-rect top) (list (+ (strip-bar-x) (strip-bar-width) 8) (+ top 5) 28 30))

    ;;; Painting

    ;; The blend of these keys (characters or key codes), or #f if none of them has a color.
    (define (art-chord-color keys)
      (let loop ((keys keys) (colors '()))
        (cond ((pair? keys)
               (let ((color (qb-key->color (car keys))))
                 (loop (cdr keys) (if color (cons color colors) colors))))
              ((null? colors) #f)
              (else (qb-mix-colors (reverse colors))))))

    (define (keep keep? items)
      (cond ((null? items) '())
            ((keep? (car items)) (cons (car items) (keep keep? (cdr items))))
            (else (keep keep? (cdr items)))))

    (define shapes '(tile circle diamond star))

    (define (next-shape shape)
      (let ((rest (cdr (memq shape shapes))))
        (if (pair? rest) (car rest) (car shapes))))

    ;; Keys pressed in the same frame make one mark, in the blend of everything that is down.
    (define (paint! art pressed? down?)
      (let* ((new (keep pressed? (letter-key-codes)))
             (space? (pressed? 32))
             (old (picture art))
             (color (if (pair? new)
                        (art-chord-color (keep (lambda (code) (or (down? code) (pressed? code))) (letter-key-codes)))
                        (picture-color old))))
        (when space? (set-shape! art (next-shape (shape art))))
        (when (or space? (pair? new))
          (commit! art
                   (with-mark (with-pen old (picture-heading old) color)
                              (list (shape art) (int (picture-x old)) (int (picture-y old)) color))))))

    ;;; Typing

    ;; Goes back to the top after the last line.
    (define (new-line p)
      (let ((y (+ (picture-y p) line-height)))
        (with-brush p (picture-margin p) (if (> y (canvas-y y)) (canvas-y 0) y))))

    ;; The brush is at the middle of the next letter.
    (define (type-letter! art ch)
      (let* ((old (picture art))
             (p (if (> (picture-x old) (canvas-x (picture-x old))) (new-line old) old))
             (x (picture-x p))
             (y (picture-y p)))
        (commit! art
                 (with-brush (with-mark p (list 'text (string ch) (int x) (int y) (picture-color p)))
                             (+ x letter-width) y))))

    ;; Takes back the newest letter. Does nothing if the newest mark is not one.
    (define (erase-letter! art)
      (let* ((marks (room-art-marks art))
             (letter (and (pair? marks) (eq? (caar marks) 'text) (car marks))))
        (when (and letter (history-can-rewind? (history art)))
          (let ((margin (picture-margin (picture art)))
                (p (history-rewind! (history art))))
            (set-picture! art (make-picture (picture-marks p) (picture-count p) (list-ref letter 2) (list-ref letter 3)
                                            (picture-heading p) (picture-color p) margin))))))

    ;; What can be typed from this frame's text. The rest belongs to Time Travel and the room switcher.
    (define (typed-characters text)
      (keep (lambda (ch) (and (char<=? #\space ch #\}) (not (memv ch '(#\[ #\] #\`))))) (string->list text)))

    (define (type! art sticky pressed? text)
      (when (pressed? key-backspace) (erase-letter! art))
      (for-each (lambda (ch) (type-letter! art (sticky-input-apply-shift sticky ch))) (typed-characters text))
      (when (pressed? key-enter) (set-picture! art (new-line (picture art)))))

    ;;; The turtle

    (define color-names
      (append (map (lambda (entry) (cons (car entry) (qb-palette-color (cdr entry))))
                   '(("teal" . accent-teal) ("terracotta" . accent-terracotta) ("plum" . accent-plum)
                     ("ochre" . accent-ochre) ("sage" . accent-sage) ("sky" . accent-sky) ("ink" . ink)
                     ("orange" . accent-terracotta) ("purple" . accent-plum) ("green" . accent-sage)
                     ("blue" . accent-sky) ("black" . ink)))
              (map (lambda (entry) (cons (car entry) (qb-key->color (cdr entry))))
                   '(("red" . #\q) ("yellow" . #\a) ("gold" . #\s) ("pink" . #\u) ("rose" . #\o) ("gray" . #\5)
                     ("grey" . #\5) ("indigo" . #\b)))
              '(("brown" 130 92 64 255) ("white" 255 253 248 255))))

    (define (named-color word)
      (let ((entry (assoc word color-names)))
        (if entry (cdr entry) (qb-key->color word))))

    ;; Lowercase words. Punctuation that a kid might copy from another language counts as space.
    (define (split-words line)
      (let loop ((chars (string->list line)) (word '()) (words '()))
        (let ((ended (if (null? word) words (cons (list->string (reverse word)) words))))
          (cond ((null? chars) (reverse ended))
                ((or (char-whitespace? (car chars)) (memv (car chars) '(#\[ #\] #\( #\) #\, #\;)))
                 (loop (cdr chars) '() ended))
                (else (loop (cdr chars) (cons (char-downcase (car chars)) word) words))))))

    (define max-number 100000)

    ;; Digits with an optional minus and decimal point, or #f. string->number would also take 1/0, #e1e999, and +inf.0.
    (define (parse-number word)
      (let* ((chars (string->list word))
             (negative? (and (pair? chars) (char=? (car chars) #\-))))
        (let loop ((chars (if negative? (cdr chars) chars)) (value 0) (place #f) (digits? #f))
          (cond ((null? chars)
                 (and digits?
                      (let ((n (min value max-number)))
                        (if negative? (- n) n))))
                ((and (char=? (car chars) #\.) (not place)) (loop (cdr chars) value 0.1 digits?))
                ((not (char<=? #\0 (car chars) #\9)) #f)
                (else
                 (let ((digit (- (char->integer (car chars)) 48)))
                   (if place
                       (loop (cdr chars) (if (= digit 0) value (+ value (* digit place))) (* place 0.1) #t)
                       (loop (cdr chars) (min max-number (+ (* 10 value) digit)) #f #t))))))))

    ;; Each command that takes a number, with what it does to that number.
    (define number-commands
      (let ((same (lambda (n) n)) (back (lambda (n) (- n))))
        `(("forward" forward ,same) ("fd" forward ,same) ("backward" forward ,back) ("back" forward ,back)
          ("bk" forward ,back) ("turn" turn ,same) ("right" turn ,same) ("rt" turn ,same) ("left" turn ,back)
          ("lt" turn ,back) ("circle" circle ,same))))

    ;; Turns a line into a list of (forward n), (turn degrees), (circle radius), (color (r g b a)), and (clear).
    ;; Skips anything it does not understand. `repeat` repeats the rest of the line, and a second one is skipped.
    ;; Only reads as much as the command bar can hold, which also bounds the length of the result.
    (define (art-parse-command line)
      (let loop ((words (split-words (string-copy line 0 (min max-command-length (string-length line)))))
                 (times #f) (before '()) (ops '())) ; both newest first; `before` is what came before `repeat`
        (if (null? words)
            (let ((ops (reverse ops)))
              (let again ((n (or times 1)) (all '()))
                (if (= n 0) (append (reverse before) all) (again (- n 1) (append ops all)))))
            (let* ((word (car words))
                   (rest (cdr words))
                   (command (assoc word number-commands))
                   (n (and (pair? rest) (or command (equal? word "repeat")) (parse-number (car rest))))
                   (color (and (pair? rest) (equal? word "color") (named-color (car rest)))))
              (cond ((and n command)
                     (loop (cdr rest) times before (cons (list (cadr command) ((list-ref command 2) n)) ops)))
                    ((and n times) (loop (cdr rest) times before ops))
                    (n (loop (cdr rest) (clamp (int n) 1 64) ops '()))
                    (color (loop (cdr rest) times before (cons (list 'color color) ops)))
                    ((equal? word "clear") (loop rest times before (cons '(clear) ops)))
                    (else (loop rest times before ops)))))))

    (define max-distance 2000)
    (define radians (/ (acos -1.0) 180))

    (define (turtle-forward p n)
      (let* ((distance (clamp n (- max-distance) max-distance))
             (angle (* radians (picture-heading p)))
             (x (+ (picture-x p) (* distance (cos angle))))
             (y (+ (picture-y p) (* distance (sin angle)))))
        (if (= distance 0)
            p
            (with-brush (with-mark p (list 'line (int (picture-x p)) (int (picture-y p)) (int x) (int y)
                                           (picture-color p)))
                        x y))))

    (define (turtle-turn p degrees)
      (let ((heading (+ (picture-heading p) degrees)))
        (with-pen p (- heading (* 360 (floor (/ heading 360)))) (picture-color p))))

    (define (turtle-circle p n)
      (let ((radius (int (min max-distance (abs n)))))
        (if (= radius 0)
            p
            (with-mark p (list 'ring (int (picture-x p)) (int (picture-y p)) radius (picture-color p))))))

    (define (run-op p op)
      (case (car op)
        ((forward) (turtle-forward p (cadr op)))
        ((turn) (turtle-turn p (cadr op)))
        ((circle) (turtle-circle p (cadr op)))
        ((color) (with-pen p (picture-heading p) (cadr op)))
        (else (home '() (picture-color p)))))

    ;; The turtle may wander off the canvas during a line, but ends on it. The whole line is one step.
    (define (run-line! art line)
      (let loop ((p (picture art)) (ops (art-parse-command line)))
        (if (pair? ops)
            (loop (run-op p (car ops)) (cdr ops))
            (let ((p (glide-to art p (picture-x p) (picture-y p))))
              (if (eq? (picture-marks p) (room-art-marks art))
                  (set-picture! art p)
                  (commit! art p))))))

    (define (edit-bar! art sticky pressed? text)
      (let ((bar (room-art-bar art)))
        (when (and (pressed? key-backspace) (> (string-length bar) 0))
          (set-bar! art (string-copy bar 0 (- (string-length bar) 1)))))
      (let ((bar (string-append (room-art-bar art)
                                (list->string (map (lambda (ch) (sticky-input-apply-shift sticky ch))
                                                   (typed-characters text))))))
        (set-bar! art (string-copy bar 0 (min max-command-length (string-length bar)))))
      (when (pressed? key-enter)
        (run-line! art (room-art-bar art))
        (set-bar! art "")))

    ;;; Saving

    (define (say! art text)
      (set-message! art text)
      (set-message-time! art message-seconds))

    ;; Proper lists only, so that the text is DRON as well as Scheme.
    (define (save! art)
      (let ((out (open-output-string)))
        (write `((version 1) (marks ,@(reverse (room-art-marks art)))) out)
        (say! art (if (qb/storage-save! (profile art) "art-latest.dron" (get-output-string out))
                      "Saved"
                      "Could not save"))))

    ;; The host prints only when a grown-up has turned printing on.
    (define (print! art)
      (let ((count (number->string (picture-count (picture art)))))
        (say! art (if (qb/print-pdf! (profile art) "art-latest.pdf" "My QuietBook painting"
                                     (string-append "Marks on the canvas: " count) #t)
                      "Made a page"
                      "Could not make a page"))))

    ;;; One frame

    (define (travel! art step!) (set-picture! art (step! (history art))))

    (define (glide! art dt down?)
      (let ((direction (lambda (less more) (- (if (down? more) 1 0) (if (down? less) 1 0))))
            (p (picture art))
            (distance (* dt glide-speed)))
        (let ((right (direction key-left key-right)) (down (direction key-up key-down)))
          (unless (= 0 right down)
            (set-picture! art (glide-to art p (+ (picture-x p) (* right distance))
                                        (+ (picture-y p) (* down distance))))))))

    (define (dist-sq ax ay bx by)
      (let ((dx (- bx ax)) (dy (- by ay)))
        (+ (* dx dx) (* dy dy))))

    (define (active-paint-color art pressed? down?)
      (or (art-chord-color (keep (lambda (code) (or (down? code) (pressed? code))) (letter-key-codes)))
          (picture-color (picture art))))

    (define (finish-drag! art)
      (let ((d (drag art)))
        (when d
          (set-drag! art #f)
          (when (and (pair? d) (eq? (car d) 'paint))
            (history-push! (history art) (picture art))))))

    (define (scrub-to! art mx)
      (let ((last (- (room-art-history-count art) 1)))
        (when (> last 0)
          (let* ((bar-x (strip-bar-x))
                 (bar-w (strip-bar-width))
                 (t (clamp (/ (- mx bar-x) (max 1 bar-w)) 0.0 1.0))
                 (idx (exact (round (* t last)))))
            (set-picture! art (history-seek! (history art) idx))))))

    (define (start-paint-drag! art mx my pressed? down?)
      (let* ((old (picture art))
             (color (active-paint-color art pressed? down?))
             (base (with-pen (glide-to art old mx my) (picture-heading old) color))
             (sx (picture-x base))
             (sy (picture-y base))
             (preview (with-mark base (list (shape art) (int sx) (int sy) color))))
        (set-picture! art preview)
        (set-drag! art (list 'paint base sx sy sx sy color #f))))

    (define (continue-drag! art mx my)
      (let ((d (drag art)))
        (cond ((eq? d 'scrub) (scrub-to! art mx))
              ((and (pair? d) (eq? (car d) 'paint))
               (let* ((base (list-ref d 1))
                      (sx (list-ref d 2))
                      (sy (list-ref d 3))
                      (lx (list-ref d 4))
                      (ly (list-ref d 5))
                      (color (list-ref d 6))
                      (stroke-started? (list-ref d 7))
                      (cx (canvas-x mx))
                      (cy (canvas-y my)))
                 (cond ((not stroke-started?)
                        (when (>= (dist-sq sx sy cx cy) drag-threshold-sq)
                          (set-picture! art (glide (with-mark base (list 'stroke (int sx) (int sy) (int cx) (int cy) color)) cx cy))
                          (set-drag! art (list 'paint base sx sy cx cy color #t))))
                       ((>= (dist-sq lx ly cx cy) stroke-step-sq)
                        (set-picture! art (glide (with-mark (picture art) (list 'stroke (int lx) (int ly) (int cx) (int cy) color)) cx cy))
                        (set-drag! art (list 'paint base sx sy cx cy color #t)))))))))

    (define (handle-strip-press! art mx my top)
      (let loop ((colors swatch-colors) (i 0))
        (cond ((pair? colors)
               (if (apply in-rect? mx my (swatch-hit-rect i top))
                   (let ((p (picture art)))
                     (set-picture! art (with-pen p (picture-heading p) (car colors))))
                   (loop (cdr colors) (+ i 1))))
              ((apply in-rect? mx my (shape-button-rect top))
               (set-shape! art (next-shape (shape art))))
              ((apply in-rect? mx my (rewind-button-rect top))
               (travel! art history-rewind!))
              ((apply in-rect? mx my (forward-button-rect top))
               (travel! art history-forward!))
              ((apply in-rect? mx my (scrubber-hit-rect top))
               (set-drag! art 'scrub)
               (scrub-to! art mx)))))

    (define (handle-left-press! art mx my pressed? down?)
      (let ((top (strip-top)))
        (cond ((apply in-rect? mx my header-mode-rect)
               (set-mode! art (if (eq? (room-art-mode art) 'paint) 'type 'paint))
               (let ((p (picture art)))
                 (set-picture! art (glide-to art p (picture-x p) (picture-y p)))))
              ((>= my top) (handle-strip-press! art mx my top))
              ((in-canvas? art mx my)
               (if (and (eq? (room-art-mode art) 'paint) (not (room-art-bar art)))
                   (start-paint-drag! art mx my pressed? down?)
                   (set-picture! art (glide-to art (picture art) mx my)))))))

    (define (use-mouse! art mouse painting? pressed? down?)
      (if (not mouse)
          (finish-drag! art)
          (let ((mx (list-ref mouse 0))
                (my (list-ref mouse 1))
                (dx (list-ref mouse 2))
                (dy (list-ref mouse 3))
                (left-pressed? (list-ref mouse 4))
                (left-down? (list-ref mouse 5))
                (left-released? (list-ref mouse 6))
                (right-pressed? (list-ref mouse 7)))
            (when (or left-pressed? right-pressed? (not (= dx 0)) (not (= dy 0)))
              (set-pointer-away! art (or (< my header-height)
                                         (and (>= my (strip-top)) (>= mx (car (rewind-button-rect 0)))))))
            (when (and right-pressed? (painting?) (in-canvas? art mx my))
              (finish-drag! art)
              (set-picture! art (glide-to art (picture art) mx my))
              (set-shape! art (next-shape (shape art))))
            (when left-pressed?
              (finish-drag! art)
              (handle-left-press! art mx my pressed? down?))
            (when (and (drag art) (or left-down? left-released?))
              (continue-drag! art mx my))
            (when (and (drag art) (or left-released? (not left-down?)))
              (finish-drag! art))
            (when (and (not (drag art)) (not left-pressed?) (painting?) (in-canvas? art mx my)
                       (or (not (= dx 0)) (not (= dy 0))))
              (set-picture! art (glide-to art (picture art) mx my))))))

    ;; `sticky` must already be updated for this frame. Tests can pass the key codes pressed this frame, the key codes
    ;; that are down, the modifier bits, the typed text, and optionally the mouse state
    ;; (mx my dx dy left-pressed? left-down? left-released? right-pressed?).
    (define (room-art-update! art dt sticky . input)
      (let* ((test? (pair? input))
             (pressed? (if test? (lambda (code) (memv code (car input))) km/key-pressed?))
             (down? (if test? (lambda (code) (memv code (cadr input))) km/key-down?))
             (mods (if test? (list-ref input 2) (km/mods)))
             (text (if test? (list-ref input 3) (qb/text-input)))
             (mouse (cond ((not test?)
                           (list (km/mouse-x) (km/mouse-y) (km/mouse-dx) (km/mouse-dy)
                                 (km/mouse-pressed? 0) (km/mouse-down? 0) (km/mouse-released? 0)
                                 (km/mouse-pressed? 2)))
                          ((>= (length input) 5) (list-ref input 4))
                          (else #f)))
             (shift? (odd? mods))
             (plain? (<= mods mod-shift)) ; no Ctrl, Alt, or Gui
             (painting? (lambda () (and (eq? (room-art-mode art) 'paint) (not (room-art-bar art)))))
             (save? (pressed? 115)) ; s
             (print? (pressed? 112))) ; p
        (when (room-art-message art)
          (set-message-time! art (- (message-time art) dt))
          (when (<= (message-time art) 0) (set-message! art #f)))
        ;; While Ctrl is down, Komodo reports a held key as pressed again and again. Act on the first one only.
        (when (and (= mods mod-ctrl) (not (shortcut? art)))
          (cond (save? (save! art))
                (print? (print! art))))
        (set-shortcut! art (or (down? 115) (down? 112)))
        (if (not plain?)
            (finish-drag! art)
            (begin
              (when (or (pressed? key-tab) (pressed? key-f2)
                        (and (not shift?) (or (pressed? 91) (pressed? 93))))
                (finish-drag! art))
              (when (pressed? key-tab) (set-mode! art (if (eq? (room-art-mode art) 'paint) 'type 'paint)))
              (when (pressed? key-f2) (set-bar! art (if (room-art-bar art) #f "")))
              (when (or (pressed? key-tab) (pressed? key-f2))
                (let ((p (picture art)))
                  (set-picture! art (glide-to art p (picture-x p) (picture-y p)))))
              (unless shift?
                (when (pressed? 91) (travel! art history-rewind!))
                (when (pressed? 93) (travel! art history-forward!)))
              (use-mouse! art mouse painting? pressed? down?)
              (when (or (pressed? 32) (pair? (keep pressed? (letter-key-codes)))
                        (down? key-left) (down? key-right) (down? key-up) (down? key-down))
                (set-pointer-away! art #f))
              (unless (drag art) (glide! art dt down?))
              (cond ((room-art-bar art) (edit-bar! art sticky pressed? text))
                    ((painting?) (unless (drag art) (paint! art pressed? down?)))
                    (else (type! art sticky pressed? text)))))
        (set-held! art (if (and plain? (painting?)) (keep down? (letter-key-codes)) '()))))

    (define (room-art-state-summary art)
      (let ((p (picture art)) (number number->string))
        (string-append "mode=" (symbol->string (room-art-mode art))
                       " shape=" (symbol->string (shape art))
                       " marks=" (number (picture-count p))
                       " cursor=" (number (int (picture-x p))) "," (number (int (picture-y p)))
                       " history=" (number (room-art-history-cursor art)) "/" (number (room-art-history-count art))
                       " bar=" (if (room-art-bar art) "open" "closed"))))

    (define (room-art-tips art)
      (let* ((top (strip-top))
             (bottom (canvas-bottom art))
             (bar? (room-art-bar art))
             (paint? (eq? (room-art-mode art) 'paint))
             (painting-key (lambda (key) (and paint? (not bar?) key)))) ; elsewhere these keys type
        (define (capitalized word)
          (string-append (string (char-upcase (string-ref word 0))) (string-copy word 1)))
        (append
         (list (make-tip (list 0 header-height (km/width) (- bottom header-height)) "Paper"
                         (cond (bar? "Click to move the turtle.")
                               (paint? "Press here to paint.")
                               (else "Click where you want to write."))
                         (painting-key "A to Z"))
               (if paint?
                   (make-tip header-mode-rect "Type" "Write words on your picture." "Tab")
                   (make-tip header-mode-rect "Paint" "Go back to painting." "Tab")))
         (if bar?
             (list (make-tip (list 0 bottom (km/width) bar-height) "Turtle"
                             "Type forward 40 to make the turtle draw a line." "Enter"))
             '())
         (let loop ((names swatch-names) (i 0))
           (if (null? names)
               '()
               (let ((name (caar names)))
                 (cons (make-tip (swatch-hit-rect i top) (capitalized name)
                                 (string-append "Your color turns " name ".") (painting-key (cadar names)))
                       (loop (cdr names) (+ i 1))))))
         (list (make-tip (shape-button-rect top) "Shape" "Change the shape you paint." (painting-key "Space"))
               (make-tip (rewind-button-rect top) "Back" "Go back in time." "[")
               (make-tip (scrubber-hit-rect top) "Time" "Slide to see your picture at any time." #f)
               (make-tip (forward-button-rect top) "Forward" "Go forward in time." "]")))))

    ;;; Drawing

    ;; A five-pointed star is five overlapping triangles, each from a tip to the two inner corners beyond the middle.
    (define (star-triangles-for r)
      (let ((corner (lambda (degrees radius)
                      (list (* radius (cos (* radians degrees))) (* radius (sin (* radians degrees)))))))
        (map (lambda (tip)
               (append (corner tip (* 1.2 r))
                       (corner (+ tip 108) (* 0.4584 r))
                       (corner (+ tip 252) (* 0.4584 r))))
             '(270 342 54 126 198))))

    (define star-triangles (star-triangles-for stamp-radius))

    (define (draw-star x y color triangles)
      (for-each (lambda (t)
                  (apply km/triangle (+ x (list-ref t 0)) (+ y (list-ref t 1)) (+ x (list-ref t 2))
                         (+ y (list-ref t 3)) (+ x (list-ref t 4)) (+ y (list-ref t 5)) color))
                triangles))

    (define (draw-diamond x y r color)
      (apply km/triangle x (- y r) (+ x r) y (- x r) y color)
      (apply km/triangle x (+ y r) (+ x r) y (- x r) y color))

    (define (draw-shape shape x y color)
      (case shape
        ((tile) (apply km/rect (- x 20) (- y 20) 40 40 color))
        ((circle) (apply km/circle x y stamp-radius color))
        ((diamond) (draw-diamond x y (+ stamp-radius 3) color))
        (else (draw-star x y color star-triangles))))

    (define mini-star-triangles (star-triangles-for 8))

    (define (draw-mini-shape shape cx cy color)
      (case shape
        ((tile) (apply km/rect (- cx 7) (- cy 7) 14 14 color))
        ((circle) (apply km/circle cx cy 7 color))
        ((diamond) (draw-diamond cx cy 9 color))
        (else (draw-star cx cy color mini-star-triangles))))

    (define (draw-mark mark)
      (let ((kind (car mark)) (args (cdr mark)))
        (case kind
          ((text)
           (apply km/text (car args) (- (cadr args) (* 5/2 text-scale)) (- (list-ref args 2) (/ letter-height 2))
                  text-scale (list-ref args 3)))
          ((line)
           (apply km/line (car args) (cadr args) (list-ref args 2) (list-ref args 3) line-thickness (list-ref args 4)))
          ((stroke)
           (let ((x0 (car args)) (y0 (cadr args)) (x1 (list-ref args 2))
                 (y1 (list-ref args 3)) (color (list-ref args 4))
                 (r (/ brush-thickness 2)))
             (apply km/line x0 y0 x1 y1 brush-thickness color)
             (apply km/circle x0 y0 r color)
             (apply km/circle x1 y1 r color)))
          ((ring) (apply km/circle-lines (car args) (cadr args) (list-ref args 2) line-thickness (list-ref args 3)))
          (else (draw-shape kind (car args) (cadr args) (list-ref args 2))))))

    ;; The color of the next mark: the blend of the held keys, or else the color of the brush.
    (define (next-color art)
      (or (art-chord-color (held art)) (picture-color (picture art))))

    ;; The next mark as (shape x y color), or #f when it must not show. `covered?` is whether a menu is over the room.
    (define (room-art-preview art . covered?)
      (and (eq? (room-art-mode art) 'paint)
           (not (or (room-art-bar art) (drag art) (pointer-away? art) (and (pair? covered?) (car covered?))))
           (let ((p (picture art)))
             (list (shape art) (int (picture-x p)) (int (picture-y p)) (next-color art)))))

    ;; The corners of a shape around its middle, as (x y) in order.
    (define (shape-corners shape)
      (case shape
        ((tile) '((-20 -20) (20 -20) (20 20) (-20 20)))
        ((diamond) (let ((r (+ stamp-radius 3))) `((0 ,(- r)) (,r 0) (0 ,r) (,(- r) 0))))
        (else ; each tip, then the inner corner after it, which the triangle two tips on ends with
         (apply append (map (lambda (t after-next)
                              (list (list (car t) (cadr t)) (list (list-ref after-next 4) (list-ref after-next 5))))
                            star-triangles
                            (append (cddr star-triangles) (list (car star-triangles) (cadr star-triangles))))))))

    (define (draw-outline shape x y thickness color)
      (if (eq? shape 'circle)
          (apply km/circle-lines x y stamp-radius thickness color)
          (let* ((corners (shape-corners shape)) (first (car corners)))
            (let loop ((from first) (rest (cdr corners)))
              (let ((to (if (pair? rest) (car rest) first)))
                (apply km/line (+ x (car from)) (+ y (cadr from)) (+ x (car to)) (+ y (cadr to)) thickness color)
                (when (pair? rest) (loop to (cdr rest))))))))

    ;; A dark line inside a light one shows on any paint.
    (define (draw-preview shape x y color)
      (draw-shape shape x y (list (car color) (cadr color) (list-ref color 2) 150))
      (draw-outline shape x y 4 (qb-palette-color 'canvas-bg))
      (draw-outline shape x y 2 (qb-palette-color 'ink)))

    (define (draw-label text x y color) (apply km/text text x y 2 color))
    (define (label-width text) (* 12 (string-length text)))

    ;; A ring for the brush around the preview or a dot of its color, a small arm for the turtle, or a line under the
    ;; next letter.
    (define (draw-brush art preview)
      (let* ((p (picture art)) (x (picture-x p)) (y (picture-y p)) (ink (qb-palette-color 'ink)))
        (cond ((room-art-bar art)
               (let ((angle (* radians (picture-heading p))))
                 (apply km/circle x y 7 (picture-color p))
                 (apply km/circle-lines x y 8 2 ink)
                 (apply km/line x y (+ x (* 20 (cos angle))) (+ y (* 20 (sin angle))) 3 ink)))
              ((eq? (room-art-mode art) 'type)
               (apply km/rect (- x (/ letter-width 2)) (+ y (/ letter-height 2) 4) letter-width 3 (picture-color p)))
              (else
               (if preview
                   (apply draw-preview preview)
                   (apply km/circle x y (/ brush-thickness 2) (next-color art)))
               (apply km/circle-lines x y 30 2 ink)))))

    ;; Each held key over its color, then the blend: [G] + [B] = [ ]
    ;; ponytail: shows six keys at most; most keyboards cannot report more than that anyway.
    (define (draw-chord codes)
      (let* ((shown (if (> (length codes) 6) (take codes 6) codes))
             (width (+ 24 (* 60 (+ 1 (length shown)))))
             (left (/ (- (km/width) width) 2))
             (top (+ header-height 14))
             (ink (qb-palette-color 'ink)))
        (define (swatch x color) (apply km/rect x (+ top 8) 36 36 color))
        (qb-draw-pill left top width 52 "" (qb-palette-color 'panel-bg) ink)
        (let loop ((codes shown) (x (+ left 24)))
          (when (pair? codes)
            (let ((letter (string (char-upcase (integer->char (car codes))))))
              (swatch x (qb-key->color (car codes)))
              (qb-draw-pill (+ x 8) (+ top 14) 20 24 letter (qb-palette-color 'canvas-bg) ink)
              (draw-label (if (pair? (cdr codes)) "+" "=") (+ x 43) (+ top 19) ink)
              (loop (cdr codes) (+ x 60)))))
        (swatch (+ left 24 (* 60 (length shown))) (art-chord-color codes))))

    (define (draw-bar art)
      (let ((top (- (km/height) strip-height bar-height)) (bar (room-art-bar art)))
        (apply km/rect 0 top (km/width) bar-height (qb-palette-color 'panel-bg))
        (apply km/rect 0 top (km/width) 1 (qb-palette-color 'panel-border))
        (draw-label ">" 16 (+ top 15) (qb-palette-color 'accent-teal))
        (if (string=? bar "")
            (draw-label "forward 40   turn 90   color teal   circle 20   repeat 4 forward 40 turn 90   clear"
                        40 (+ top 15) (qb-palette-color 'muted-ink))
            (draw-label bar 40 (+ top 15) (qb-palette-color 'ink)))
        (apply km/rect (+ 40 (label-width bar)) (+ top 32) 10 2 (qb-palette-color 'accent-teal))))

    ;; Palette swatches, shape icon button, and Time Travel scrubber.
    (define (draw-strip art)
      (let* ((top (strip-top))
             (cursor (room-art-history-cursor art))
             (last (- (room-art-history-count art) 1))
             (ratio (if (> last 0) (/ cursor last) 0))
             (label (string-append (number->string cursor) " / " (number->string last)))
             (message (or (room-art-message art) ""))
             (bar-x (strip-bar-x))
             (bar-w (strip-bar-width))
             (shape-rect (shape-button-rect top))
             (rewind-rect (rewind-button-rect top))
             (forward-rect (forward-button-rect top))
             (active-color (picture-color (picture art)))
             (canvas-bg (qb-palette-color 'canvas-bg))
             (border (qb-palette-color 'panel-border))
             (ink (qb-palette-color 'ink))
             (thumb-x (+ bar-x (* bar-w ratio))))
        (apply km/rect 0 top (km/width) strip-height (qb-palette-color 'panel-bg))
        (apply km/rect 0 top (km/width) 1 border)
        (let loop ((colors swatch-colors) (i 0))
          (when (pair? colors)
            (let ((sx (+ swatch-left (* i swatch-step)))
                  (sy (+ top 8))
                  (c (car colors)))
              (apply km/rect sx sy swatch-size swatch-size c)
              (when (equal? c active-color)
                (apply km/rect-lines (- sx 1) (- sy 1) (+ swatch-size 2) (+ swatch-size 2) 1 canvas-bg)
                (apply km/rect-lines (- sx 3) (- sy 3) (+ swatch-size 6) (+ swatch-size 6) 2 ink))
              (loop (cdr colors) (+ i 1)))))
        (apply km/rect (car shape-rect) (cadr shape-rect) (list-ref shape-rect 2) (list-ref shape-rect 3) canvas-bg)
        (apply km/rect-lines (car shape-rect) (cadr shape-rect) (list-ref shape-rect 2) (list-ref shape-rect 3) 1 border)
        (draw-mini-shape (shape art) (+ (car shape-rect) 15) (+ (cadr shape-rect) 15) active-color)
        (apply km/rect (car rewind-rect) (cadr rewind-rect) (list-ref rewind-rect 2) (list-ref rewind-rect 3) canvas-bg)
        (apply km/rect-lines (car rewind-rect) (cadr rewind-rect) (list-ref rewind-rect 2) (list-ref rewind-rect 3) 1 border)
        (draw-label "[" (+ (car rewind-rect) 9) (+ (cadr rewind-rect) 8) ink)
        (apply km/rect bar-x (+ top 16) bar-w 8 border)
        (when (> last 0)
          (apply km/rect bar-x (+ top 16) (* bar-w ratio) 8 (qb-palette-color 'accent-sage)))
        (apply km/circle thumb-x (+ top 20) 8 (qb-palette-color 'accent-teal))
        (apply km/circle-lines thumb-x (+ top 20) 8 2 ink)
        (apply km/rect (car forward-rect) (cadr forward-rect) (list-ref forward-rect 2) (list-ref forward-rect 3) canvas-bg)
        (apply km/rect-lines (car forward-rect) (cadr forward-rect) (list-ref forward-rect 2) (list-ref forward-rect 3) 1 border)
        (draw-label "]" (+ (car forward-rect) 9) (+ (cadr forward-rect) 8) ink)
        (draw-label label (+ (car forward-rect) 40) (+ top 13) (qb-palette-color 'muted-ink))
        (draw-label message (- (km/width) 16 (label-width message)) (+ top 13) ink)))

    ;; `covered?` is whether a menu will be drawn over the room.
    (define (room-art-draw art . covered?)
      (apply km/clear (qb-palette-color 'canvas-bg))
      (km/push-clip 0 header-height (km/width) (- (km/height) header-height strip-height))
      (for-each draw-mark (reverse (room-art-marks art)))
      (draw-brush art (apply room-art-preview art covered?))
      (km/pop-clip)
      (when (> (length (held art)) 1) (draw-chord (held art)))
      (when (room-art-bar art) (draw-bar art))
      (draw-strip art)
      (qb-draw-room-header "Art" (if (eq? (room-art-mode art) 'paint) "Paint" "Type")
                           "Drag: paint  Right-click: shape  Tab: type  F2: turtle  [ ]: time  Esc: rooms"))))
