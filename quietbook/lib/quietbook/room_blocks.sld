;;; (quietbook room-blocks) — snap blocks together, watch the Scheme they make, and run it.
;;;
;;; Everything that can be clicked is a target, (x y width height action argument ...), with one of these actions:
;;;   (palette type) (block row) (nudge direction) (run) (starter) (view) (graduate)
;;; Clicks and drawing both use the list of targets, so they always agree.
(define-library (quietbook room-blocks)
  (export room-blocks-init room-blocks-update! room-blocks-draw room-blocks-state-summary
          room-blocks-take-graduate-code! room-blocks-blocks room-blocks-code room-blocks-targets
          room-blocks-history-cursor room-blocks-history-count)
  (import (scheme base)
          (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input) (quietbook history)
          (quietbook blocks-compiler))
  (begin
    (define max-steps 200)
    ;; The compiler, the evaluator, and the drawing all recurse, so a kid leaning on Enter must not nest without end.
    (define max-blocks 120)
    (define max-depth 8)

    ;; One step of history. Never changed after it is made.
    (define-record-type <program>
      (make-program starter blocks selected)
      program?
      (starter program-starter) ; its place in (block-starters)
      (blocks program-blocks)
      (selected program-selected)) ; a row of (block-flatten blocks), or 0 when there are none

    ;; `rows` and `code` are made from the program once for each change, rather than on every frame.
    ;; `scroll` is the first row on screen. `ran` is the code that ran last, or #f.
    (define-record-type <room>
      (make-room history starter rows code selected scroll focus palette view ran run? handoff)
      room?
      (history history)
      (starter starter set-starter!)
      (rows rows set-rows!)
      (code room-blocks-code set-code!)
      (selected selected set-selected!)
      (scroll scroll set-scroll!)
      (focus focus set-focus!)
      (palette palette set-palette!) ; the highlighted place in palette-types
      (view view set-view!)
      (ran ran set-ran!)
      (run? run? set-run!) ; whether to run at the end of this frame
      (handoff handoff set-handoff!))

    (define (starter-program n) (make-program n (list-ref (list-ref (block-starters) n) 2) 0))

    ;; The first program runs on the first update, so that there is something to look at.
    (define (room-blocks-init)
      (let* ((program (starter-program 0))
             (room (make-room (history-new program max-steps) 0 '() "" 0 0 'stack 0 'split #f #t #f)))
        (show! room program)
        room))

    (define (room-blocks-blocks room) (program-blocks (history-current (history room))))
    (define (room-blocks-history-cursor room) (history-cursor (history room)))
    (define (room-blocks-history-count room) (history-count (history room)))
    (define (starter-name room) (car (list-ref (block-starters) (starter room))))
    (define (clamp n low high) (max low (min high n)))

    ;;; Editing

    (define (show! room program)
      (set-starter! room (program-starter program))
      (set-rows! room (block-flatten (program-blocks program)))
      (set-code! room (blocks->scheme-string (program-blocks program)))
      (select! room (program-selected program)))

    (define (select! room row)
      (let ((row (clamp row 0 (max 0 (- (length (rows room)) 1)))))
        (set-selected! room row)
        (set-scroll! room (clamp (scroll room) (- row (- (visible-rows) 1)) row))))

    (define (commit! room program)
      (history-push! (history room) program)
      (show! room program))

    ;; The path of the selected block, or #f when there are none.
    (define (selected-path room)
      (and (pair? (rows room)) (car (list-ref (rows room) (selected room)))))

    (define (path->row blocks path)
      (let loop ((rows (block-flatten blocks)) (row 0))
        (cond ((null? rows) 0)
              ((equal? (car (car rows)) path) row)
              (else (loop (cdr rows) (+ row 1))))))

    ;; A path with its last number changed by n.
    (define (path+ path n)
      (if (null? (cdr path)) (list (+ (car path) n)) (cons (car path) (path+ (cdr path) n))))

    ;; Does nothing when `blocks` is what is already there, so that no step of Time Travel looks like nothing happened.
    (define (edit! room blocks row)
      (unless (equal? blocks (room-blocks-blocks room))
        (commit! room (make-program (starter room) blocks row))))

    (define (tweak! room direction)
      (edit! room (blocks-tweak-param (room-blocks-blocks room) (selected room) direction) (selected room)))

    (define (delete! room)
      (edit! room (blocks-delete (room-blocks-blocks room) (selected room)) (selected room)))

    (define (move! room mover direction)
      (let ((path (selected-path room)))
        (when path
          (let ((blocks (mover (room-blocks-blocks room) path)))
            (edit! room blocks (path->row blocks (path+ path direction)))))))

    ;; The path into the first empty body of a repeat or if-gate, or #f.
    (define (empty-body row)
      (let ((path (car row)) (node (list-ref row 2)))
        (and (memq (car node) '(repeat if-gate))
             (< (cadr row) max-depth)
             (let loop ((bodies (cddr node)) (body 0))
               (cond ((null? bodies) #f)
                     ((null? (car bodies)) (append path (list body 0)))
                     (else (loop (cdr bodies) (+ body 1))))))))

    (define (holder-of path) (reverse (cdr (reverse path))))

    ;; The path just after the last block in the same body as the one at `path`.
    (define (end-of-body room path)
      (let loop ((rows (rows room)) (end path))
        (cond ((null? rows) (path+ end 1))
              ((equal? (holder-of (car (car rows))) (holder-of path)) (loop (cdr rows) (car (car rows))))
              (else (loop (cdr rows) end)))))

    ;; Adds a block and selects it. It goes into the selected block if that has an empty body. Otherwise it goes beside
    ;; the selected block: right after it, or with at-end? after all of its neighbors.
    (define (add! room type at-end?)
      (when (< (length (rows room)) max-blocks)
        (let* ((path (selected-path room))
               (place (cond ((not path) '(0))
                            ((empty-body (list-ref (rows room) (selected room))))
                            (at-end? (end-of-body room path))
                            (else (path+ path 1))))
               (blocks (blocks-insert (room-blocks-blocks room) place (block-default-node type))))
          (edit! room blocks (path->row blocks place)))))

    ;;; Actions

    (define (next-starter! room)
      (commit! room (starter-program (modulo (+ (starter room) 1) (length (block-starters)))))
      (set-run! room #t))

    (define (next-view! room)
      (set-view! room (case (view room) ((split) 'code) ((code) 'canvas) (else 'split))))

    (define (graduate! room) (set-handoff! room (room-blocks-code room)))

    ;; The compiled code, once after each time the kid opens it in the Scheme room. Otherwise #f.
    (define (room-blocks-take-graduate-code! room)
      (let ((code (handoff room)))
        (set-handoff! room #f)
        code))

    (define (act! room action)
      (case (car action)
        ((palette)
         (set-focus! room 'palette)
         (set-palette! room (- (length palette-types) (length (memq (cadr action) palette-types))))
         (add! room (cadr action) #t))
        ((block)
         (set-focus! room 'stack)
         (select! room (cadr action)))
        ((nudge) (tweak! room (cadr action)))
        ((run) (set-run! room #t))
        ((starter) (next-starter! room))
        ((view) (next-view! room))
        (else (graduate! room))))

    ;;; Layout, in pixels

    (define gap 12)
    (define top (+ 48 gap))
    (define row-height 36)
    (define button-height 36)
    (define indent 28)
    (define nudge-size 28)

    (define (pane-height) (- (km/height) top gap))
    (define (palette-width) (* 0.2 (km/width)))
    (define (stack-left) (+ gap (palette-width) gap))
    (define (stack-width) (* 0.34 (km/width)))
    (define (right-left) (+ (stack-left) (stack-width) gap))
    (define (right-width) (- (km/width) (right-left) gap))
    (define (right-height) (- (pane-height) (* 2 button-height) (* 2 gap)))
    (define (visible-rows) (max 1 (exact (floor (/ (- (pane-height) (* 2 gap)) row-height)))))

    (define categories (block-palette-categories))
    (define palette-types (apply append (map (lambda (category) (list-ref category 3)) categories)))
    (define category-colors
      (map (lambda (category) (cons (car category) (qb-hex->color (list-ref category 2)))) categories))
    (define (type-color type) (cdr (assq (block-category type) category-colors)))

    ;; Each category takes one line for its name and one for each block. They shrink to fit a short screen.
    (define (palette-line-height)
      (min 34 (/ (- (pane-height) gap) (+ (length categories) (length palette-types)))))

    (define (palette-targets)
      (let ((line (palette-line-height)))
        (let each-category ((rest categories) (y (+ top (/ gap 2))))
          (if (null? rest)
              '()
              (let each-type ((types (list-ref (car rest) 3)) (y (+ y line)))
                (if (null? types)
                    (each-category (cdr rest) y)
                    (cons (list (* 2 gap) y (- (palette-width) (* 2 gap)) (- line 3) 'palette (car types))
                          (each-type (cdr types) (+ y line)))))))))

    (define (tweakable? node)
      (let ((blocks (list node)))
        (not (and (equal? (blocks-tweak-param blocks 0 1) blocks) (equal? (blocks-tweak-param blocks 0 -1) blocks)))))

    (define (stack-targets room)
      (let* ((nudge-left (- (+ (stack-left) (stack-width)) (* 2 (+ nudge-size 4)) 4))
             (end (min (length (rows room)) (+ (scroll room) (visible-rows)))))
        (let loop ((row (scroll room)) (y (+ top gap)))
          (if (>= row end)
              '()
              (let* ((entry (list-ref (rows room) row))
                     (x (+ (stack-left) gap (* indent (cadr entry))))
                     (rest (cons (list x y (- nudge-left x 6) (- row-height 3) 'block row)
                                 (loop (+ row 1) (+ y row-height)))))
                (if (and (= row (selected room)) (tweakable? (list-ref entry 2)))
                    (cons (list nudge-left (+ y 3) nudge-size nudge-size 'nudge -1)
                          (cons (list (+ nudge-left nudge-size 4) (+ y 3) nudge-size nudge-size 'nudge 1) rest))
                    rest))))))

    (define (button-targets)
      (let* ((width (/ (- (right-width) gap) 2))
             (left (right-left))
             (right (+ left width gap))
             (lower (- (km/height) gap button-height))
             (upper (- lower gap button-height)))
        (list (list left upper width button-height 'run)
              (list right upper width button-height 'starter)
              (list left lower width button-height 'view)
              (list right lower width button-height 'graduate))))

    (define (room-blocks-targets room) (append (palette-targets) (stack-targets room) (button-targets)))

    (define (target-at targets x y)
      (cond ((null? targets) #f)
            ((let ((t (car targets)))
               (and (<= (car t) x) (< x (+ (car t) (list-ref t 2))) (<= (cadr t) y) (< y (+ (cadr t) (list-ref t 3)))))
             (car targets))
            (else (target-at (cdr targets) x y))))

    ;;; One frame

    (define (mouse-click) (and (km/mouse-pressed? 0) (cons (km/mouse-x) (km/mouse-y))))

    ;; The wheel scrolls the stack without changing the selected block.
    (define (scroll-stack! room amount)
      (unless (= amount 0)
        (set-scroll! room (clamp (- (scroll room) (if (> amount 0) 1 -1))
                                 0 (max 0 (- (length (rows room)) (visible-rows)))))))

    ;; `sticky` must already be updated for this frame. Tests can pass the key codes pressed this frame, the modifier
    ;; bits, and where the mouse was clicked, (x . y) or #f.
    (define (room-blocks-update! room dt sticky . input)
      (let* ((test? (pair? input))
             (pressed? (if test? (lambda (code) (memv code (car input))) km/key-pressed?))
             (mods (if test? (cadr input) (km/mods)))
             (click (if test? (list-ref input 2) (mouse-click)))
             (in-palette? (eq? (focus room) 'palette)))
        (define (key? ch) (pressed? (char->integer ch)))
        (define (vertical! mover direction)
          (cond ((or (odd? mods) (sticky-shift-consume! sticky)) (move! room mover direction))
                (in-palette?
                 (set-palette! room (clamp (+ (palette room) direction) 0 (- (length palette-types) 1))))
                (else (select! room (+ (selected room) direction)))))
        (unless test? (scroll-stack! room (km/scroll-y)))
        (when (<= mods mod-shift) ; no Ctrl, Alt, or Gui
          (when (pressed? key-up) (vertical! blocks-move-up -1))
          (when (pressed? key-down) (vertical! blocks-move-down 1))
          (when (pressed? key-left) (tweak! room -1))
          (when (pressed? key-right) (tweak! room 1))
          (when (or (pressed? key-enter) (key? #\a))
            (if in-palette?
                (add! room (list-ref palette-types (palette room)) #f)
                (add! room (car palette-types) #t)))
          (when (or (pressed? key-backspace) (pressed? key-delete)) (delete! room))
          (when (key? #\p) (set-focus! room (if in-palette? 'stack 'palette)))
          (unless (odd? mods)
            (when (key? #\[) (show! room (history-rewind! (history room))))
            (when (key? #\]) (show! room (history-forward! (history room)))))
          (when (pressed? key-f2) (next-starter! room))
          (when (pressed? key-tab) (next-view! room))
          (when (or (key? #\r) (pressed? key-f5)) (set-run! room #t))
          (when (key? #\e) (graduate! room)))
        (when click
          (let ((target (target-at (room-blocks-targets room) (car click) (cdr click))))
            (when target (act! room (list-tail target 4)))))
        (when (run? room)
          (set-run! room #f)
          (qb/sandbox-run! (room-blocks-code room) #t)
          (set-ran! room (room-blocks-code room)))))

    (define (result key) (cdr (assq key (qb/sandbox-result))))

    (define (room-blocks-state-summary room)
      `((starter-name . ,(starter-name room))
        (block-count . ,(length (rows room)))
        (selected-index . ,(selected room))
        (focus-pane . ,(focus room))
        (right-view . ,(view room))
        (running? . ,(or (run? room) (result 'pending?)))))

    ;;; Drawing

    (define ink (qb-palette-color 'ink))
    (define muted (qb-palette-color 'muted-ink))
    (define paper (qb-palette-color 'canvas-bg))
    (define panel (qb-palette-color 'panel-bg))
    (define border (qb-palette-color 'panel-border))

    ;; Text that shrinks to fit a width, down to the smallest size that can be read.
    (define (draw-text text x y width color)
      (apply km/text text x y (clamp (/ width (max 1 (* 6 (string-length text)))) 1 2) color))

    (define (draw-panel x y w h fill active?)
      (apply km/rect x y w h fill)
      (apply km/rect-lines x y w h (if active? 2 1) (if active? (qb-palette-color 'accent-teal) border)))

    (define (draw-category-names)
      (let ((line (palette-line-height)))
        (let loop ((rest categories) (y (+ top (/ gap 2))))
          (when (pair? rest)
            (draw-text (cadr (car rest)) (* 2 gap) (+ y (/ (- line 14) 2)) (- (palette-width) (* 2 gap))
                       (cdr (assq (car (car rest)) category-colors)))
            (loop (cdr rest) (+ y (* line (+ 1 (length (list-ref (car rest) 3))))))))))

    ;; A block, with a tab below that fits the notch at the top of the next one.
    (define (draw-block room x y w h row)
      (let* ((entry (list-ref (rows room) row))
             (path (car entry))
             (node (list-ref entry 2))
             (color (type-color (car node)))
             (chosen? (= row (selected room))))
        (apply km/rect x y w h color)
        (apply km/rect (+ x 14) y 16 3 panel)
        (apply km/rect (+ x 15) (+ y h) 14 3 color)
        (apply km/rect-lines x y w h (if chosen? 3 1) (if chosen? ink border))
        (when (and (pair? (cdr path)) (equal? (list-tail path (- (length path) 2)) '(1 0)))
          (apply km/text "else" (- x 26) (+ y 13) 1 ink))
        (draw-text (block-label node) (+ x 12) (+ y 10) (- w 20) paper)))

    (define (button-text action)
      (case action
        ((run) "Run (R)")
        ((starter) "Starter (F2)")
        ((view) "Code/Canvas (Tab)")
        (else "Open in Scheme (E)")))

    (define (draw-target room x y w h action . args)
      (case action
        ((palette)
         (apply km/rect x y w h (type-color (car args)))
         (when (eq? (car args) (list-ref palette-types (palette room)))
           (apply km/rect-lines x y w h (if (eq? (focus room) 'palette) 3 1) ink))
         (draw-text (block-label (block-default-node (car args))) (+ x 10) (+ y (/ (- h 14) 2)) (- w 16) paper))
        ((block) (apply draw-block room x y w h args))
        ((nudge) (qb-draw-pill x y w h (if (= (car args) 1) ">" "<") paper ink))
        (else
         (qb-draw-pill x y w h (button-text action)
                       (qb-palette-color (case action
                                           ((run) 'accent-teal)
                                           ((graduate) 'accent-plum)
                                           (else 'muted-ink)))
                       paper))))

    (define (split-lines text)
      (let loop ((chars (string->list text)) (line '()) (lines '()))
        (cond ((null? chars) (reverse (if (null? line) lines (cons (list->string (reverse line)) lines))))
              ((char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) lines)))
              (else (loop (cdr chars) (cons (car chars) line) lines)))))

    ;; ponytail: long programs shrink to fit and are then cut off; the Scheme room shows all of the code.
    (define (draw-code room x y w h)
      (let* ((lines (split-lines (room-blocks-code room)))
             (longest (apply max 1 (map string-length lines)))
             (scale (clamp (min (/ (- w (* 2 gap)) (* 6 longest)) (/ (- h (* 2 gap)) (* 10 (length lines)))) 1 2)))
        (draw-panel x y w h panel #f)
        (km/push-clip x y w h)
        (let loop ((lines lines) (line-y (+ y gap)))
          (when (and (pair? lines) (< line-y (+ y h)))
            (apply km/text (car lines) (+ x gap) line-y scale ink)
            (loop (cdr lines) (+ line-y (* 10 scale)))))
        (km/pop-clip)))

    ;; The edges of everything the turtle drew, (left top right bottom), always with the middle of its world.
    (define (drawing-edges ops)
      (let loop ((ops ops) (left -10) (top -10) (right 10) (bottom 10))
        (if (null? ops)
            (list left top right bottom)
            (let* ((op (cdr (car ops)))
                   (x0 (car op)) (y0 (cadr op)) (x1 (list-ref op 2)) (y1 (list-ref op 3)) (r (list-ref op 4)))
              (loop (cdr ops) (min left (- x0 r) x1) (min top (- y0 r) y1)
                    (max right (+ x0 r) x1) (max bottom (+ y0 r) y1))))))

    ;; Scales the whole drawing to fit, but never makes a small one more than twice as big.
    (define (draw-turtle ops x y w h)
      (let* ((edges (drawing-edges ops))
             (left (car edges)) (top (cadr edges)) (right (list-ref edges 2)) (bottom (list-ref edges 3))
             (scale (min 2 (/ (max 1 (- w (* 2 gap))) (- right left)) (/ (max 1 (- h (* 2 gap))) (- bottom top))))
             (dx (- (+ x (/ w 2)) (* scale (/ (+ left right) 2))))
             (dy (- (+ y (/ h 2)) (* scale (/ (+ top bottom) 2)))))
        (for-each
         (lambda (op)
           (let ((x0 (+ dx (* scale (list-ref op 1)))) (y0 (+ dy (* scale (list-ref op 2))))
                 (r (* scale (list-ref op 5))) (thick (max 1 (* scale (list-ref op 6)))) (color (list-tail op 7)))
             (case (car op)
               ((line)
                (apply km/line x0 y0 (+ dx (* scale (list-ref op 3))) (+ dy (* scale (list-ref op 4))) thick color))
               ((dot) (apply km/circle x0 y0 r color))
               (else (apply km/circle-lines x0 y0 r thick color)))))
         ops)))

    (define lamp-width 108)
    (define lamp-height 28)

    ;; A light for each gate, with the number that the gate blocks call it by.
    (define (draw-lamps gates x y per-row)
      (let loop ((gates gates) (n 0))
        (when (pair? gates)
          (let ((gate (car gates))
                (left (+ x (* lamp-width (modulo n per-row))))
                (middle (+ y (* lamp-height (quotient n per-row)) (/ lamp-height 2))))
            (apply km/circle (+ left 10) middle 8 (if (list-ref gate 4) (qb-palette-color 'accent-ochre) border))
            (apply km/circle-lines (+ left 10) middle 8 1 muted)
            (draw-text (string-append (number->string (car gate)) " " (cadr gate)) (+ left 24) (- middle 6)
                       (- lamp-width 28) ink)
            (loop (cdr gates) (+ n 1))))))

    (define (status-line room)
      (let ((status (qb/sandbox-result)))
        (define (get key) (cdr (assq key status)))
        (cond ((get 'pending?) "Running...")
              ((not (equal? (ran room) (room-blocks-code room))) "Press R to run your blocks")
              ((not (get 'ok?)) (get 'error))
              ((get 'truncated-draw?) "That is a lot of drawing! Here is the first part")
              ((get 'truncated-audio?) "That is a lot of sound! Here is the first part")
              (else "Done"))))

    (define (draw-canvas room x y w h)
      (let* ((gates (qb/sandbox-logic-state))
             (per-row (max 1 (exact (floor (/ (- w (* 2 gap)) lamp-width)))))
             (lamps (* lamp-height (quotient (+ (length gates) per-row -1) per-row)))
             (status-y (- (+ y h) 26)))
        (draw-panel x y w h paper #f)
        (km/push-clip x y w h)
        (draw-turtle (qb/sandbox-turtle-ops) x y w (max 40 (- h 30 lamps)))
        (draw-lamps gates (+ x gap) (max (+ y 4) (- status-y lamps 4)) per-row)
        (draw-text (status-line room) (+ x gap) (+ status-y 4) (- w (* 2 gap)) muted)
        (km/pop-clip)))

    (define (draw-right room)
      (let* ((x (right-left)) (w (right-width)) (h (right-height)) (half (/ (- h gap) 2)))
        (case (view room)
          ((code) (draw-code room x top w h))
          ((canvas) (draw-canvas room x top w h))
          (else
           (draw-canvas room x top w half)
           (draw-code room x (+ top half gap) w half)))))

    (define (room-blocks-draw room)
      (apply km/clear paper)
      (draw-panel gap top (palette-width) (pane-height) panel (eq? (focus room) 'palette))
      (draw-panel (stack-left) top (stack-width) (pane-height) panel (eq? (focus room) 'stack))
      (draw-category-names)
      (when (null? (rows room))
        (draw-text "Press A to add a block" (+ (stack-left) gap) (+ top gap 10) (- (stack-width) (* 2 gap)) muted))
      (for-each (lambda (target) (apply draw-target room target)) (room-blocks-targets room))
      (draw-right room)
      (qb-draw-room-header "Blocks" (starter-name room)
                           "P: palette  Arrows: change  [ ]: time  Esc: rooms"))))
