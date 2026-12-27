;;; (quietbook room-logic) — a gate lab on summa's Simplogic: seven circuits, switches to flip, palette editing, and a live waveform.
;;; Simplogic simulates, routes, and draws. This room handles circuits, interactive editing, palette placement, the camera,
;;; and the Program panel for a memory. (quietbook logic-programs) knows what the words in PROG-ROM mean.
(define-library (quietbook room-logic)
  (export room-logic-init room-logic-update! room-logic-draw room-logic-state-summary room-logic-tips room-logic-circuit
          room-logic-world->screen room-logic-targets room-logic-tool room-logic-selected-node
          room-logic-selected-wire room-logic-hover-pin room-logic-hover-wire room-logic-hover-handle
          room-logic-editing? room-logic-set-profile! room-logic-open! room-logic-refresh!)
  (import (scheme base) (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input)
          (quietbook logic-programs) (quietbook tooltip) (simplogic kernel) (simplogic routing) (simplogic canvas))
  (begin
    ;;; Parts. Sizes and pin places match simplogic_canvas.c, which does not share them with Scheme.

    (define grid 20.0)
    (define gate-kinds '(AND OR NAND NOR XOR XNOR))
    (define palette-kinds '(INPUT OUTPUT NOT AND OR XOR NAND CLOCK))
    (define drag-threshold-sq 25.0) ; 5 px squared

    ;; A kind's place in this list is its code in simplogic_canvas.c.
    (define kind-codes
      '(INPUT CLOCK OUTPUT DELAY NOT BUFFER AND OR NAND NOR XOR XNOR MUX2 MUX4 DEC2 DEC3 RAM DFF IC))
    (define (kind->code kind) (- (length kind-codes) (length (memq kind kind-codes))))

    (define (kind-width kind)
      (case kind
        ((MUX2 MUX4 DEC2) 100.0)
        ((DEC3) 120.0)
        ((RAM) 180.0)
        ((IC) (ic-node-width))
        (else 80.0)))

    (define (kind-height kind)
      (case kind
        ((INPUT CLOCK OUTPUT DELAY NOT BUFFER) 40.0)
        ((AND OR NAND NOR XOR XNOR DFF MUX2) 80.0)
        ((DEC2) 100.0)
        ((MUX4) 140.0)
        ((DEC3) 180.0)
        ((RAM) 560.0)
        ((IC) (ic-node-height 2 2))
        (else 80.0)))

    (define (node-width n) (kind-width (node-kind n)))
    (define (node-height n)
      (case (node-kind n)
        ((RAM) (+ 60.0 (* 20.0 (max (node-input-count n) (node-output-count n)))))
        ((IC) (ic-node-height (node-input-count n) (node-output-count n)))
        (else (kind-height (node-kind n)))))

    ;; Matches simplogic_canvas.c for all node kinds so dragging re-routes wires accurately.
    (define (in-pin n pin)
      (let ((kind (node-kind n)))
        (cons (node-x n)
              (+ (node-y n)
                 (cond ((or (memq kind gate-kinds) (eq? kind 'DFF)) (+ 20.0 (* 40.0 pin)))
                       ((memq kind '(MUX2 MUX4)) (* 20.0 (+ pin 1)))
                       ((eq? kind 'DEC2) (list-ref '(20.0 40.0 80.0) pin))
                       ((eq? kind 'DEC3) (if (< pin 3) (* 20.0 (+ pin 1)) 140.0))
                       ((memq kind '(RAM IC)) (+ 40.0 (* 20.0 pin)))
                       (else 20.0))))))

    (define (out-pin n pin)
      (let ((kind (node-kind n)))
        (cons (+ (node-x n) (node-width n))
              (+ (node-y n)
                 (cond ((or (memq kind gate-kinds) (eq? kind 'MUX2)) 40.0)
                       ((eq? kind 'DFF) (+ 20.0 (* 40.0 pin)))
                       ((eq? kind 'MUX4) 80.0)
                       ((memq kind '(DEC2 DEC3)) (* 20.0 (+ pin 1)))
                       ((memq kind '(RAM IC)) (+ 40.0 (* 20.0 pin)))
                       (else 20.0))))))

    ;; How many outputs in the same column come before this one. Each gets its own lane for its upright stretch, because
    ;; the routes from wire-auto-route would lie on top of each other.
    (define (lane c n pin)
      (let loop ((nodes (circuit-nodes c)) (count pin))
        (cond ((eq? (car nodes) n) count)
              ((= (node-x (car nodes)) (node-x n)) (loop (cdr nodes) (+ count 1)))
              (else (loop (cdr nodes) count)))))

    (define (route from to lane)
      (let ((pts (wire-auto-route (car from) (cdr from) (car to) (cdr to) grid)))
        (case (length pts)
          ((4) (let ((lanes (max 1 (- (exact (floor (/ (- (car to) (car from)) grid))) 1))))
                 (wire-drag-handle pts 1 (+ (car from) (* grid (+ 1 (modulo lane lanes)))) grid)))
          ;; A wire that goes back to the left: move its last upright stretch.
          ((6) (wire-drag-handle pts 3 (- (car (list-ref pts 3)) (* grid lane)) grid))
          (else pts))))

    (define (fresh-route c w)
      (let ((from (circuit-find-node c (wire-from-node w))) (pin (wire-from-pin w)))
        (route (out-pin from pin)
               (in-pin (circuit-find-node c (wire-to-node w)) (wire-to-pin w))
               (lane c from pin))))

    (define (route-wires! c)
      (for-each (lambda (w)
                  (unless (wire-strictly-orthogonal? (wire-points w))
                    (circuit-set-wire-points! c (wire-id w) (fresh-route c w))))
                (circuit-wires c)))

    ;; Moves the ends of a node's wires to its pins and keeps the rest of their shape. `shapes` lists the
    ;; (wire-id . points) from before the move, because a wire loses its corners on the way through a straight line.
    (define (follow-node! c nid shapes)
      (for-each (lambda (w)
                  (let ((from (out-pin (circuit-find-node c (wire-from-node w)) (wire-from-pin w)))
                        (to (in-pin (circuit-find-node c (wire-to-node w)) (wire-to-pin w)))
                        (shape (assv (wire-id w) shapes)))
                    (circuit-set-wire-points! c (wire-id w)
                                              (wire-update-endpoints (if shape (cdr shape) (wire-points w))
                                                                     (car from) (cdr from) (car to) (cdr to)))))
                (circuit-node-connected-wires c nid)))

    (define (wire-shapes wires) (map (lambda (w) (cons (wire-id w) (wire-points w))) wires))

    ;;; Circuits

    (define (light-switch)
      (let* ((c (make-circuit))
             (a (circuit-add-node! c 'INPUT 60.0 80.0 "SWITCH A"))
             (b (circuit-add-node! c 'INPUT 60.0 220.0 "SWITCH B"))
             (not-gate (circuit-add-node! c 'NOT 260.0 60.0 "NOT"))
             (and-gate (circuit-add-node! c 'AND 260.0 140.0 "AND"))
             (or-gate (circuit-add-node! c 'OR 260.0 260.0 "OR"))
             (not-light (circuit-add-node! c 'OUTPUT 460.0 60.0 "NOT A"))
             (and-light (circuit-add-node! c 'OUTPUT 460.0 160.0 "A AND B"))
             (or-light (circuit-add-node! c 'OUTPUT 460.0 280.0 "A OR B")))
        (for-each (lambda (from to pin) (circuit-add-wire! c from 0 to pin))
                  (list a a b a b not-gate and-gate or-gate)
                  (list not-gate and-gate and-gate or-gate or-gate not-light and-light or-light)
                  '(0 0 1 0 1 0 0 0))
        (circuit-settle! c 16)
        (circuit-reset-tick! c)
        c))

    ;; (name make running? about). The ones that start running have a beat of their own.
    (define presets
      (list (list "Light Switch" light-switch #f "Flip switches to turn on lights.")
            (list "Half Adder" preset-half-adder #f "Add two switches together.")
            (list "SR Latch" preset-sr-latch #f "Make a circuit remember.")
            (list "Blinking Oscillator" preset-repeater-oscillator #t "Watch a light blink by itself.")
            (list "MUX 4:1" preset-mux4 #f "Choose which of 4 wires gets through.")
            (list "Decoder 2:4" preset-decoder24 #f "Use two switches to pick one of 4 lights.")
            (list "16-Bit Computer" preset-16bit-computer #t "See a little computer run a program.")))

    ;;; State

    (define ticks-per-second 4)
    (define max-frame-ticks 4)
    (define max-added 40)
    (define max-name 16) ; characters
    (define double-click-seconds 0.4)

    ;; The name being typed for part `id`. `n-held?` is whether the N that opened it is still down. Never changed after
    ;; it is made.
    (define-record-type <naming>
      (make-naming id text at all? n-held?)
      naming?
      (id naming-id)
      (text naming-text)
      (at naming-at) ; the character that the caret is before
      (all? naming-all?) ; whether all of the text is selected
      (n-held? naming-n-held?))

    ;; What is being typed in the panel: `kind` is number, word, or name. Never changed after it is made.
    (define-record-type <entry>
      (make-entry kind text at all?)
      entry?
      (kind entry-kind)
      (text entry-text)
      (at entry-at)
      (all? entry-all?))

    ;; The Program panel, for memory `id`. It shows the words of the memory, or the programs to load if `loading?`.
    ;; `word` and `choice` are the selected rows of those two lists, and `first` is the first row that shows.
    ;; `saved` has the names of the kid's programs. `name` is the one that the words came from or went to, or #f, and
    ;; `replacing` is the one that the next Enter replaces, or #f.
    (define-record-type <panel>
      (make-panel id loading? word choice first binary? entry message saved name replacing)
      panel?
      (id panel-id)
      (loading? panel-loading? set-panel-loading!)
      (word panel-word set-panel-word!)
      (choice panel-choice set-panel-choice!)
      (first panel-first set-panel-first!)
      (binary? panel-binary? set-panel-binary!)
      (entry panel-entry set-panel-entry!) ; or #f
      (message panel-message set-panel-message!)
      (saved panel-saved set-panel-saved!)
      (name panel-name set-panel-name!)
      (replacing panel-replacing set-panel-replacing!))

    ;; The parts of the 16-Bit Computer that the panel uses, by id, because parts can get new names. The registers are
    ;; lists that start with the highest bit.
    (define-record-type <computer>
      (make-computer rom counter answer run reset)
      computer?
      (rom computer-rom)
      (counter computer-counter)
      (answer computer-answer)
      (run computer-run)
      (reset computer-reset))

    ;; `preset` counts from 1, or is the title of a circuit from room-logic-open!. `margin` is how much of the canvas is
    ;; for something else, at the right edge. `focus` is the id of the selected switch, or #f. `beat` is the part of a tick that has
    ;; passed. `first-count` is how many gates the preset came with. The camera is the world point at the
    ;; top left of the canvas.
    ;; `shown-topology` and `shown-signals` are the circuit versions that the native canvas has.
    ;; `hover-handle` is (wire-id . segment) or #f. While a gate or a wire is dragged, `drag-shapes` has the
    ;; (wire-id . points) of its wires from before the drag, `drag-handle` is the (wire-id segment orientation) being
    ;; dragged, and `drag-saved?` is whether the drag has its undo step yet.
    ;; `last-click` is the (node-id . state) of the part that was clicked last, from before that click, or #f, and
    ;; `click-age` is how many seconds ago that was.
    (define-record-type <logic>
      (make-logic preset circuit focus running? beat waveform? first-count cam-x cam-y zoom shown-topology shown-signals
                  tool last-kind sel-node sel-wire hover-pin hover-wire hover-handle pointer-x pointer-y
                  drag-mode drag-kind drag-node drag-start-x drag-start-y drag-orig-x drag-orig-y drag-moved?
                  drag-shapes drag-handle drag-saved?
                  wire-start-pin rdrag-active? rdrag-moved? rdrag-start-x rdrag-start-y rdrag-acc-dx rdrag-acc-dy
                  naming last-click click-age profile computer panel margin)
      logic?
      (preset preset set-preset!)
      (circuit room-logic-circuit set-circuit!)
      (focus focus set-focus!)
      (running? running? set-running!)
      (beat beat set-beat!)
      (waveform? waveform? set-waveform!)
      (first-count first-count set-first-count!)
      (cam-x cam-x set-cam-x!)
      (cam-y cam-y set-cam-y!)
      (zoom zoom set-zoom!)
      (shown-topology shown-topology set-shown-topology!)
      (shown-signals shown-signals set-shown-signals!)
      (tool room-logic-tool set-tool!)
      (last-kind last-kind set-last-kind!)
      (sel-node room-logic-selected-node set-sel-node!)
      (sel-wire room-logic-selected-wire set-sel-wire!)
      (hover-pin room-logic-hover-pin set-hover-pin!)
      (hover-wire room-logic-hover-wire set-hover-wire!)
      (hover-handle room-logic-hover-handle set-hover-handle!)
      (pointer-x pointer-x set-pointer-x!)
      (pointer-y pointer-y set-pointer-y!)
      (drag-mode drag-mode set-drag-mode!)
      (drag-kind drag-kind set-drag-kind!)
      (drag-node drag-node set-drag-node!)
      (drag-start-x drag-start-x set-drag-start-x!)
      (drag-start-y drag-start-y set-drag-start-y!)
      (drag-orig-x drag-orig-x set-drag-orig-x!)
      (drag-orig-y drag-orig-y set-drag-orig-y!)
      (drag-moved? drag-moved? set-drag-moved?!)
      (drag-shapes drag-shapes set-drag-shapes!)
      (drag-handle drag-handle set-drag-handle!)
      (drag-saved? drag-saved? set-drag-saved?!)
      (wire-start-pin wire-start-pin set-wire-start-pin!)
      (rdrag-active? rdrag-active? set-rdrag-active?!)
      (rdrag-moved? rdrag-moved? set-rdrag-moved?!)
      (rdrag-start-x rdrag-start-x set-rdrag-start-x!)
      (rdrag-start-y rdrag-start-y set-rdrag-start-y!)
      (rdrag-acc-dx rdrag-acc-dx set-rdrag-acc-dx!)
      (rdrag-acc-dy rdrag-acc-dy set-rdrag-acc-dy!)
      (naming naming set-naming!) ; or #f
      (last-click last-click set-last-click!)
      (click-age click-age set-click-age!)
      (profile profile set-profile!) ; the slug of the kid whose programs these are
      (computer computer set-computer!) ; or #f
      (panel panel set-panel!) ; or #f
      (margin margin set-margin!))

    ;; Whether the keyboard, Esc included, is for a name or the Program panel.
    (define (room-logic-editing? state) (or (naming state) (panel state)))

    (define (cancel-drag! state)
      (set-drag-mode! state 'none)
      (set-drag-kind! state #f)
      (set-drag-node! state #f)
      (set-drag-start-x! state 0.0)
      (set-drag-start-y! state 0.0)
      (set-drag-orig-x! state 0.0)
      (set-drag-orig-y! state 0.0)
      (set-drag-moved?! state #f)
      (set-drag-shapes! state '())
      (set-drag-handle! state #f)
      (set-drag-saved?! state #f)
      (set-wire-start-pin! state #f))

    (define (cancel-rdrag! state)
      (set-rdrag-active?! state #f)
      (set-rdrag-moved?! state #f)
      (set-rdrag-start-x! state 0.0)
      (set-rdrag-start-y! state 0.0)
      (set-rdrag-acc-dx! state 0.0)
      (set-rdrag-acc-dy! state 0.0))

    ;; Takes the slug of the kid.
    (define (room-logic-init . slug)
      (let ((state (make-logic 1 #f #f #f 0 #f 0 0.0 0.0 1.0 -1 -1
                               #f 'AND #f #f #f #f #f 0.0 0.0
                               'none #f #f 0.0 0.0 0.0 0.0 #f
                               '() #f #f
                               #f #f #f 0.0 0.0 0.0 0.0
                               #f #f 0 (if (pair? slug) (car slug) "explorer") #f #f 0)))
        (load-preset! state 1)
        state))

    (define (preset-info state)
      (if (string? (preset state)) (list (preset state) #f #f "") (list-ref presets (- (preset state) 1))))

    (define (keep keep? items)
      (cond ((null? items) '())
            ((keep? (car items)) (cons (car items) (keep keep? (cdr items))))
            (else (keep keep? (cdr items)))))

    (define (switch-ids state)
      (map node-id (keep (lambda (n) (eq? (node-kind n) 'INPUT)) (circuit-nodes (room-logic-circuit state)))))

    (define (load-preset! state number)
      (set-margin! state 0)
      (show-circuit! state number ((cadr (list-ref presets (- number 1))))))

    ;; Shows a circuit from elsewhere, for the guide.
    (define (room-logic-open! state title c margin)
      (set-margin! state margin)
      (show-circuit! state title c))

    ;; Call when another Logic room used the native canvas, which there is only one of. The waveform starts again.
    (define (room-logic-refresh! state)
      (set-shown-topology! state -1)
      (when (waveform? state) (start-waveform! state)))

    (define (show-circuit! state number c)
      (set-preset! state number)
      (route-wires! c)
      (set-circuit! state c)
      (set-computer! state (find-computer c))
      (set-panel! state #f)
      (set-first-count! state (circuit-node-count c))
      (set-running! state (list-ref (preset-info state) 2))
      (set-beat! state 0)
      (set-shown-topology! state -1)
      (set-tool! state #f)
      (set-last-kind! state 'AND)
      (set-sel-node! state #f)
      (set-sel-wire! state #f)
      (set-hover-pin! state #f)
      (set-hover-wire! state #f)
      (set-hover-handle! state #f)
      (set-naming! state #f)
      (set-last-click! state #f)
      (cancel-drag! state)
      (cancel-rdrag! state)
      (let ((ids (switch-ids state))) (set-focus! state (and (pair? ids) (car ids))))
      (fit-view! state)
      (when (waveform? state) (start-waveform! state)))

    (define (switch-label state) (and (focus state) (circuit-node-label (room-logic-circuit state) (focus state))))
    (define (switch-on? state) (and (focus state) (circuit-node-state (room-logic-circuit state) (focus state))))

    (define (room-logic-state-summary state)
      (let ((c (room-logic-circuit state)))
        `((preset . ,(preset state))
          (preset-name . ,(car (preset-info state)))
          (node-count . ,(circuit-node-count c))
          (wire-count . ,(circuit-wire-count c))
          (tick-count . ,(circuit-tick-count c))
          (running? . ,(running? state))
          (waveform? . ,(waveform? state))
          (switch . ,(switch-label state))
          (switch-on? . ,(switch-on? state))
          (naming . ,(and (naming state) (naming-text (naming state))))
          (program . ,(panel-summary state)))))

    ;;; The view: header (0..48), ribbon (48..88), gate palette (88..128), canvas, and optional waveform.

    (define ribbon-height 88)
    (define palette-height 40)
    (define canvas-top (+ ribbon-height palette-height))
    (define (waveform-height state) (if (waveform? state) (min 224 (* 0.34 (km/height))) 0))
    (define (canvas-height state) (max 1 (- (km/height) canvas-top (waveform-height state))))

    ;; Returns (x . y).
    (define (room-logic-world->screen state x y)
      (cons (* (- x (cam-x state)) (zoom state))
            (+ canvas-top (* (- y (cam-y state)) (zoom state)))))

    (define (screen->world-x state sx) (+ (cam-x state) (/ sx (zoom state))))
    (define (screen->world-y state sy) (+ (cam-y state) (/ (- sy canvas-top) (zoom state))))

    (define (in-canvas? state x y)
      (and (<= 0 x) (< x (if (panel state) (panel-left) (- (km/width) (margin state)))) (<= canvas-top y) (< y (+ canvas-top (canvas-height state)))))

    ;; Boxes are (left top right bottom).
    (define (node-box n) (list (node-x n) (node-y n) (+ (node-x n) (node-width n)) (+ (node-y n) (node-height n))))

    ;; This may zoom out further than the wheel can, because the computer needs it.
    (define (fit-view! state)
      (let ((boxes (map node-box (circuit-nodes (room-logic-circuit state)))))
        (if (null? boxes)
            (begin
              (set-zoom! state 1.0)
              (set-cam-x! state -40.0)
              (set-cam-y! state -40.0))
            (let* ((edge (lambda (pick index) (apply pick (map (lambda (box) (list-ref box index)) boxes))))
                   (left (edge min 0)) (top (edge min 1)) (right (edge max 2)) (bottom (edge max 3))
                   (w (- (km/width) (margin state)))
                   (h (canvas-height state))
                   (z (min 1.6 (/ w (+ (- right left) 120.0)) (/ h (+ (- bottom top) 120.0)))))
              (set-zoom! state z)
              (set-cam-x! state (- (/ (+ left right) 2) (/ w 2 z)))
              (set-cam-y! state (- (/ (+ top bottom) 2) (/ h 2 z)))))))

    ;; Zooms by `factor` and keeps the world point under the pointer where it is.
    (define (zoom-at! state x y factor)
      (let* ((old (zoom state))
             (new (max (min old 0.25) (min 3.0 (* old factor))))
             (shift (- (/ 1 old) (/ 1 new))))
        (set-zoom! state new)
        (set-cam-x! state (+ (cam-x state) (* x shift)))
        (set-cam-y! state (+ (cam-y state) (* (- y canvas-top) shift)))))

    ;;; Unified clickable targets: (x y w h action arg ...)

    (define (palette-button-width)
      (min 84 (max 56 (exact (floor (/ (- (km/width) 104 (* 7 6)) 8))))))

    (define (room-logic-targets state)
      (let* ((preset-targets
              (let loop ((n 1))
                (if (> n 7)
                    '()
                    (cons (list (+ 16 (* (- n 1) 34)) 54 30 28 'preset n)
                          (loop (+ n 1))))))
             (action-targets
              (list (list 254 54 72 28 'toggle-run)
                    (list 330 54 60 28 'step)
                    (list 394 54 60 28 'toggle-wave)
                    (list 458 54 48 28 'fit)
                    (list 510 54 78 28 'delete)
                    (list 592 54 60 28 'name)
                    (list 656 54 60 28 'tidy)
                    (list 720 54 60 28 'undo)
                    (list 784 54 60 28 'redo)))
             (bw (palette-button-width))
             (step (+ bw 6))
             (palette-targets
              (let loop ((kinds palette-kinds) (idx 0))
                (if (null? kinds)
                    '()
                    (cons (list (+ 88 (* idx step)) 94 bw 28 'palette (car kinds))
                          (loop (cdr kinds) (+ idx 1)))))))
        (append (if (naming state) (list (append (naming-rect state) '(name-field))) '())
                (panel-targets state) preset-targets action-targets palette-targets)))

    ;; Where the name field is, as (x y width height): over the top of its part, or as close to it as the canvas goes.
    (define (naming-rect state)
      (let* ((field (naming state))
             (n (circuit-find-node (room-logic-circuit state) (naming-id field)))
             (corner (room-logic-world->screen state (node-x n) (node-y n)))
             (w (qb-text-field-width (+ 1 (max max-name (string-length (naming-text field))))))
             (h 28)
             (inside (lambda (at low high) (max low (min at high)))))
        (list (inside (car corner) 4 (- (km/width) w 4))
              (inside (cdr corner) (+ canvas-top 4) (- (+ canvas-top (canvas-height state)) h 4))
              w h)))

    (define (target-at targets x y)
      (cond ((null? targets) #f)
            ((let ((t (car targets)))
               (and (<= (car t) x) (< x (+ (car t) (list-ref t 2)))
                    (<= (cadr t) y) (< y (+ (cadr t) (list-ref t 3)))))
             (car targets))
            (else (target-at (cdr targets) x y))))

    ;;; The native canvas keeps its own copy of the circuit. These send it only what has changed.

    (define (send-topology! c)
      (simplogic/sync-topology!
       (apply vector
              (apply append
                     (map (lambda (n)
                            (let ((ram? (eq? (node-kind n) 'RAM)) (id (node-id n)))
                              (list id (kind->code (node-kind n)) (node-x n) (node-y n) (node-label n) (node-delay n)
                                    (node-clock-period n)
                                    (and ram? (circuit-mem-read-only? c id))
                                    (if ram?
                                        (+ (case (circuit-mem-radix c id) ((oct) 1) ((hex) 2) (else 0))
                                           (if (= (circuit-mem-addr-bits c id) 12) 4 0))
                                        0))))
                          (circuit-nodes c))))
       (apply vector
              (apply append
                     (map (lambda (w)
                            (list (wire-id w) (wire-from-node w) (wire-from-pin w) (wire-to-node w) (wire-to-pin w)
                                  (wire-delay w) (length (wire-points w))))
                          (circuit-wires c))))
       (apply vector
              (apply append
                     (map (lambda (w) (apply append (map (lambda (p) (list (car p) (cdr p))) (wire-points w))))
                          (circuit-wires c))))
       '()))

    ;; The address on a memory's pins: 8 low bits, and 4 more after the data and write pins if it is that big.
    (define (memory-address n)
      (let* ((pins (node-inputs n)) (count (vector-length pins)))
        (let loop ((places '(28 27 26 25 7 6 5 4 3 2 1 0)) (address 0))
          (cond ((null? places) address)
                ((>= (car places) count) (loop (cdr places) address))
                (else (loop (cdr places) (+ (* 2 address) (if (vector-ref pins (car places)) 1 0))))))))

    (define (memory-preview c entry)
      (let* ((n (vector-ref entry 0))
             (id (node-id n))
             (address (memory-address n))
             (word (lambda (offset)
                     (circuit-mem-read-word c id (modulo (+ address offset) (max 1 (circuit-mem-size c id)))))))
        (list (vector-ref entry 1) address (word 0) (word 1) (word 2) (word 3))))

    (define (send-signals! c)
      (define (each proc entries) (apply append (map proc (vector->list entries))))
      (simplogic/sync-signals!
       (circuit-topology-node-in-vecs c)
       (circuit-topology-node-out-vecs c)
       (circuit-topology-wire-signals c)
       (each (lambda (entry) (list (vector-ref entry 0) (and (node-state (vector-ref entry 1)) #t)))
             (circuit-topology-input-nodes c))
       (each (lambda (entry)
               (let ((pipe (node-pipeline (vector-ref entry 1))))
                 (cons (vector-ref entry 0) (cons (length pipe) (map (lambda (pins) (vector-ref pins 0)) pipe)))))
             (circuit-topology-multi-delay-nodes c))
       '() ; no wire in this room has a delay
       (each (lambda (entry) (memory-preview c entry)) (circuit-topology-ram-nodes c))))

    (define (sync-canvas! state)
      (let ((c (room-logic-circuit state)))
        (unless (= (shown-topology state) (circuit-topology-version c))
          (send-topology! c)
          (set-shown-topology! state (circuit-topology-version c))
          (set-shown-signals! state -1))
        (unless (= (shown-signals state) (circuit-state-version c))
          (send-signals! c)
          (set-shown-signals! state (circuit-state-version c)))))

    ;;; Ticks and the waveform

    (define (sample! state)
      (sync-canvas! state)
      (simplogic/wave-sample-tick! (circuit-tick-count (room-logic-circuit state))))

    (define (probe! n)
      (case (node-kind n)
        ((INPUT CLOCK) (simplogic/wave-add-signal! (node-label n) 1 (node-id n) 0))
        ((OUTPUT) (simplogic/wave-add-signal! (node-label n) 2 (node-id n) 0))
        (else #f)))

    ;; Watches every switch, clock, and light.
    (define (start-waveform! state)
      (simplogic/wave-reset!)
      (for-each probe! (circuit-nodes (room-logic-circuit state)))
      (sample! state))

    (define (tick! state count)
      (when (> count 0)
        (circuit-tick! (room-logic-circuit state))
        (when (waveform? state) (sample! state))
        (tick! state (- count 1))))

    (define (advance! state dt)
      (let* ((beats (min max-frame-ticks (+ (beat state) (* ticks-per-second (max 0 dt)))))
             (ticks (exact (floor beats))))
        (set-beat! state (- beats ticks))
        (tick! state ticks)))

    ;; The signal needs one tick for each gate that it passes, and 3 is enough for circuits 1 to 6. A circuit with a
    ;; beat of its own gets only one, so that a switch does not make it skip.
    (define (settle-edit! state)
      (tick! state (if (list-ref (preset-info state) 2) 1 3)))

    (define (toggle-switch! state)
      (when (focus state)
        (circuit-toggle-input! (room-logic-circuit state) (focus state))
        (settle-edit! state)))

    ;;; Switches, placement, wiring, and deletion

    (define (next-in cycle item)
      (let ((rest (cdr (or (memv item cycle) (list item))))) (if (null? rest) (car cycle) (car rest))))

    (define (move-focus! state back?)
      (let ((ids (switch-ids state)))
        (when (pair? ids)
          (set-focus! state (next-in (if back? (reverse ids) ids) (focus state))))))

    (define (boxes-touch? a b)
      (and (< (car a) (list-ref b 2)) (< (car b) (list-ref a 2))
           (< (cadr a) (list-ref b 3)) (< (cadr b) (list-ref a 3))))

    (define (wire-boxes w)
      (let loop ((pts (wire-points w)))
        (if (null? (cdr pts))
            '()
            (let ((a (car pts)) (b (cadr pts)))
              (cons (list (min (car a) (car b)) (min (cdr a) (cdr b)) (max (car a) (car b)) (max (cdr a) (cdr b)))
                    (loop (cdr pts)))))))

    ;; The free spot closest to (x, y) for a gate, as (x . y): square rings of spots, from the inside out. There is
    ;; always one, because the rings grow past the edge of the circuit.
    (define (free-spot c x y)
      (let ((taken (append (map node-box (circuit-nodes c)) (apply append (map wire-boxes (circuit-wires c))))))
        (define (free? left top)
          (let ((box (list (- left grid) (- top grid) (+ left 80 grid) (+ top 80 grid))))
            (let loop ((rest taken))
              (or (null? rest) (and (not (boxes-touch? box (car rest))) (loop (cdr rest)))))))
        (let loop ((ring 0) (dx 0) (dy 0))
          (let ((left (+ x (* 100 dx))) (top (+ y (* 100 dy))))
            (cond ((and (= ring (max (abs dx) (abs dy))) (free? left top)) (cons left top))
                  ((< dx ring) (loop ring (+ dx 1) dy))
                  ((< dy ring) (loop ring (- ring) (+ dy 1)))
                  (else (loop (+ ring 1) (- -1 ring) (- -1 ring))))))))

    (define (room-for-gate? state)
      (< (- (circuit-node-count (room-logic-circuit state)) (first-count state)) max-added))

    (define (place-gate-at! state kind sx sy)
      (and (room-for-gate? state)
           (let* ((c (room-logic-circuit state))
                  (wx (wire-snap-grid (- (screen->world-x state sx) (* 0.5 (kind-width kind))) grid))
                  (wy (wire-snap-grid (- (screen->world-y state sy) (* 0.5 (kind-height kind))) grid))
                  (id (begin (circuit-push-undo! c) (circuit-add-node! c kind wx wy))))
             (set-sel-node! state id)
             (set-sel-wire! state #f)
             (when (and (not (focus state)) (eq? kind 'INPUT)) (set-focus! state id))
             (when (waveform? state) (probe! (circuit-find-node c id)))
             id)))

    (define (add-gate! state)
      (when (room-for-gate? state)
        (let* ((c (room-logic-circuit state))
               (middle (lambda (corner size) (wire-snap-grid (- (+ corner (/ size 2 (zoom state))) 40) grid)))
               (spot (free-spot c (middle (cam-x state) (km/width)) (middle (cam-y state) (canvas-height state))))
               (kind (or (room-logic-tool state) (last-kind state)))
               (id (begin (circuit-push-undo! c) (circuit-add-node! c kind (car spot) (cdr spot))))
               (corner (room-logic-world->screen state (car spot) (cdr spot)))
               (far-corner (room-logic-world->screen state (+ (car spot) 80) (+ (cdr spot) 80))))
          (set-sel-node! state id)
          (set-sel-wire! state #f)
          (unless (focus state) (when (eq? kind 'INPUT) (set-focus! state id)))
          (when (waveform? state) (probe! (circuit-find-node c id)))
          (unless (and (in-canvas? state (car corner) (cdr corner)) (in-canvas? state (car far-corner) (cdr far-corner)))
            (fit-view! state)))))

    (define (remove-node-probes! id)
      (for-each (lambda (p)
                  (when (and (= (list-ref p 2) 0)
                             (or (= (list-ref p 4) 1) (= (list-ref p 4) 2))
                             (= (list-ref p 5) id))
                    (simplogic/wave-remove-probe! (car p))))
                (simplogic/wave-probes)))

    ;; Drops the selection and the focus if what they name is gone.
    (define (forget-missing! state)
      (let ((c (room-logic-circuit state)) (ids (switch-ids state)))
        (unless (and (room-logic-selected-node state) (circuit-find-node c (room-logic-selected-node state)))
          (set-sel-node! state #f))
        (unless (and (room-logic-selected-wire state) (circuit-find-wire c (room-logic-selected-wire state)))
          (set-sel-wire! state #f))
        (unless (memv (focus state) ids)
          (set-focus! state (and (pair? ids) (car ids))))
        (when (and (panel state) (not (circuit-find-node c (panel-id (panel state)))))
          (set-panel! state #f))))

    ;; `step!` is circuit-undo! or circuit-redo!. Both put back the whole circuit: switches and the tick count too.
    (define (time-travel! state step!)
      (cancel-drag! state)
      (when (step! (room-logic-circuit state))
        (forget-missing! state)
        (when (panel state) (forget-name! (panel state)))
        (when (waveform? state) (start-waveform! state))))

    ;; Routes the selected wire again, or every wire if none is selected.
    (define (tidy! state)
      (cancel-drag! state)
      (let* ((c (room-logic-circuit state))
             (selected (room-logic-selected-wire state))
             (routes (map (lambda (w) (cons w (fresh-route c w)))
                          (if selected (list (circuit-find-wire c selected)) (circuit-wires c))))
             (changed (keep (lambda (r) (not (equal? (wire-points (car r)) (cdr r)))) routes)))
        (when (pair? changed)
          (circuit-push-undo! c)
          (for-each (lambda (r) (circuit-set-wire-points! c (wire-id (car r)) (cdr r))) changed))))

    (define (delete-node! state id)
      (let ((c (room-logic-circuit state)))
        (when (circuit-find-node c id)
          (when (waveform? state) (remove-node-probes! id))
          (circuit-push-undo! c)
          (circuit-remove-node! c id)
          (forget-missing! state)
          (when (or (equal? (drag-node state) id)
                    (and (wire-start-pin state) (equal? (car (wire-start-pin state)) id)))
            (cancel-drag! state))
          (settle-edit! state))))

    (define (delete-wire! state id)
      (let ((c (room-logic-circuit state)))
        (when (circuit-find-wire c id)
          (circuit-push-undo! c)
          (circuit-remove-wire! c id)
          (when (equal? (room-logic-selected-wire state) id) (set-sel-wire! state #f))
          (settle-edit! state))))

    (define (delete-selected! state)
      (cond ((room-logic-selected-node state) (delete-node! state (room-logic-selected-node state)))
            ((room-logic-selected-wire state) (delete-wire! state (room-logic-selected-wire state)))))

    (define (compatible-pin? a b)
      (and a b (not (= (cadr a) (cadr b)))))

    (define (connect-pins! state start dst)
      (let* ((c (room-logic-circuit state))
             (out-p (if (= (cadr start) 1) start dst))
             (in-p (if (= (cadr start) 0) start dst))
             (src-id (car out-p))
             (dst-id (car in-p)))
        (when (and (circuit-find-node c src-id) (circuit-find-node c dst-id))
          (circuit-push-undo! c)
          (let* ((pts (wire-auto-route (list-ref out-p 3) (list-ref out-p 4)
                                       (list-ref in-p 3) (list-ref in-p 4) grid))
                 (wid (circuit-add-wire! c src-id (list-ref out-p 2) dst-id (list-ref in-p 2) pts)))
            (set-sel-wire! state wid)
            (set-sel-node! state #f)
            (settle-edit! state)))))

    (define (move-dragged-node! state id x y)
      (let* ((c (room-logic-circuit state))
             (nx (wire-snap-grid (+ (drag-orig-x state) (/ (- x (drag-start-x state)) (zoom state))) grid))
             (ny (wire-snap-grid (+ (drag-orig-y state) (/ (- y (drag-start-y state)) (zoom state))) grid)))
        (when (or (not (= nx (circuit-node-x c id))) (not (= ny (circuit-node-y c id))))
          (save-drag! state)
          (circuit-move-node! c id nx ny)
          (follow-node! c id (drag-shapes state)))))

    ;; A drag is one step to undo, and none at all if nothing moves.
    (define (save-drag! state)
      (unless (drag-saved? state)
        (circuit-push-undo! (room-logic-circuit state))
        (set-drag-saved?! state #t)))

    ;; Starts from the shape before the drag each time, so a wire that is dragged back gets its corners back.
    (define (move-dragged-wire! state x y)
      (let* ((c (room-logic-circuit state))
             (id (car (drag-handle state)))
             (index (cadr (drag-handle state)))
             (flat? (eq? (list-ref (drag-handle state) 2) 'horizontal))
             (old (cdr (assv id (drag-shapes state))))
             (corner (list-ref old index))
             (shift (/ (if flat? (- y (drag-start-y state)) (- x (drag-start-x state))) (zoom state)))
             (new (if (= (wire-snap-grid shift grid) 0)
                      old
                      (wire-drag-handle old index (+ (if flat? (cdr corner) (car corner)) shift) grid))))
        (unless (equal? new (circuit-wire-points c id))
          (save-drag! state)
          (circuit-set-wire-points! c id new))))

    ;;; Names

    ;; Opens the field for the selected part, with its whole name selected.
    (define (open-name! state n-held?)
      (let ((id (room-logic-selected-node state)))
        (when id
          (cancel-drag! state)
          (let ((name (circuit-node-label (room-logic-circuit state) id)))
            (set-naming! state (make-naming id name (string-length name) #t n-held?))))))

    ;; The name that Simplogic gives a new part of this kind.
    (define (default-name kind)
      (let ((c (make-circuit))) (circuit-node-label c (circuit-add-node! c kind 0.0 0.0))))

    (define (blank? text)
      (null? (keep (lambda (ch) (not (char=? ch #\space))) (string->list text))))

    ;; Closes the field. A new name is one step to undo.
    ;; ponytail: Simplogic cannot rename a trace, so the waveform starts again, as it does after Undo.
    (define (save-name! state)
      (let* ((field (naming state))
             (c (room-logic-circuit state))
             (id (naming-id field))
             (kind (circuit-node-kind c id))
             (name (if (blank? (naming-text field)) (default-name kind) (naming-text field))))
        (set-naming! state #f)
        (unless (string=? name (circuit-node-label c id))
          (circuit-push-undo! c)
          (circuit-set-node-label! c id name)
          (when (and (waveform? state) (memq kind '(INPUT CLOCK OUTPUT))) (start-waveform! state)))))

    ;; One frame of the keyboard while the field is open. Nothing else in the room gets these keys.
    (define (use-name-keys! state pressed? n-down? typed sticky)
      (let* ((field (naming state)) (n-held? (and (naming-n-held? field) n-down?)))
        (call-with-values
         (lambda ()
           (edit-text (naming-text field) (naming-at field) (naming-all? field) pressed?
                      (if n-held?
                          (list->string (keep (lambda (ch) (not (memv ch '(#\n #\N)))) (string->list typed)))
                          typed)
                      sticky
                      (lambda (text) (<= (string-length text) max-name))))
         (lambda (text at all?) (set-naming! state (make-naming (naming-id field) text at all? n-held?)))))
      (cond ((pressed? key-escape) (set-naming! state #f))
            ((pressed? key-enter) (save-name! state))))

    ;; Takes a press while the field is open, and returns whether that was all it was for. A press anywhere but in the
    ;; field saves. One on the part itself or on "Name" does nothing more.
    (define (press-in-naming! state x y)
      (let* ((field (naming state))
             (id (naming-id field))
             (target (target-at (room-logic-targets state) x y))
             (action (and target (list-ref target 4))))
        (cond ((eq? action 'name-field)
               (let ((at (qb-text-field-column (car target) x)) (text (naming-text field)))
                 (set-naming! state (make-naming id text (max 0 (min at (string-length text))) #f (naming-n-held? field))))
               #t)
              (else
               (save-name! state)
               (or (eq? action 'name) (and (in-canvas? state x y) (eqv? (hit-node-at state x y) id)))))))

    ;; Remembers a click on a part. Call before the click does anything.
    (define (note-click! state id)
      (set-last-click! state (cons id (circuit-node-state (room-logic-circuit state) id)))
      (set-click-age! state 0))

    ;; The second click of a double-click. The first one flipped a switch, so this flips it back.
    (define (use-double-click! state id before)
      (when (and (eq? (circuit-node-kind (room-logic-circuit state) id) 'INPUT)
                 (not (eq? (circuit-node-state (room-logic-circuit state) id) before)))
        (toggle-switch! state))
      (open-name! state #f))

    ;;; The Program panel: a memory as a list of words, on the right side of the canvas

    (define (ram? n) (eq? (node-kind n) 'RAM))

    ;; Only right after the preset is made, while its parts have their own names.
    (define (find-computer c)
      (let ((nodes (circuit-nodes c)))
        (define (id label) (node-id (car (keep (lambda (n) (string=? (node-label n) label)) nodes))))
        (define (ids prefix suffix count) ; from the highest bit
          (let loop ((i 0) (all '()))
            (if (= i count) all (loop (+ i 1) (cons (id (string-append prefix (number->string i) suffix)) all)))))
        (and (pair? (keep ram? nodes))
             (make-computer (id "PROG-ROM") (ids "PC" "-R" 4) (ids "ACC" "" 16) (id "RUN") (id "RESET")))))

    (define (open-panel! state)
      (let* ((c (room-logic-circuit state))
             (rams (map node-id (keep ram? (circuit-nodes c))))
             (id (if (memv (room-logic-selected-node state) rams)
                     (room-logic-selected-node state)
                     (and (pair? rams) (car rams)))))
        (when id
          (cancel-drag! state)
          (set-tool! state #f)
          (set-sel-node! state id)
          (set-sel-wire! state #f)
          (set-panel! state (make-panel id #f 0 0 0 (eq? (circuit-mem-radix c id) 'bin) #f "" '() #f #f)))))

    (define (entry state) (and (panel state) (panel-entry (panel state))))
    (define (loading? state) (panel-loading? (panel state)))
    (define (say! state text) (set-panel-message! (panel state) text))
    (define (forget-name! p) (set-panel-name! p #f) (set-panel-message! p ""))

    ;; Whether the panel shows the program of the 16-Bit Computer, and not some other memory.
    (define (shows-program? state)
      (and (panel state) (computer state) (= (panel-id (panel state)) (computer-rom (computer state)))))

    ;; Call when another kid takes over. The circuit stays, but saved programs belong to one kid.
    (define (room-logic-set-profile! state slug)
      (set-profile! state slug)
      (when (panel state)
        (show-list! state #f)
        (forget-name! (panel state))))

    ;; Shows the programs to load, or the words.
    (define (show-list! state loading?)
      (let ((p (panel state)))
        (set-panel-entry! p #f)
        (set-panel-message! p "")
        (set-panel-loading! p loading?)
        (move-row! state (selected-row state))))

    ;; What Esc does: one step back.
    (define (leave-panel! state)
      (cond ((entry state) (set-panel-entry! (panel state) #f) (say! state ""))
            ((loading? state) (show-list! state #f))
            (else (set-panel! state #f))))

    ;;; Rows

    (define panel-width 540)
    (define panel-pad 12)
    (define rows-top (+ canvas-top 42))
    (define below-rows 148) ; the height of what is under the rows
    (define (panel-left) (max 0 (- (km/width) panel-width)))
    (define (rows-space) (max 16 (- (km/height) rows-top below-rows)))
    (define (row-height) (max 16 (min 30 (floor (/ (rows-space) program-size)))))
    (define (rows-shown) (exact (floor (/ (rows-space) (row-height)))))

    (define (choices state) (append (map car built-in-programs) (panel-saved (panel state))))
    (define (row-count state)
      (cond ((loading? state) (length (choices state)))
            ((shows-program? state) program-size)
            (else (circuit-mem-size (room-logic-circuit state) (panel-id (panel state))))))
    (define (selected-row state) ((if (loading? state) panel-choice panel-word) (panel state)))

    (define (clamp n low high) (max low (min high n)))

    (define (scroll-to! state first)
      (set-panel-first! (panel state) (clamp first 0 (max 0 (- (row-count state) (rows-shown))))))

    ;; Selects a row and scrolls to it.
    (define (move-row! state row)
      (let ((p (panel state)) (row (clamp row 0 (- (row-count state) 1))))
        ((if (loading? state) set-panel-choice! set-panel-word!) p row)
        (scroll-to! state (clamp (panel-first p) (- row (- (rows-shown) 1)) row))))

    ;; Calls `proc` with each row that shows and its top edge, and returns a list of the results.
    (define (map-rows state proc)
      (let* ((first (panel-first (panel state))) (end (min (row-count state) (+ first (rows-shown)))))
        (let loop ((row (- end 1)) (results '()))
          (if (< row first)
              results
              (loop (- row 1) (cons (proc row (+ rows-top (* (row-height) (- row first)))) results))))))

    (define (word-at state at) (circuit-mem-read-word (room-logic-circuit state) (panel-id (panel state)) at))
    (define (selected-word state) (word-at state (panel-word (panel state))))
    ;; The address on the pins of the memory. For PROG-ROM, that is the program counter.
    (define (current-address state)
      (memory-address (circuit-find-node (room-logic-circuit state) (panel-id (panel state)))))

    (define (pad-left text width) (string-append (make-string (max 0 (- width (string-length text))) #\space) text))
    (define (format-word state word) (circuit-mem-format-word word (if (panel-binary? (panel state)) 'bin 'hex)))
    (define (row-text state row)
      (if (loading? state)
          (list-ref (choices state) row)
          (string-append (pad-left (number->string row) (string-length (number->string (- (row-count state) 1))))
                         " " (format-word state (word-at state row))
                         (if (shows-program? state) (string-append " " (word-meaning (word-at state row))) ""))))

    ;; The answer register as a number.
    (define (answer state)
      (let ((c (room-logic-circuit state)))
        (let loop ((ids (computer-answer (computer state))) (n 0))
          (if (null? ids)
              n
              (loop (cdr ids) (+ (* 2 n) (if (register-on? c (car ids)) 1 0)))))))
    (define (register-on? c id) (and (circuit-find-node c id) (circuit-node-output c id)))

    (define (panel-summary state)
      (let ((p (panel state)))
        (and p
             `((mode . ,(if (loading? state) 'load 'words))
               (word . ,(panel-word p))
               (at . ,(current-address state))
               (answer . ,(and (shows-program? state) (answer state)))
               (rows . ,(row-count state))
               (first . ,(panel-first p))
               (field . ,(and (entry state) (entry-text (entry state))))
               (message . ,(panel-message p))
               (text . ,(map-rows state (lambda (row y) (row-text state row))))))))

    ;;; Changing and running a program

    ;; Back to word 0 with the answer 0. The rest of the circuit, the clock included, stays as it is.
    (define (restart-program! state)
      (let ((c (room-logic-circuit state)) (parts (computer state)))
        (for-each (lambda (id) (when (register-on? c id) (circuit-force-delay-state! c id #f)))
                  (append (computer-counter parts) (computer-answer parts)))
        (set-beat! state 0)))

    ;; One step to undo. A program waits at its start for Run. The words go in from outside, so PROG-ROM can stay read-only
    ;; to the circuit.
    (define (change-memory! state words)
      (let ((c (room-logic-circuit state)))
        (circuit-push-undo! c)
        (circuit-mem-load-words! c (panel-id (panel state)) words)
        (say! state "")
        (when (shows-program? state)
          (set-running! state #f)
          (restart-program! state))))

    (define (change-word! state word)
      (unless (= word (selected-word state))
        (let ((words (circuit-mem-words (room-logic-circuit state) (panel-id (panel state)))))
          (vector-set! words (panel-word (panel state)) word)
          (change-memory! state words))))

    (define (choose-op! state op)
      (let ((word (selected-word state)))
        (change-word! state (make-word op (word-uses-last? word) (word-number word)))))
    (define (switch-last! state)
      (let ((word (selected-word state)))
        (change-word! state (make-word (word-op word) (not (word-uses-last? word)) (word-number word)))))
    (define (switch-radix! state)
      (set-panel-binary! (panel state) (not (panel-binary? (panel state)))))
    (define (clear-memory! state)
      (forget-name! (panel state))
      (change-memory! state '()))

    (define (at-stop? state) (eq? (word-op (word-at state (current-address state))) 'stop))
    (define (playing? state) (and (running? state) (not (at-stop? state))))

    (define (run-program! state)
      (let* ((c (room-logic-circuit state)) (parts (computer state)) (run (computer-run parts)))
        (say! state "")
        (cond ((playing? state) (set-running! state #f))
              ((and (circuit-find-node c run) (not (circuit-node-state c run))) (say! state "Turn on the RUN switch first"))
              ((register-on? c (computer-reset parts)) (say! state "Turn off the RESET switch first"))
              (else
               (when (at-stop? state) (restart-program! state))
               (set-beat! state 0)
               (set-running! state #t)))))

    ;;; Saved programs: program-<name>.dron in the kid's folder

    (define file-start "program-")
    (define file-end ".dron")
    (define (program-file name) (string-append file-start name file-end))

    ;; Stricter than the storage rules, which also allow dots.
    (define name-chars (string->list "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_-"))
    (define (only? chars text) (null? (keep (lambda (ch) (not (memv ch chars))) (string->list text))))
    (define (program-name? text) (and (<= (string-length text) max-name) (only? name-chars text)))

    ;; The name of the program in this file, or #f.
    (define (file-program file)
      (let ((from (string-length file-start)) (to (- (string-length file) (string-length file-end))))
        (and (< from to)
             (let ((name (string-copy file from to)))
               (and (string=? file (program-file name)) (program-name? name) name)))))

    (define (saved-programs state)
      (keep (lambda (name) name) (map file-program (qb/storage-list (profile state)))))

    (define (open-load! state)
      (set-panel-saved! (panel state) (saved-programs state))
      (set-panel-choice! (panel state) 0)
      (show-list! state #t))

    (define (load-choice! state)
      (let* ((row (selected-row state))
             (name (list-ref (choices state) row))
             (built-in? (< row (length built-in-programs)))
             (text (and (not built-in?) (qb/storage-load (profile state) (program-file name))))
             (words (if built-in? (program-words (cadr (list-ref built-in-programs row))) (and text (text->program text)))))
        (if words
            (begin
              (show-list! state #f)
              (change-memory! state words)
              (set-panel-name! (panel state) (and (not built-in?) name))
              (move-row! state 0)
              (say! state (string-append "Loaded " name)))
            (say! state (string-append name " is damaged, so nothing changed")))))

    ;; Asks before it replaces a program other than the one that is open.
    (define (save-program! state name)
      (let ((p (panel state)))
        (cond ((string=? name "") (say! state "Type a name first"))
              ((and (not (equal? name (panel-name p))) (not (equal? name (panel-replacing p)))
                    (member name (saved-programs state)))
               (set-panel-replacing! p name)
               (say! state (string-append name " is there already. Enter replaces it")))
              ((qb/storage-save! (profile state) (program-file name)
                                 (program->text (program-in-memory state)))
               (set-panel-entry! p #f)
               (set-panel-name! p name)
               (say! state (string-append "Saved " name)))
              (else (say! state "Could not save")))))

    (define (program-in-memory state)
      (let loop ((at (- program-size 1)) (words '()))
        (if (< at 0) words (loop (- at 1) (cons (word-at state at) words)))))

    ;;; Typing in the panel

    (define digits (string->list "0123456789"))
    (define max-number 4095)

    (define (open-entry! state kind)
      (let* ((p (panel state))
             (text (case kind
                     ((number) (number->string (word-number (selected-word state))))
                     ((word) (format-word state (selected-word state)))
                     (else (or (panel-name p) "my-program")))))
        (set-panel-message! p "")
        (set-panel-replacing! p #f)
        (set-panel-entry! p (make-entry kind text (string-length text) #t))))

    (define (entry-fits? state kind)
      (let ((binary? (panel-binary? (panel state))))
        (case kind
          ((number) (lambda (text) (and (<= (string-length text) 4) (only? digits text) (<= (string->number text) max-number))))
          ((word) (lambda (text)
                    (and (<= (string-length text) (if binary? 16 4))
                         (only? (string->list (if binary? "01" "0123456789ABCDEFabcdef")) text))))
          (else program-name?))))

    (define (save-entry! state)
      (let* ((e (entry state)) (text (entry-text e)))
        (if (eq? (entry-kind e) 'name)
            (save-program! state text)
            (let ((word (selected-word state)))
              (set-panel-entry! (panel state) #f)
              (cond ((string=? text "") #f)
                    ((eq? (entry-kind e) 'word)
                     (change-word! state (string->number text (if (panel-binary? (panel state)) 2 16))))
                    ;; A stop has no number, so a number makes it an add.
                    (else (change-word! state (make-word (if (eq? (word-op word) 'stop) 'add (word-op word))
                                                         (word-uses-last? word) (string->number text)))))))))

    ;; One frame of the keyboard while something is being typed. A space in a name becomes a dash.
    (define (use-entry-keys! state pressed? typed sticky)
      (let ((e (entry state)))
        (call-with-values
         (lambda ()
           (edit-text (entry-text e) (entry-at e) (entry-all? e) pressed?
                      (if (eq? (entry-kind e) 'name) (string-map (lambda (ch) (if (char=? ch #\space) #\- ch)) typed) typed)
                      sticky (entry-fits? state (entry-kind e))))
         (lambda (text at all?) (set-panel-entry! (panel state) (make-entry (entry-kind e) text at all?)))))
      (cond ((pressed? key-escape) (leave-panel! state))
            ((pressed? key-enter) (save-entry! state))))

    ;; Takes a press while something is being typed, and returns whether that was all it was for. A press elsewhere keeps
    ;; a number or a word, but only Enter or Save saves a program.
    (define (press-in-entry! state x y)
      (let* ((e (entry state))
             (target (target-at (room-logic-targets state) x y))
             (action (and target (list-ref target 4)))
             (name? (eq? (entry-kind e) 'name)))
        (cond ((eq? action 'panel-entry)
               (set-panel-entry! (panel state)
                                 (make-entry (entry-kind e) (entry-text e)
                                             (clamp (qb-text-field-column (car target) x) 0 (string-length (entry-text e)))
                                             #f))
               #t)
              ((and name? (eq? action 'panel-save)) (save-entry! state) #t)
              (name? (leave-panel! state) #f)
              (else (save-entry! state) #f))))

    ;; One frame of the keyboard while the panel is open. Nothing else in the room gets these keys.
    (define (use-panel-keys! state sticky pressed? typed)
      (define program? (shows-program? state))
      (define (move! step) (say! state "") (move-row! state (+ (selected-row state) step)))
      (when (pressed? key-up) (move! -1))
      (when (pressed? key-down) (move! 1))
      (when (pressed? key-pgup) (move! (- (rows-shown))))
      (when (pressed? key-pgdn) (move! (rows-shown)))
      (when (pressed? key-home) (move! (- (row-count state))))
      (when (pressed? key-end) (move! (row-count state)))
      (when (and program? (pressed? 112)) (run-program! state)) ; p
      (when (pressed? 46) (tick! state 1)) ; .
      (cond ((pressed? key-escape) (leave-panel! state))
            ((loading? state) (when (pressed? key-enter) (load-choice! state)))
            ((pressed? key-enter) (open-entry! state (if program? 'number 'word)))
            ((pressed? 119) (open-entry! state 'word)) ; w
            ((pressed? 104) (switch-radix! state)) ; h
            ((pressed? 99) (clear-memory! state)) ; c
            ((and program? (pressed? 108)) (open-load! state)) ; l
            ((and program? (pressed? 117)) (switch-last! state)) ; u
            ((and program? (or (pressed? key-left) (pressed? key-right)))
             (choose-op! state (next-in (if (pressed? key-left) (reverse word-operations) word-operations)
                                        (word-op (selected-word state)))))
            ;; A digit starts a new number.
            ((pair? (keep (lambda (ch) (memv ch digits)) (string->list typed)))
             (open-entry! state (if program? 'number 'word))
             (use-entry-keys! state pressed? typed sticky))))

    ;;; Where the parts of the panel are

    (define (panel-targets state)
      (define selected (and (room-logic-selected-node state)
                            (circuit-find-node (room-logic-circuit state) (room-logic-selected-node state))))
      (cond ((panel state)
             (let* ((x (+ (panel-left) panel-pad))
                    (y (+ rows-top (* (row-height) (rows-shown)) 6))
                    (program? (shows-program? state))
                    (typing (and (entry state) (entry-kind (entry state)))))
               ;; A box to type in, or a button that opens it
               (define (box left columns kind action)
                 (list (+ x left) (+ y 34) (qb-text-field-width columns) 28 (if (eq? typing kind) 'panel-entry action)))
               (append
                (list (list (- (km/width) panel-pad 68) (+ canvas-top 7) 68 28 'panel-close))
                (map-rows state (lambda (row top)
                                  (list x top (- (km/width) x panel-pad) (row-height) 'panel-row row)))
                (cond ((loading? state) '())
                      ((eq? typing 'name)
                       (list (box 60 (+ max-name 1) 'name 'panel-entry) (list (+ x 152) (+ y 68) 70 28 'panel-save)))
                      (program?
                       (append
                        (let loop ((ops word-operations) (left x))
                          (if (null? ops)
                              '()
                              (cons (list left y 58 28 'panel-op (car ops)) (loop (cdr ops) (+ left 64)))))
                        (list (list (+ x 326) y 190 28 'panel-last)
                              (box 80 5 'number 'panel-number)
                              (box 220 17 'word 'panel-word)
                              (list x (+ y 68) 70 28 'panel-run)
                              (list (+ x 76) (+ y 68) 70 28 'panel-load)
                              (list (+ x 152) (+ y 68) 70 28 'panel-save)
                              (list (+ x 228) (+ y 68) 70 28 'panel-clear)
                              (list (+ x 304) (+ y 68) 140 28 'panel-radix))))
                      (else
                       (list (box 220 17 'word 'panel-word)
                             (list (+ x 228) (+ y 68) 70 28 'panel-clear)
                             (list (+ x 304) (+ y 68) 140 28 'panel-radix)))))))
            ((and selected (ram? selected)) (list (list (- (km/width) 152) (+ canvas-top 8) 140 28 'program)))
            (else '())))

    (define (draw-panel state)
      (let* ((paper (qb-palette-color 'canvas-bg))
             (ink (qb-palette-color 'ink))
             (muted (qb-palette-color 'muted-ink))
             (teal (qb-palette-color 'accent-teal))
             (ochre (qb-palette-color 'accent-ochre))
             (p (panel state))
             (word (and p (selected-word state)))
             (program? (shows-program? state)))
        ;; Shrinks to fit the panel.
        (define (line text x y color)
          (apply km/text text x y (min 2 (/ (- (km/width) x panel-pad) (max 1 (text-width text 1)))) color))
        (define (button t text on?)
          (let ((hover? (in-rect? (pointer-x state) (pointer-y state) (car t) (cadr t) (list-ref t 2) (list-ref t 3))))
            (qb-draw-pill (car t) (cadr t) (list-ref t 2) (list-ref t 3) text
                          (cond (on? teal) (hover? ochre) (else paper)) (if on? paper ink))))
        (define (box t name text)
          (line name (- (car t) (text-width name 2) 8) (+ (cadr t) 7) muted)
          (if (eq? (list-ref t 4) 'panel-entry)
              (qb-draw-text-field (car t) (cadr t) (list-ref t 2) (list-ref t 3)
                                  text (entry-at (entry state)) (entry-all? (entry state)))
              (begin
                (apply km/rect (car t) (cadr t) (list-ref t 2) (list-ref t 3) paper)
                (apply km/rect-lines (car t) (cadr t) (list-ref t 2) (list-ref t 3) 1 muted)
                (line text (+ (car t) 8) (+ (cadr t) 7) ink))))
        (define (draw-row t row)
          (let ((x (car t)) (y (cadr t)) (w (list-ref t 2)) (h (list-ref t 3)))
            (when (and (not (loading? state)) (= row (current-address state)))
              (apply km/rect x y w h ochre))
            (when (= row (selected-row state)) (apply km/rect-lines x y w h 2 ink))
            (line (row-text state row) (+ x 6) (+ y (/ (- h 14) 2)) ink)
            (when (and (loading? state) (>= row (length built-in-programs)))
              (line "yours" (- (+ x w) 66) (+ y (/ (- h 14) 2)) muted))))
        (when p
          (apply km/rect (panel-left) canvas-top (- (km/width) (panel-left)) (- (km/height) canvas-top)
                 (qb-palette-color 'panel-bg))
          (apply km/rect (panel-left) canvas-top 2 (- (km/height) canvas-top) (qb-palette-color 'panel-border))
          (line (if (loading? state)
                    "Load a program"
                    (string-append (if program? "Program: " "Memory: ")
                                   (circuit-node-label (room-logic-circuit state) (panel-id p))))
                (+ (panel-left) panel-pad) (+ canvas-top 14) ink)
          (let ((x (+ (panel-left) panel-pad)) (y (- (km/height) 40)))
            (when program?
              (line (string-append "Answer: " (number->string (answer state)) (if (at-stop? state) "  Stopped" "")) x y ink))
            (line (cond ((not (string=? (panel-message p) "")) (panel-message p))
                        ((loading? state) "Up Down choose  Enter loads  Esc goes back")
                        (program? "0-9 number  Left Right operation  U last answer")
                        (else "W word  H number format  C clear"))
                  x (+ y 20) (if (string=? (panel-message p) "") muted (qb-palette-color 'accent-terracotta)))))
        (for-each
         (lambda (t)
           (case (list-ref t 4)
             ((program) (button t "Program (M)" #f))
             ((panel-close) (button t (if (loading? state) "Back" "Close") #f))
             ((panel-row) (draw-row t (list-ref t 5)))
             ((panel-op)
              (let ((op (list-ref t 5)))
                (button t (cdr (assq op '((add . "Add") (and . "And") (or . "Or") (xor . "Xor") (stop . "Stop"))))
                        (eq? op (word-op word)))))
             ((panel-last) (button t (if (word-uses-last? word) "Last answer: yes" "Last answer: no") #f))
             ((panel-number) (box t "Number" (number->string (word-number word))))
             ((panel-word) (box t "Word" (format-word state word)))
             ((panel-entry)
              (let ((e (entry state)))
                (box t (case (entry-kind e) ((number) "Number") ((word) "Word") (else "Name")) (entry-text e))))
             ((panel-run) (button t (if (playing? state) "Pause" "Run") (playing? state)))
             ((panel-load) (button t "Load" #f))
             ((panel-save) (button t "Save" #f))
             ((panel-clear) (button t "Clear" #f))
             ((panel-radix) (button t (if (panel-binary? p) "Show hex" "Show binary") #f))))
         (panel-targets state))))

    ;;; Hit testing & pointer helpers

    (define (hit-pin-at state x y)
      (sync-canvas! state)
      (simplogic/hit-test 0 x y 0 canvas-top (cam-x state) (cam-y state) (zoom state)
                          (or (room-logic-selected-wire state) -1)))

    (define (hit-node-at state x y)
      (sync-canvas! state)
      (simplogic/hit-test 1 x y 0 canvas-top (cam-x state) (cam-y state) (zoom state)
                          (or (room-logic-selected-wire state) -1)))

    (define (hit-wire-at state x y)
      (sync-canvas! state)
      (simplogic/hit-test 2 x y 0 canvas-top (cam-x state) (cam-y state) (zoom state)
                          (or (room-logic-selected-wire state) -1)))

    ;; The handle under the pointer, as (wire-id segment orientation), or #f. Only the selected wire and the wire under
    ;; the pointer show theirs.
    (define (hit-handle-at state x y wire-under)
      (define (handle-of id)
        (let ((h (and id (wire-hit-handle (circuit-wire-points (room-logic-circuit state) id)
                                          (screen->world-x state x) (screen->world-y state y) (/ 9.0 (zoom state))))))
          (and h (list id (car h) (cadr h)))))
      (or (handle-of (room-logic-selected-wire state)) (handle-of wire-under)))

    ;; The segment of a wire closest to a place on the screen, as (wire-id segment orientation). With an orientation,
    ;; only segments that run that way count.
    (define (closest-segment state id x y orientation)
      (let* ((wx (screen->world-x state x))
             (wy (screen->world-y state y))
             (w (circuit-find-wire (room-logic-circuit state) id))
             (boxes (list->vector (wire-boxes w)))
             (distance (lambda (h)
                         (let ((box (vector-ref boxes (car h))))
                           (+ (max 0 (- (car box) wx) (- wx (list-ref box 2)))
                              (max 0 (- (cadr box) wy) (- wy (list-ref box 3))))))))
        (let loop ((handles (wire-segment-handles (wire-points w))) (best #f))
          (cond ((null? handles) (and best (list id (car best) (cadr best))))
                ((and (or (not orientation) (eq? orientation (cadr (car handles))))
                      (or (not best) (< (distance (car handles)) (distance best))))
                 (loop (cdr handles) (car handles)))
                (else (loop (cdr handles) best))))))

    (define (update-hover! state x y)
      (set-hover-handle! state #f)
      (if (in-canvas? state x y)
          (begin
            (sync-canvas! state)
            (let ((res (simplogic/hit-test 4 x y 0 canvas-top (cam-x state) (cam-y state) (zoom state)
                                           (or (room-logic-selected-wire state) -1))))
              (if (pair? res)
                  (begin
                    (set-hover-pin! state (car res))
                    (set-hover-wire! state (cadr res))
                    (let ((h (and (not (car res)) (not (hit-node-at state x y)) (hit-handle-at state x y (cadr res)))))
                      (when h (set-hover-handle! state (cons (car h) (cadr h))))))
                  (begin
                    (set-hover-pin! state #f)
                    (set-hover-wire! state #f)))))
          (begin
            (set-hover-pin! state #f)
            (set-hover-wire! state #f))))

    (define (moved-enough? dx dy)
      (>= (+ (* dx dx) (* dy dy)) drag-threshold-sq))

    (define (pan-by! state dx dy)
      (set-cam-x! state (- (cam-x state) (/ dx (zoom state))))
      (set-cam-y! state (- (cam-y state) (/ dy (zoom state)))))

    (define (right-click-action! state x y)
      (cond ((room-logic-tool state) (set-tool! state #f))
            ((not (eq? (drag-mode state) 'none)) (cancel-drag! state))
            ((in-canvas? state x y)
             (let ((hn (hit-node-at state x y)))
               (if hn
                   (delete-node! state hn)
                   (let ((hw (hit-wire-at state x y)))
                     (when hw (delete-wire! state hw))))))))

    (define (run-target! state target left-down? x y)
      (case (list-ref target 4)
        ((preset) (load-preset! state (list-ref target 5)))
        ((toggle-run)
         (set-running! state (not (running? state)))
         (set-beat! state 0))
        ((step) (tick! state 1))
        ((toggle-wave)
         (set-waveform! state (not (waveform? state)))
         (when (waveform? state) (start-waveform! state))
         (fit-view! state))
        ((fit) (fit-view! state))
        ((delete) (delete-selected! state))
        ((name) (open-name! state #f))
        ((tidy) (tidy! state))
        ((undo) (time-travel! state circuit-undo!))
        ((redo) (time-travel! state circuit-redo!))
        ((program) (open-panel! state))
        ((panel-close) (leave-panel! state))
        ((panel-row) (let ((row (list-ref target 5))) (move-row! state row) (when (loading? state) (load-choice! state))))
        ((panel-op) (choose-op! state (list-ref target 5)))
        ((panel-last) (switch-last! state))
        ((panel-number) (open-entry! state 'number))
        ((panel-word) (open-entry! state 'word))
        ((panel-run) (run-program! state))
        ((panel-load) (open-load! state))
        ((panel-save) (open-entry! state 'name))
        ((panel-clear) (clear-memory! state))
        ((panel-radix) (switch-radix! state))
        ((palette)
         (let ((kind (list-ref target 5)))
           (set-last-kind! state kind)
           (if left-down?
               (begin
                 (set-drag-mode! state 'palette)
                 (set-drag-kind! state kind)
                 (set-drag-start-x! state x)
                 (set-drag-start-y! state y)
                 (set-drag-moved?! state #f))
               (set-tool! state (if (eq? (room-logic-tool state) kind) #f kind)))))))

    ;;; Tips

    ;; What each kind of part does. The last item is for the parts with a table: the output, as 0 or 1, for each row. The
    ;; rows count up in binary, with input A as the high bit.
    (define part-abouts
      '((INPUT "A switch to turn on and off.")
        (CLOCK "Turns on and off all by itself.")
        (OUTPUT "A light. It is on when its wire is on." 0 1)
        (DELAY "Passes on what comes in, a little later.")
        (NOT "Turns on into off, and off into on." 1 0)
        (BUFFER "Passes on what comes in." 0 1)
        (AND "On only when both sides are on." 0 0 0 1)
        (OR "On when one side is on, or both." 0 1 1 1)
        (NAND "Off only when both sides are on." 1 1 1 0)
        (NOR "On only when both sides are off." 1 0 0 0)
        (XOR "On when the two sides are different." 0 1 1 0)
        (XNOR "On when the two sides are the same." 1 0 0 1)
        (MUX2 "Picks which of 2 wires gets through.")
        (MUX4 "Picks which of 4 wires gets through.")
        (DEC2 "Turns on one of its 4 wires.")
        (DEC3 "Turns on one of its 8 wires.")
        (RAM "Remembers a list of numbers.")
        (DFF "Remembers on or off until the clock ticks.")
        (IC "A whole circuit in one box.")))

    (define (part-about kind)
      (let* ((about (cdr (assq kind part-abouts))) (outs (cdr about)))
        (define (cell on) (if (= on 1) "on  " "off "))
        (define (rows prefixes)
          (apply string-append
                 (map (lambda (prefix out) (string-append "\n" prefix (if (= out 1) "on" "off"))) prefixes outs)))
        (string-append (car about)
                       (case (length outs)
                         ((0) "")
                         ((2) (string-append "\nin  out" (rows (map cell '(0 1)))))
                         (else
                          (string-append "\nA   B   out"
                                         (rows (map (lambda (a b) (string-append (cell a) (cell b))) '(0 0 1 1) '(0 1 0 1)))))))))

    ;; The tip for what is under the pointer on the canvas. Only that, because the computer has hundreds of parts.
    (define (canvas-tip state circuit-key)
      (let* ((x (pointer-x state)) (y (pointer-y state)) (c (room-logic-circuit state)) (pin (room-logic-hover-pin state))
             (id (and (not pin) (hit-node-at state x y))) (tool (room-logic-tool state)))
        (define (tip . words) (apply make-tip (list (- x 8) (- y 8) 16 16) words))
        (cond (pin
               (if (= (cadr pin) 1)
                   (tip "Out pin" "Drag from here to an in pin to make a wire." #f)
                   (tip "In pin" "Drag from here to an out pin to make a wire." #f)))
              ((and id (eq? (circuit-node-kind c id) 'INPUT))
               (tip (circuit-node-label c id)
                    (if (circuit-node-state c id) "Click to turn this switch off." "Click to turn this switch on.")
                    (and (eqv? id (focus state)) (circuit-key "Space"))))
              (id (tip (circuit-node-label c id) (part-about (circuit-node-kind c id)) #f))
              ((or (room-logic-hover-wire state) (room-logic-hover-handle state))
               (tip "Wire" "Drag it to a new place, or click it to pick it." #f))
              (tool
               (tip "Table" (string-append "Click to put the " (symbol->string tool) " here.") #f))
              (else (tip "Table" "Put parts here. The mouse wheel makes them bigger or smaller." #f)))))

    (define (room-logic-tips state)
      (define c (room-logic-circuit state))
      (define typing? (or (naming state) (entry state)))
      (define (key name) (and (not typing?) name)) ; for the keys that work with the panel open too
      (define (circuit-key name) (and (not (panel state)) (key name)))
      (define picked? (or (room-logic-selected-node state) (room-logic-selected-wire state)))
      (define (about action . args)
        (case action
          ((name-field) (list "Name" "Type a name. Enter keeps it, and Esc does not." "Enter"))
          ((preset)
           (let ((info (list-ref presets (- (car args) 1))))
             (list (car info) (list-ref info 3) (circuit-key (number->string (car args))))))
          ((toggle-run)
           (if (running? state)
               (list "Pause" "Make the circuit wait." (circuit-key "P"))
               (list "Play" "Make the circuit go by itself." (circuit-key "P"))))
          ((step) (list "Step" "Go one tick ahead." (key ".")))
          ((toggle-wave)
           (if (waveform? state)
               (list "Wave" "Hide the lines at the bottom." (circuit-key "W"))
               (list "Wave" "Draw lines that go up when something is on." (circuit-key "W"))))
          ((fit) (list "Fit" "Show the whole circuit." (circuit-key "R")))
          ((delete)
           (list "Delete" (if picked? "Take away what you picked." "Click a part or a wire first, then take it away.")
                 (circuit-key "Del")))
          ((name)
           (list "Name" (if (room-logic-selected-node state) "Give this part a new name." "Click a part first, then name it.")
                 (circuit-key "N")))
          ((tidy) (list "Tidy" "Make the wires neat." (circuit-key "T")))
          ((undo) (list "Undo" "Take back the last change." (key "Ctrl+Z")))
          ((redo) (list "Redo" "Bring back what you took back." (key "Ctrl+Y")))
          ((palette)
           (list (symbol->string (car args)) (part-about (car args))
                 (and (eq? (car args) (or (room-logic-tool state) (last-kind state))) (circuit-key "G"))))
          ((program) (list "Program" "See the words in this memory." (circuit-key "M")))
          ((panel-close)
           (if (loading? state)
               (list "Back" "Go back to the words." (key "Esc"))
               (list "Close" "Go back to the whole circuit." (key "Esc"))))
          ((panel-row)
           (if (loading? state)
               (list (list-ref (choices state) (car args)) "Load this program."
                     (and (= (car args) (selected-row state)) (key "Enter")))
               (list (string-append "Word " (number->string (car args))) "Pick this word to change it." #f)))
          ((panel-op)
           (case (car args)
             ((add) (list "Add" "Add the number to the answer." #f))
             ((and) (list "And" "Keep what is on in both numbers." #f))
             ((or) (list "Or" "Keep what is on in one number, or both." #f))
             ((xor) (list "Xor" "Keep what is on in only one number." #f))
             (else (list "Stop" "End the program here." #f))))
          ((panel-last)
           (list "Last answer"
                 (if (word-uses-last? (selected-word state)) "Start again from 0 here." "Go on from the last answer here.")
                 (key "U")))
          ((panel-number) (list "Number" "Type a new number for this word." (key "Enter")))
          ((panel-word) (list "Word" "Type the whole word yourself." (key "W")))
          ((panel-entry) (list "Typing" "Type here. Enter keeps it, and Esc does not." "Enter"))
          ((panel-run)
           (if (playing? state)
               (list "Pause" "Make the program wait." (key "P"))
               (list "Run" "Start the program." (key "P"))))
          ((panel-load) (list "Load" "Choose another program." (key "L")))
          ((panel-save)
           (if typing? (list "Save" "Keep the program with this name." "Enter") (list "Save" "Keep this program." "Ctrl+S")))
          ((panel-clear) (list "Clear" "Turn every word into 0." (key "C")))
          (else
           (if (panel-binary? (panel state))
               (list "Show hex" "Write the words in a short way." (key "H"))
               (list "Show binary" "Write the words with only 0 and 1." (key "H"))))))
      (append (if (in-canvas? state (pointer-x state) (pointer-y state)) (list (canvas-tip state circuit-key)) '())
              (target-tips (room-logic-targets state) about)))

    ;;; One frame

    (define (use-right-button! state x y dx dy pan-drag? right-click?)
      (cond (right-click?
             (if (not pan-drag?)
                 (begin
                   (cancel-rdrag! state)
                   (right-click-action! state x y))
                 (begin
                   (set-rdrag-active?! state #t)
                   (set-rdrag-start-x! state x)
                   (set-rdrag-start-y! state y)
                   (set-rdrag-acc-dx! state dx)
                   (set-rdrag-acc-dy! state dy)
                   (set-rdrag-moved?! state (moved-enough? dx dy))
                   (when (and (rdrag-moved? state) (in-canvas? state x y))
                     (pan-by! state dx dy)))))
            (pan-drag?
             (if (rdrag-active? state)
                 (if (rdrag-moved? state)
                     (when (in-canvas? state x y) (pan-by! state dx dy))
                     (let* ((adx (+ (rdrag-acc-dx state) dx))
                            (ady (+ (rdrag-acc-dy state) dy))
                            (tdx (- x (rdrag-start-x state)))
                            (tdy (- y (rdrag-start-y state))))
                       (set-rdrag-acc-dx! state adx)
                       (set-rdrag-acc-dy! state ady)
                       (when (or (moved-enough? adx ady) (moved-enough? tdx tdy))
                         (set-rdrag-moved?! state #t)
                         (when (in-canvas? state x y)
                           (if (and (= adx 0) (= ady 0))
                               (pan-by! state tdx tdy)
                               (pan-by! state adx ady))))))
                 (when (in-canvas? state x y) (pan-by! state dx dy))))
            ((rdrag-active? state)
             (let ((was-moved? (or (rdrag-moved? state)
                                   (moved-enough? (- x (rdrag-start-x state)) (- y (rdrag-start-y state))))))
               (cancel-rdrag! state)
               (unless was-moved? (right-click-action! state x y))))))

    (define (use-left-press! state x y left-down?)
      (cancel-drag! state)
      (let ((target (target-at (room-logic-targets state) x y))
            (last (and (<= (click-age state) double-click-seconds) (last-click state))))
        (set-last-click! state #f)
        (cond (target (run-target! state target left-down? x y))
              ((in-canvas? state x y)
               (let ((hp (hit-pin-at state x y))
                     (hn (hit-node-at state x y))
                     (hw (hit-wire-at state x y))
                     (c (room-logic-circuit state)))
                 (define handle
                   (and (not hp) (not hn)
                        (or (hit-handle-at state x y hw) (and hw (closest-segment state hw x y #f)))))
                 (cond (hp
                        (when left-down?
                          (set-drag-mode! state 'wire-create)
                          (set-wire-start-pin! state hp)))
                       (hn
                        (set-sel-node! state hn)
                        (set-sel-wire! state #f)
                        (when (eq? (circuit-node-kind c hn) 'INPUT) (set-focus! state hn))
                        (cond ((and last (eqv? (car last) hn)) (use-double-click! state hn (cdr last)))
                              (left-down?
                               (set-drag-mode! state 'node)
                               (set-drag-node! state hn)
                               (set-drag-start-x! state x)
                               (set-drag-start-y! state y)
                               (set-drag-orig-x! state (circuit-node-x c hn))
                               (set-drag-orig-y! state (circuit-node-y c hn))
                               (set-drag-shapes! state (wire-shapes (circuit-node-connected-wires c hn))))
                              (else
                               (note-click! state hn)
                               (when (eq? (circuit-node-kind c hn) 'INPUT)
                                 (toggle-switch! state)))))
                       (handle
                        (set-sel-wire! state (car handle))
                        (set-sel-node! state #f)
                        (when left-down?
                          (set-drag-mode! state 'wire-segment)
                          (set-drag-handle! state handle)
                          (set-drag-start-x! state x)
                          (set-drag-start-y! state y)
                          (set-drag-shapes! state (wire-shapes (list (circuit-find-wire c (car handle)))))))
                       ((room-logic-tool state)
                        (place-gate-at! state (room-logic-tool state) x y))
                       (else
                        (set-sel-node! state #f)
                        (set-sel-wire! state #f))))))))

    (define (use-left-drag! state x y left-down? left-released?)
      (case (drag-mode state)
        ((palette)
         (if left-down?
             (when (moved-enough? (- x (drag-start-x state)) (- y (drag-start-y state)))
               (set-drag-moved?! state #t))
             (let ((kind (drag-kind state)))
               (cancel-drag! state)
               (when left-released?
                 (if (in-canvas? state x y)
                     (begin
                       (place-gate-at! state kind x y)
                       (set-tool! state #f))
                     (let ((target (target-at (room-logic-targets state) x y)))
                       (when (and target (eq? (list-ref target 4) 'palette) (eq? (list-ref target 5) kind))
                         (set-tool! state (if (eq? (room-logic-tool state) kind) #f kind)))))))))
        ((node)
         (let ((id (drag-node state))
               (c (room-logic-circuit state)))
           (cond ((not (and id (circuit-find-node c id))) (cancel-drag! state))
                 (left-down?
                  (when (moved-enough? (- x (drag-start-x state)) (- y (drag-start-y state)))
                    (set-drag-moved?! state #t))
                  (when (drag-moved? state) (move-dragged-node! state id x y)))
                 (else
                  (let ((moved? (or (drag-moved? state)
                                    (moved-enough? (- x (drag-start-x state)) (- y (drag-start-y state))))))
                    (when left-released?
                      (if moved?
                          (move-dragged-node! state id x y)
                          (begin
                            (note-click! state id)
                            (when (eq? (circuit-node-kind c id) 'INPUT)
                              (set-focus! state id)
                              (toggle-switch! state)))))
                    (cancel-drag! state))))))
        ((wire-segment)
         (when (moved-enough? (- x (drag-start-x state)) (- y (drag-start-y state)))
           (set-drag-moved?! state #t))
         (cond ((not (circuit-find-wire (room-logic-circuit state) (car (drag-handle state)))) (cancel-drag! state))
               (else
                (when (and (drag-moved? state) (or left-down? left-released?)) (move-dragged-wire! state x y))
                (unless left-down? (cancel-drag! state)))))
        ((wire-create)
         (unless left-down?
           (let ((start (wire-start-pin state)))
             (cancel-drag! state)
             (when left-released?
               (sync-canvas! state)
               (let ((dst (and (in-canvas? state x y) (hit-pin-at state x y))))
                 (when (compatible-pin? start dst) (connect-pins! state start dst)))))))))

    (define (use-pointer! state x y dx dy click? pan-drag? wheel left-down? left-released? right-click?)
      (set-pointer-x! state x)
      (set-pointer-y! state y)
      (update-hover! state x y)
      (unless (and (or click? right-click?)
                   (or (and (naming state) (press-in-naming! state x y))
                       (and (entry state) (press-in-entry! state x y))))
        (use-right-button! state x y dx dy pan-drag? right-click?)
        (when (and (in-canvas? state x y) (not (= wheel 0)))
          (zoom-at! state x y (if (> wheel 0) 1.12 (/ 1 1.12))))
        (when (and (panel state) (not (= wheel 0)) (>= x (panel-left)) (>= y canvas-top))
          (scroll-to! state (+ (panel-first (panel state)) (if (> wheel 0) -3 3))))
        (cond (click? (use-left-press! state x y left-down?))
              ((not (eq? (drag-mode state) 'none)) (use-left-drag! state x y left-down? left-released?))))
      (unless (= (shown-topology state) (circuit-topology-version (room-logic-circuit state)))
        (update-hover! state x y)))

    (define (use-keys! state sticky pressed? shift?)
      (for-each (lambda (number) (when (pressed? (+ 48 number)) (load-preset! state number))) '(1 2 3 4 5 6 7))
      (when (pressed? key-tab)
        (let ((armed? (sticky-shift-consume! sticky))) (move-focus! state (or shift? armed?))))
      (when (pressed? 32) (toggle-switch! state))
      (when (pressed? 112) ; p
        (set-running! state (not (running? state)))
        (set-beat! state 0))
      (when (pressed? 46) (tick! state 1)) ; .
      (when (pressed? 119) ; w
        (set-waveform! state (not (waveform? state)))
        (when (waveform? state) (start-waveform! state))
        (fit-view! state))
      (when (pressed? 103) (add-gate! state)) ; g
      (when (pressed? 114) (fit-view! state)) ; r
      (when (pressed? 116) (tidy! state)) ; t
      (when (pressed? 110) (open-name! state #t)) ; n
      (when (pressed? 109) (open-panel! state)) ; m
      (when (or (pressed? key-backspace) (pressed? key-delete)) (delete-selected! state))
      (when (pressed? key-escape)
        (set-tool! state #f)
        (cancel-drag! state)
        (set-sel-node! state #f)
        (set-sel-wire! state #f)))

    (define (pointer-ref ptr idx default)
      (if (> (length ptr) idx) (list-ref ptr idx) default))

    ;; Call after sticky-input-update!. Tests can pass the key codes pressed this frame, the modifier bits, and the
    ;; pointer as (x y dx dy click? pan-drag? wheel [left-down? left-released? right-click?]), and
    ;; then the text typed this frame.
    (define (room-logic-update! state dt sticky . input)
      (let ((pressed? (if (pair? input) (lambda (code) (and (memv code (car input)) #t)) km/key-pressed?))
            (typed (cond ((null? input) (qb/text-input)) ((pair? (list-tail input 3)) (list-ref input 3)) (else "")))
            (mods (if (pair? input) (cadr input) (km/mods)))
            (ptr (if (pair? input)
                     (list-ref input 2)
                     (list (km/mouse-x) (km/mouse-y) (km/mouse-dx) (km/mouse-dy)
                           (km/mouse-pressed? 0)
                           (or (km/mouse-down? 1) (km/mouse-down? 2))
                           (km/scroll-y)
                           (km/mouse-down? 0)
                           (km/mouse-released? 0)
                           (km/mouse-pressed? 2)))))
        (when (running? state) (advance! state dt))
        (set-click-age! state (+ (click-age state) (max 0 dt)))
        (cond ((naming state)
               (use-name-keys! state pressed? (if (pair? input) (pressed? 110) (km/key-down? 110)) typed sticky))
              ((entry state) (use-entry-keys! state pressed? typed sticky))
              ;; With Ctrl, Alt, or the system key held, a key is a shortcut for something else.
              ((<= mods mod-shift)
               (if (panel state)
                   (use-panel-keys! state sticky pressed? typed)
                   (use-keys! state sticky pressed? (odd? mods))))
              ((memv mods (list mod-ctrl mod-gui (+ mod-ctrl mod-shift) (+ mod-gui mod-shift)))
               (cond ((or (pressed? 121) (and (odd? mods) (pressed? 122))) (time-travel! state circuit-redo!)) ; y, Shift+Z
                     ((pressed? 122) (time-travel! state circuit-undo!)) ; z
                     ((and (pressed? 115) (shows-program? state) (not (loading? state))) (open-entry! state 'name))))) ; s
        (use-pointer! state
                      (list-ref ptr 0) (list-ref ptr 1) (list-ref ptr 2) (list-ref ptr 3)
                      (list-ref ptr 4) (list-ref ptr 5) (list-ref ptr 6)
                      (pointer-ref ptr 7 #f) (pointer-ref ptr 8 #f) (pointer-ref ptr 9 #f))))

    ;;; Drawing

    (define (text-width text scale) (* scale (max 0 (- (* 6 (string-length text)) 1))))

    (define (in-rect? x y tx ty tw th)
      (and (<= tx x) (< x (+ tx tw)) (<= ty y) (< y (+ ty th))))

    (define (flatten-points pts)
      (let loop ((cur pts) (acc '()))
        (if (null? cur)
            (reverse acc)
            (let ((p (car cur)))
              (loop (cdr cur) (cons (cdr p) (cons (car p) acc)))))))

    (define (wire-preview-flat state)
      (if (and (eq? (drag-mode state) 'wire-create) (wire-start-pin state))
          (let* ((start (wire-start-pin state))
                 (hp (room-logic-hover-pin state))
                 (sdir (cadr start))
                 (swx (list-ref start 3))
                 (swy (list-ref start 4))
                 (snap? (compatible-pin? start hp))
                 (ex (if snap? (list-ref hp 3) (wire-snap-grid (screen->world-x state (pointer-x state)) grid)))
                 (ey (if snap? (list-ref hp 4) (wire-snap-grid (screen->world-y state (pointer-y state)) grid))))
            (if (and (= swx ex) (= swy ey))
                '()
                (flatten-points (if (= sdir 1)
                                    (wire-auto-route swx swy ex ey grid)
                                    (wire-auto-route ex ey swx swy grid)))))
          '()))

    (define (draw-ribbon state)
      (let* ((paper (qb-palette-color 'canvas-bg))
             (ink (qb-palette-color 'ink))
             (muted (qb-palette-color 'muted-ink))
             (teal (qb-palette-color 'accent-teal))
             (ochre (qb-palette-color 'accent-ochre))
             (terra (qb-palette-color 'accent-terracotta))
             (sky (qb-palette-color 'accent-sky))
             (px (pointer-x state))
             (py (pointer-y state))
             (label (switch-label state))
             (on? (switch-on? state))
             (deletable? (or (room-logic-selected-node state) (room-logic-selected-wire state))))
        (qb-draw-room-header (string-append (if (number? (preset state)) (string-append (number->string (preset state)) " ") "")
                                            (car (preset-info state)))
                             (string-append "Tick " (number->string (circuit-tick-count (room-logic-circuit state))))
                             (string-append "1-7 circuit  G gate  N name  Del remove  T tidy  R fit"
                                            (if (computer state) "  M memory" "")))
        (apply km/rect 0 48 (km/width) 40 (qb-palette-color 'panel-bg))
        (apply km/rect 0 87 (km/width) 1 (qb-palette-color 'panel-border))
        (for-each
         (lambda (t)
           (let ((tx (car t)) (ty (cadr t)) (tw (list-ref t 2)) (th (list-ref t 3)) (action (list-ref t 4)))
             (unless (eq? action 'palette)
               (let ((hov? (in-rect? px py tx ty tw th)))
                 (case action
                   ((preset)
                    (let* ((n (list-ref t 5))
                           (active? (eqv? n (preset state))))
                      (qb-draw-pill tx ty tw th (number->string n)
                                    (cond (active? teal) (hov? ochre) (else paper))
                                    (if active? paper ink))))
                   ((toggle-run)
                    (qb-draw-pill tx ty tw th (if (running? state) "Pause" "Play")
                                  (cond ((running? state) teal) (hov? ochre) (else muted))
                                  (if (and hov? (not (running? state))) ink paper)))
                   ((step)
                    (qb-draw-pill tx ty tw th "Step" (if hov? ochre paper) ink))
                   ((toggle-wave)
                    (qb-draw-pill tx ty tw th "Wave"
                                  (cond ((waveform? state) teal) (hov? ochre) (else paper))
                                  (if (waveform? state) paper ink)))
                   ((fit)
                    (qb-draw-pill tx ty tw th "Fit" (if hov? ochre paper) ink))
                   ((delete)
                    (qb-draw-pill tx ty tw th "Delete"
                                  (cond ((and deletable? hov?) ochre)
                                        (deletable? terra)
                                        (else paper))
                                  (cond ((and deletable? (not hov?)) paper)
                                        (deletable? ink)
                                        (else muted))))
                   ((name)
                    (let ((ready? (room-logic-selected-node state)))
                      (qb-draw-pill tx ty tw th "Name"
                                    (cond ((and ready? hov?) ochre) (ready? teal) (else paper))
                                    (cond ((not ready?) muted) (hov? ink) (else paper)))))
                   ((tidy)
                    (qb-draw-pill tx ty tw th "Tidy" (if hov? ochre paper) ink))
                   ((undo redo)
                    (let ((ready? ((if (eq? action 'undo) circuit-can-undo? circuit-can-redo?)
                                   (room-logic-circuit state))))
                      (qb-draw-pill tx ty tw th (if (eq? action 'undo) "Undo" "Redo")
                                    (if (and ready? hov?) ochre paper) (if ready? ink muted)))))))))
         (room-logic-targets state))
        (let ((show-switch? (and label (>= (km/width) 1014))))
          (when show-switch?
            (qb-draw-pill 848 54 150 28 (string-append label (if on? " = 1" " = 0"))
                          (if on? terra sky) paper))
          (let* ((long-hint "Tab switch  Space toggle  P play  . step  W wave")
                 (short-hint "Tab switch  Space flip")
                 (left-edge (if show-switch? 1000 848))
                 (hint (cond ((> (- (km/width) 16 (text-width long-hint 2)) left-edge) long-hint)
                             ((> (- (km/width) 16 (text-width short-hint 2)) left-edge) short-hint)
                             (else #f))))
            (when hint
              (apply km/text hint (- (km/width) 16 (text-width hint 2)) 61 2 muted))))))

    (define (draw-palette state)
      (let* ((paper (qb-palette-color 'canvas-bg))
             (ink (qb-palette-color 'ink))
             (muted (qb-palette-color 'muted-ink))
             (ochre (qb-palette-color 'accent-ochre))
             (terra (qb-palette-color 'accent-terracotta))
             (px (pointer-x state))
             (py (pointer-y state))
             (active-tool (room-logic-tool state))
             (dragging-kind (and (eq? (drag-mode state) 'palette) (drag-kind state)))
             (palette-end 88))
        (apply km/rect 0 ribbon-height (km/width) palette-height (qb-palette-color 'panel-bg))
        (apply km/rect 0 (- canvas-top 1) (km/width) 1 (qb-palette-color 'panel-border))
        (apply km/text "GATES" 16 101 2 muted)
        (for-each
         (lambda (t)
           (when (eq? (list-ref t 4) 'palette)
             (let* ((tx (car t)) (ty (cadr t)) (tw (list-ref t 2)) (th (list-ref t 3))
                    (kind (list-ref t 5))
                    (active? (or (eq? active-tool kind) (eq? dragging-kind kind)))
                    (hov? (in-rect? px py tx ty tw th)))
               (set! palette-end (max palette-end (+ tx tw)))
               (qb-draw-pill tx ty tw th (symbol->string kind)
                             (cond (active? terra) (hov? ochre) (else paper))
                             (if active? paper ink)))))
         (room-logic-targets state))
        (let ((hint (cond ((or (naming state) (entry state)) "Enter saves  Esc cancels")
                          ((eq? (drag-mode state) 'wire-create) "Drop on pin to wire")
                          ((eq? (drag-mode state) 'wire-segment) "Drop to place wire")
                          (active-tool (string-append "Place " (symbol->string active-tool) " on canvas"))
                          (else "Click/drag gate  Drag pins to wire"))))
          (when (> (- (km/width) 16 (text-width hint 2)) (+ palette-end 16))
            (apply km/text hint (- (km/width) 16 (text-width hint 2)) 101 2 muted)))))

    ;; Simplogic draws the period of a clock where other parts have their name, so a new name goes below that.
    (define (draw-clock-names state)
      (let* ((z (zoom state)) (plain (default-name 'CLOCK)))
        (when (>= z 0.35) ; as Simplogic does for the other names
          (km/push-clip 0 canvas-top (km/width) (canvas-height state))
          (for-each
           (lambda (n)
             (when (and (eq? (node-kind n) 'CLOCK) (not (string=? (node-label n) plain)))
               (let ((corner (room-logic-world->screen state (node-x n) (node-y n))))
                 (km/text (node-label n) (+ (car corner) (* 10 z)) (+ (cdr corner) (* 28 z)) (max 1.0 (min 2.0 (* 1.35 z)))
                          232 238 248 255))))
           (circuit-nodes (room-logic-circuit state)))
          (km/pop-clip))))

    (define (draw-naming state)
      (let ((field (naming state)))
        (when field
          (apply qb-draw-text-field
                 (append (naming-rect state) (list (naming-text field) (naming-at field) (naming-all? field)))))))

    (define (draw-focus-ring state)
      (let ((n (and (focus state) (circuit-find-node (room-logic-circuit state) (focus state)))))
        (when n
          (let* ((z (zoom state))
                 (corner (room-logic-world->screen state (- (node-x n) 6) (- (node-y n) 6))))
            (km/push-clip 0 canvas-top (km/width) (canvas-height state))
            (apply km/rect-lines (car corner) (cdr corner) (* z (+ (node-width n) 12)) (* z (+ (node-height n) 12)) 3
                   (qb-palette-color 'accent-ochre))
            (km/pop-clip)))))

    (define (draw-ghost-gate state)
      (let ((kind (cond ((eq? (drag-mode state) 'palette) (drag-kind state))
                        ((and (room-logic-tool state)
                              (eq? (drag-mode state) 'none)
                              (in-canvas? state (pointer-x state) (pointer-y state)))
                         (room-logic-tool state))
                        (else #f))))
        (when kind
          (let ((px (pointer-x state))
                (py (pointer-y state))
                (ochre (qb-palette-color 'accent-ochre))
                (ink (qb-palette-color 'ink)))
            (if (in-canvas? state px py)
                (let* ((gw (kind-width kind))
                       (gh (kind-height kind))
                       (wx (wire-snap-grid (- (screen->world-x state px) (* 0.5 gw)) grid))
                       (wy (wire-snap-grid (- (screen->world-y state py) (* 0.5 gh)) grid))
                       (corner (room-logic-world->screen state wx wy))
                       (sw (* (zoom state) gw))
                       (sh (* (zoom state) gh))
                       (fill (list (car ochre) (cadr ochre) (list-ref ochre 2) 80)))
                  (km/push-clip 0 canvas-top (km/width) (canvas-height state))
                  (apply km/rect (car corner) (cdr corner) sw sh fill)
                  (apply km/rect-lines (car corner) (cdr corner) sw sh 2 ochre)
                  (apply km/text (symbol->string kind) (+ (car corner) 6) (+ (cdr corner) 6) 1 ink)
                  (km/pop-clip))
                (when (eq? (drag-mode state) 'palette)
                  (qb-draw-pill (- px 38) (- py 14) 76 28 (symbol->string kind)
                                (qb-palette-color 'accent-terracotta)
                                (qb-palette-color 'canvas-bg))))))))

    ;; Newest ticks at the right edge. The names take the left part, as wide as simplogic_canvas.c makes it.
    (define (draw-waveform state)
      (let* ((w (km/width))
             (h (waveform-height state))
             (tick (circuit-tick-count (room-logic-circuit state)))
             (ticks-shown (/ (- w (min 196 (max 120 (* 0.28 w))) 2) 16.0)))
        (simplogic/draw-waveform! 0 (- (km/height) h) w h 16.0 (max 0.0 (- (+ tick 2) ticks-shown)) tick #t #t 0)))

    ;; The handle to highlight, as (wire-id . segment), or #f. Segments get new numbers as a dragged wire gains and loses
    ;; corners, so this looks for the one at the pointer.
    (define (active-handle state)
      (case (drag-mode state)
        ((none) (room-logic-hover-handle state))
        ((wire-segment)
         (let ((h (closest-segment state (car (drag-handle state)) (pointer-x state) (pointer-y state)
                                   (list-ref (drag-handle state) 2))))
           (and h (cons (car h) (cadr h)))))
        (else #f)))

    (define (room-logic-draw state)
      (apply km/clear (qb-palette-color 'canvas-bg))
      (sync-canvas! state)
      (let* ((hp (room-logic-hover-pin state))
             (sel-n (room-logic-selected-node state))
             (handle (active-handle state))
             (drag-code (case (drag-mode state)
                          ((palette) 2)
                          ((node) 3)
                          ((wire-create) 4)
                          (else (if handle 5 0))))) ; 5 highlights the handle
        (simplogic/draw-canvas! 0 canvas-top (km/width) (canvas-height state) (cam-x state) (cam-y state) (zoom state)
                                (if sel-n (list sel-n) '())
                                (or (room-logic-selected-wire state) -1)
                                (or (room-logic-hover-wire state) -1)
                                (if hp (car hp) -1)
                                (if hp (cadr hp) -1)
                                (if hp (list-ref hp 2) -1)
                                drag-code (if handle (car handle) -1) (if handle (cdr handle) 0)
                                (wire-preview-flat state) #f 0 0 0 0))
      (draw-clock-names state)
      (draw-focus-ring state)
      (draw-ghost-gate state)
      (draw-naming state)
      (when (waveform? state) (draw-waveform state))
      (draw-panel state)
      (draw-ribbon state)
      (draw-palette state))))
