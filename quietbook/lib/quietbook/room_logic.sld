;;; (quietbook room-logic) — a gate lab on summa's Simplogic: seven circuits, switches to flip, palette editing, and a live waveform.
;;; Simplogic simulates, routes, and draws. This room handles circuits, interactive editing, palette placement, and the camera.
(define-library (quietbook room-logic)
  (export room-logic-init room-logic-update! room-logic-draw room-logic-state-summary room-logic-tips room-logic-circuit
          room-logic-world->screen room-logic-targets room-logic-tool room-logic-selected-node
          room-logic-selected-wire room-logic-hover-pin room-logic-hover-wire room-logic-hover-handle
          room-logic-editing?)
  (import (scheme base) (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input)
          (simplogic kernel) (simplogic routing) (simplogic canvas))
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

    ;; (name make running?). The ones that start running have a beat of their own.
    (define presets
      (list (list "Light Switch" light-switch #f)
            (list "Half Adder" preset-half-adder #f)
            (list "SR Latch" preset-sr-latch #f)
            (list "Blinking Oscillator" preset-repeater-oscillator #t)
            (list "MUX 4:1" preset-mux4 #f)
            (list "Decoder 2:4" preset-decoder24 #f)
            (list "16-Bit Computer" preset-16bit-computer #t)))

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

    ;; `preset` counts from 1. `focus` is the id of the selected switch, or #f. `beat` is the part of a tick that has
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
                  naming last-click click-age)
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
      (naming room-logic-editing? set-naming!) ; or #f
      (last-click last-click set-last-click!)
      (click-age click-age set-click-age!))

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

    (define (room-logic-init)
      (let ((state (make-logic 1 #f #f #f 0 #f 0 0.0 0.0 1.0 -1 -1
                               #f 'AND #f #f #f #f #f 0.0 0.0
                               'none #f #f 0.0 0.0 0.0 0.0 #f
                               '() #f #f
                               #f #f #f 0.0 0.0 0.0 0.0
                               #f #f 0)))
        (load-preset! state 1)
        state))

    (define (preset-info state) (list-ref presets (- (preset state) 1)))

    (define (keep keep? items)
      (cond ((null? items) '())
            ((keep? (car items)) (cons (car items) (keep keep? (cdr items))))
            (else (keep keep? (cdr items)))))

    (define (switch-ids state)
      (map node-id (keep (lambda (n) (eq? (node-kind n) 'INPUT)) (circuit-nodes (room-logic-circuit state)))))

    (define (load-preset! state number)
      (set-preset! state number)
      (let ((c ((cadr (preset-info state)))))
        (route-wires! c)
        (set-circuit! state c)
        (set-first-count! state (circuit-node-count c)))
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

    (define (room-logic-tips state) '()) ; none yet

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
          (naming . ,(and (room-logic-editing? state) (naming-text (room-logic-editing? state)))))))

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
      (and (<= 0 x) (< x (km/width)) (<= canvas-top y) (< y (+ canvas-top (canvas-height state)))))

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
                   (w (km/width))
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
        (append (if (room-logic-editing? state) (list (append (naming-rect state) '(name-field))) '())
                preset-targets action-targets palette-targets)))

    ;; Where the name field is, as (x y width height): over the top of its part, or as close to it as the canvas goes.
    (define (naming-rect state)
      (let* ((field (room-logic-editing? state))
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
          (set-focus! state (and (pair? ids) (car ids))))))

    ;; `step!` is circuit-undo! or circuit-redo!. Both put back the whole circuit: switches and the tick count too.
    (define (time-travel! state step!)
      (cancel-drag! state)
      (when (step! (room-logic-circuit state))
        (forget-missing! state)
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
      (let* ((field (room-logic-editing? state))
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
      (let* ((field (room-logic-editing? state)) (n-held? (and (naming-n-held? field) n-down?)))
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
      (let* ((field (room-logic-editing? state))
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
      (unless (and (room-logic-editing? state) (or click? right-click?) (press-in-naming! state x y))
        (use-right-button! state x y dx dy pan-drag? right-click?)
        (when (and (in-canvas? state x y) (not (= wheel 0)))
          (zoom-at! state x y (if (> wheel 0) 1.12 (/ 1 1.12))))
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
        (cond ((room-logic-editing? state)
               (use-name-keys! state pressed? (if (pair? input) (pressed? 110) (km/key-down? 110)) typed sticky))
              ;; With Ctrl, Alt, or the system key held, a key is a shortcut for something else.
              ((<= mods mod-shift) (use-keys! state sticky pressed? (odd? mods)))
              ((memv mods (list mod-ctrl mod-gui (+ mod-ctrl mod-shift) (+ mod-gui mod-shift)))
               (cond ((or (pressed? 121) (and (odd? mods) (pressed? 122))) (time-travel! state circuit-redo!)) ; y, Shift+Z
                     ((pressed? 122) (time-travel! state circuit-undo!))))) ; z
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
        (qb-draw-room-header (string-append (number->string (preset state)) " " (car (preset-info state)))
                             (string-append "Tick " (number->string (circuit-tick-count (room-logic-circuit state))))
                             "1-7 circuit  G gate  N name  Del remove  T tidy  R fit")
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
                           (active? (= n (preset state))))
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
        (let ((hint (cond ((room-logic-editing? state) "Enter saves  Esc cancels")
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
      (let ((field (room-logic-editing? state)))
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
      (draw-ribbon state)
      (draw-palette state))))
