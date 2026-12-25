;;; (quietbook room-logic) — a gate lab on summa's Simplogic: seven circuits, switches to flip, and a live waveform.
;;; Simplogic simulates, routes, and draws. This room only picks circuits, places parts, and moves the camera.
(define-library (quietbook room-logic)
  (export room-logic-init room-logic-update! room-logic-draw room-logic-state-summary room-logic-circuit
          room-logic-world->screen)
  (import (scheme base) (quietbook komodo) (quietbook theme) (quietbook input)
          (simplogic kernel) (simplogic routing) (simplogic canvas))
  (begin
    ;;; Parts. Sizes and pin places match simplogic_canvas.c, which does not share them with Scheme.

    (define grid 20.0)
    (define gate-kinds '(AND OR NAND NOR XOR XNOR))

    ;; A kind's place in this list is its code in simplogic_canvas.c.
    (define kind-codes
      '(INPUT CLOCK OUTPUT DELAY NOT BUFFER AND OR NAND NOR XOR XNOR MUX2 MUX4 DEC2 DEC3 RAM DFF IC))
    (define (kind->code kind) (- (length kind-codes) (length (memq kind kind-codes))))

    (define (node-width n)
      (case (node-kind n) ((MUX2 MUX4 DEC2) 100.0) ((DEC3) 120.0) ((RAM) 180.0) (else 80.0)))
    (define (node-height n)
      (case (node-kind n)
        ((MUX4) 140.0)
        ((DEC2) 100.0)
        ((DEC3) 180.0)
        ((RAM) (+ 60.0 (* 20.0 (max (node-input-count n) (node-output-count n)))))
        ((INPUT CLOCK OUTPUT DELAY NOT BUFFER) 40.0)
        (else 80.0)))

    ;; Only for the parts in circuits 1 to 6. The computer brings its own wire routes.
    (define (in-pin n pin)
      (let ((kind (node-kind n)))
        (cons (node-x n)
              (+ (node-y n)
                 (cond ((memq kind gate-kinds) (+ 20.0 (* 40.0 pin)))
                       ((eq? kind 'MUX4) (* 20.0 (+ pin 1)))
                       ((eq? kind 'DEC2) (list-ref '(20.0 40.0 80.0) pin))
                       (else 20.0))))))
    (define (out-pin n pin)
      (let ((kind (node-kind n)))
        (cons (+ (node-x n) (node-width n))
              (+ (node-y n)
                 (cond ((memq kind gate-kinds) 40.0)
                       ((eq? kind 'MUX4) 80.0)
                       ((eq? kind 'DEC2) (* 20.0 (+ pin 1)))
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

    (define (route-wires! c)
      (for-each (lambda (w)
                  (unless (wire-strictly-orthogonal? (wire-points w))
                    (let ((from (circuit-find-node c (wire-from-node w))) (pin (wire-from-pin w)))
                      (circuit-set-wire-points! c (wire-id w)
                                                (route (out-pin from pin)
                                                       (in-pin (circuit-find-node c (wire-to-node w)) (wire-to-pin w))
                                                       (lane c from pin))))))
                (circuit-wires c)))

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
    (define new-kinds '(AND OR NOT XOR INPUT OUTPUT))

    ;; `preset` counts from 1. `focus` is the id of the selected switch, or #f. `beat` is the part of a tick that has
    ;; passed. `added` counts the gates from G. The camera is the world point at the top left of the canvas.
    ;; `shown-topology` and `shown-signals` are the circuit versions that the native canvas has.
    (define-record-type <logic>
      (make-logic preset circuit focus running? beat waveform? added cam-x cam-y zoom shown-topology shown-signals)
      logic?
      (preset preset set-preset!)
      (circuit room-logic-circuit set-circuit!)
      (focus focus set-focus!)
      (running? running? set-running!)
      (beat beat set-beat!)
      (waveform? waveform? set-waveform!)
      (added added set-added!)
      (cam-x cam-x set-cam-x!)
      (cam-y cam-y set-cam-y!)
      (zoom zoom set-zoom!)
      (shown-topology shown-topology set-shown-topology!)
      (shown-signals shown-signals set-shown-signals!))

    (define (room-logic-init)
      (let ((state (make-logic 1 #f #f #f 0 #f 0 0.0 0.0 1.0 -1 -1)))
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
        (set-circuit! state c))
      (set-running! state (list-ref (preset-info state) 2))
      (set-beat! state 0)
      (set-added! state 0)
      (set-shown-topology! state -1)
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
          (switch-on? . ,(switch-on? state)))))

    ;;; The view: a ribbon on top, then the canvas, then the waveform when it is open.

    (define ribbon-height 88)
    (define (waveform-height state) (if (waveform? state) (min 224 (* 0.34 (km/height))) 0))
    (define (canvas-height state) (max 1 (- (km/height) ribbon-height (waveform-height state))))

    ;; Returns (x . y).
    (define (room-logic-world->screen state x y)
      (cons (* (- x (cam-x state)) (zoom state))
            (+ ribbon-height (* (- y (cam-y state)) (zoom state)))))

    (define (in-canvas? state x y)
      (and (<= 0 x) (< x (km/width)) (<= ribbon-height y) (< y (+ ribbon-height (canvas-height state)))))

    ;; Boxes are (left top right bottom).
    (define (node-box n) (list (node-x n) (node-y n) (+ (node-x n) (node-width n)) (+ (node-y n) (node-height n))))

    ;; This may zoom out further than the wheel can, because the computer needs it.
    (define (fit-view! state)
      (let* ((boxes (map node-box (circuit-nodes (room-logic-circuit state))))
             (edge (lambda (pick index) (apply pick (map (lambda (box) (list-ref box index)) boxes))))
             (left (edge min 0)) (top (edge min 1)) (right (edge max 2)) (bottom (edge max 3))
             (w (km/width))
             (h (canvas-height state))
             (z (min 1.6 (/ w (+ (- right left) 120.0)) (/ h (+ (- bottom top) 120.0)))))
        (set-zoom! state z)
        (set-cam-x! state (- (/ (+ left right) 2) (/ w 2 z)))
        (set-cam-y! state (- (/ (+ top bottom) 2) (/ h 2 z)))))

    ;; Zooms by `factor` and keeps the world point under the pointer where it is.
    (define (zoom-at! state x y factor)
      (let* ((old (zoom state))
             (new (max (min old 0.25) (min 3.0 (* old factor))))
             (shift (- (/ 1 old) (/ 1 new))))
        (set-zoom! state new)
        (set-cam-x! state (+ (cam-x state) (* x shift)))
        (set-cam-y! state (+ (cam-y state) (* (- y ribbon-height) shift)))))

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
    (define (toggle-switch! state)
      (when (focus state)
        (circuit-toggle-input! (room-logic-circuit state) (focus state))
        (tick! state (if (list-ref (preset-info state) 2) 1 3))))

    ;;; Switches and new gates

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

    (define (add-gate! state)
      (when (< (added state) max-added)
        (let* ((c (room-logic-circuit state))
               (middle (lambda (corner size) (wire-snap-grid (- (+ corner (/ size 2 (zoom state))) 40) grid)))
               (spot (free-spot c (middle (cam-x state) (km/width)) (middle (cam-y state) (canvas-height state))))
               (kind (list-ref new-kinds (modulo (added state) (length new-kinds))))
               (id (circuit-add-node! c kind (car spot) (cdr spot)))
               (corner (room-logic-world->screen state (car spot) (cdr spot)))
               (far-corner (room-logic-world->screen state (+ (car spot) 80) (+ (cdr spot) 80))))
          (set-added! state (+ (added state) 1))
          (unless (focus state) (when (eq? kind 'INPUT) (set-focus! state id)))
          (when (waveform? state) (probe! (circuit-find-node c id)))
          (unless (and (in-canvas? state (car corner) (cdr corner)) (in-canvas? state (car far-corner) (cdr far-corner)))
            (fit-view! state)))))

    ;;; One frame

    ;; `drag?` is whether the middle or right button is down.
    (define (use-pointer! state x y dx dy click? drag? wheel)
      (when (in-canvas? state x y)
        (when drag?
          (set-cam-x! state (- (cam-x state) (/ dx (zoom state))))
          (set-cam-y! state (- (cam-y state) (/ dy (zoom state)))))
        (unless (= wheel 0) (zoom-at! state x y (if (> wheel 0) 1.12 (/ 1 1.12))))
        (when click?
          (sync-canvas! state)
          (let ((id (simplogic/hit-test 1 x y 0 ribbon-height (cam-x state) (cam-y state) (zoom state) -1)))
            (when (and id (eq? (circuit-node-kind (room-logic-circuit state) id) 'INPUT))
              (set-focus! state id)
              (toggle-switch! state))))))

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
      (when (pressed? 114) (fit-view! state))) ; r

    ;; Call after sticky-input-update!. Tests can pass the key codes pressed this frame, the modifier bits, and the
    ;; pointer as (x y dx dy click? drag? wheel).
    (define (room-logic-update! state dt sticky . input)
      (let ((pressed? (if (pair? input) (lambda (code) (and (memv code (car input)) #t)) km/key-pressed?))
            (mods (if (pair? input) (cadr input) (km/mods)))
            (pointer (if (pair? input)
                         (list-ref input 2)
                         (list (km/mouse-x) (km/mouse-y) (km/mouse-dx) (km/mouse-dy) (km/mouse-pressed? 0)
                               (or (km/mouse-down? 1) (km/mouse-down? 2)) (km/scroll-y)))))
        (when (running? state) (advance! state dt))
        ;; With Ctrl, Alt, or the system key held, a key is a shortcut for something else.
        (when (<= mods mod-shift) (use-keys! state sticky pressed? (odd? mods)))
        (apply use-pointer! state pointer)))

    ;;; Drawing

    (define (draw-ribbon state)
      (let* ((hint "Tab switch  Space toggle  P play  . step  W wave")
             (paper (qb-palette-color 'canvas-bg))
             (label (switch-label state))
             (on? (switch-on? state)))
        (qb-draw-room-header (string-append (number->string (preset state)) " " (car (preset-info state)))
                             (string-append "Tick " (number->string (circuit-tick-count (room-logic-circuit state))))
                             "1-7 circuit  G gate  R fit")
        (apply km/rect 0 48 (km/width) 40 (qb-palette-color 'panel-bg))
        (apply km/rect 0 87 (km/width) 1 (qb-palette-color 'panel-border))
        (qb-draw-pill 16 54 110 28 (if (running? state) "Running" "Paused")
                      (qb-palette-color (if (running? state) 'accent-teal 'muted-ink)) paper)
        (when label
          (qb-draw-pill 138 54 180 28 (string-append label (if on? " = 1" " = 0"))
                        (qb-palette-color (if on? 'accent-terracotta 'accent-sky)) paper))
        (apply km/text hint (- (km/width) 16 (* 2 (- (* 6 (string-length hint)) 1))) 61 2 (qb-palette-color 'muted-ink))))

    (define (draw-focus-ring state)
      (let* ((n (circuit-find-node (room-logic-circuit state) (focus state)))
             (z (zoom state))
             (corner (room-logic-world->screen state (- (node-x n) 6) (- (node-y n) 6))))
        (km/push-clip 0 ribbon-height (km/width) (canvas-height state))
        (apply km/rect-lines (car corner) (cdr corner) (* z (+ (node-width n) 12)) (* z (+ (node-height n) 12)) 3
               (qb-palette-color 'accent-ochre))
        (km/pop-clip)))

    ;; Newest ticks at the right edge. The names take the left part, as wide as simplogic_canvas.c makes it.
    (define (draw-waveform state)
      (let* ((w (km/width))
             (h (waveform-height state))
             (tick (circuit-tick-count (room-logic-circuit state)))
             (ticks-shown (/ (- w (min 196 (max 120 (* 0.28 w))) 2) 16.0)))
        (simplogic/draw-waveform! 0 (- (km/height) h) w h 16.0 (max 0.0 (- (+ tick 2) ticks-shown)) tick #t #t 0)))

    (define (room-logic-draw state)
      (apply km/clear (qb-palette-color 'canvas-bg))
      (sync-canvas! state)
      ;; The numbers after the view: no selected nodes, wires, pins, drags, or marquee.
      (simplogic/draw-canvas! 0 ribbon-height (km/width) (canvas-height state) (cam-x state) (cam-y state) (zoom state)
                              '() -1 -1 -1 -1 -1 0 -1 0 '() #f 0 0 0 0)
      (when (focus state) (draw-focus-ring state))
      (when (waveform? state) (draw-waveform state))
      (draw-ribbon state))))
