;;; (quietbook guide-gates) — the circuits on the guide's pages, and a Logic room with a table of what a gate does.
;;;
;;; The table is at the right edge of the canvas. It has a row for each way to set the switches, and a click on a row sets
;;; them that way. The row that fits the switches now is marked, and so is each one that was tried.
(define-library (quietbook guide-gates)
  (export make-parts gate-table-init gate-table-update! gate-table-draw gate-table-open! gate-table-logic gate-table-done?
          gate-table-row-rect)
  (import (scheme base)
          (quietbook komodo) (quietbook theme) (quietbook room-logic) (simplogic kernel))
  (begin
    ;; A circuit made of `parts`, each a (kind x y name on?), and of `wires`, each a (from-name to-name input).
    (define (make-parts parts wires)
      (let* ((c (make-circuit))
             (ids (map (lambda (part)
                         (let ((id (circuit-add-node! c (car part) (inexact (cadr part)) (inexact (list-ref part 2))
                                                      (list-ref part 3))))
                           (when (and (pair? (list-tail part 4)) (list-ref part 4)) (circuit-set-input! c id #t))
                           (cons (list-ref part 3) id)))
                       parts)))
        (define (id name) (cdr (assoc name ids)))
        (for-each (lambda (wire) (circuit-add-wire! c (id (car wire)) 0 (id (cadr wire)) (list-ref wire 2))) wires)
        (circuit-settle! c 16)
        (circuit-reset-tick! c)
        c))

    ;; `rows` is a list of (settings . light?), where `settings` has whether each of `switches` is on. `tried` has the
    ;; settings that the switches had.
    (define-record-type <gate-table>
      (make-gate-table logic switches rows tried)
      gate-table?
      (logic gate-table-logic)
      (switches switches set-switches!) ; their ids
      (rows rows set-rows!)
      (tried tried set-tried!))

    (define (gate-table-init slug) (make-gate-table (room-logic-init slug) '() '() '()))

    ;; Shows one gate of this kind, with a switch for each input, and a light.
    (define (gate-table-open! t kind)
      (let* ((one? (memq kind '(NOT BUFFER)))
             (c (if one?
                    (make-parts `((INPUT 60 100 "A") (,kind 260 100 ,(symbol->string kind)) (OUTPUT 460 100 "LIGHT"))
                                `(("A" ,(symbol->string kind) 0) (,(symbol->string kind) "LIGHT" 0)))
                    (make-parts `((INPUT 60 80 "A") (INPUT 60 200 "B") (,kind 260 120 ,(symbol->string kind))
                                  (OUTPUT 460 140 "LIGHT"))
                                `(("A" ,(symbol->string kind) 0) ("B" ,(symbol->string kind) 1)
                                  (,(symbol->string kind) "LIGHT" 0)))))
             (ids (map node-id (circuit-nodes c)))
             (light (list-ref ids (- (length ids) 1))))
        (set-switches! t (if one? (list (car ids)) (list (car ids) (cadr ids))))
        ;; The simulator itself fills in the table.
        (set-rows! t (map (lambda (settings)
                            (set-all! c (switches t) settings)
                            (cons settings (and (vector-ref (circuit-node-inputs c light) 0) #t)))
                          (if one? '((#f) (#t)) '((#f #f) (#f #t) (#t #f) (#t #t)))))
        (set-all! c (switches t) (map (lambda (id) #f) (switches t)))
        (circuit-reset-tick! c)
        (room-logic-open! (gate-table-logic t) (symbol->string kind) c (+ table-width 12))
        (set-tried! t (list (settings-now t)))))

    (define (set-all! c ids settings)
      (for-each (lambda (id on?) (circuit-set-input! c id on?)) ids settings)
      (circuit-settle! c 16))

    ;; How the switches are set, or #f if one is gone.
    (define (settings-now t)
      (let ((c (room-logic-circuit (gate-table-logic t))))
        (let loop ((ids (switches t)) (settings '()))
          (cond ((null? ids) (reverse settings))
                ((let ((n (circuit-find-node c (car ids)))) (and n (eq? (node-kind n) 'INPUT)))
                 (loop (cdr ids) (cons (and (circuit-node-state c (car ids)) #t) settings)))
                (else #f)))))

    (define (gate-table-done? t) (and (pair? (rows t)) (= (length (tried t)) (length (rows t)))))

    ;;; Layout. A row is as tall as a button.

    (define table-width 240)
    (define row-height 44)
    (define header-height 40)
    (define (table-left) (- (km/width) table-width 12))
    (define table-top 176)
    (define (gate-table-row-rect i) (list (table-left) (+ table-top header-height (* i row-height)) table-width row-height))

    (define (row-at t x y)
      (let loop ((rows (rows t)) (i 0))
        (cond ((null? rows) #f)
              ((let ((r (gate-table-row-rect i)))
                 (and (<= (car r) x) (< x (+ (car r) table-width)) (<= (cadr r) y) (< y (+ (cadr r) row-height))))
               (car rows))
              (else (loop (cdr rows) (+ i 1))))))

    (define (gate-table-update! t dt sticky)
      (room-logic-update! (gate-table-logic t) dt sticky)
      (let ((row (and (km/mouse-pressed? 0) (settings-now t) (row-at t (km/mouse-x) (km/mouse-y)))))
        (when row (set-all! (room-logic-circuit (gate-table-logic t)) (switches t) (car row))))
      (let ((now (settings-now t)))
        (when (and now (assoc now (rows t)) (not (member now (tried t)))) (set-tried! t (cons now (tried t))))))

    (define (gate-table-draw t)
      (room-logic-draw (gate-table-logic t))
      (let* ((x (table-left)) (two? (= (length (switches t)) 2)) (now (settings-now t))
             (ink (qb-palette-color 'ink)) (ochre (qb-palette-color 'accent-ochre)) (paper (qb-palette-color 'canvas-bg))
             (columns (if two? '(16 78 140) '(16 140))))
        (define (cell text column y color) (apply km/text text (+ x column) y 2 color))
        (apply km/rect x table-top table-width (+ header-height (* row-height (length (rows t)))) (qb-palette-color 'panel-bg))
        (for-each (lambda (text column) (cell text column (+ table-top 13) ink)) (if two? '("A" "B" "LIGHT") '("A" "LIGHT")) columns)
        (let loop ((rest (rows t)) (i 0))
          (when (pair? rest)
            (let* ((r (gate-table-row-rect i)) (y (cadr r)) (settings (car (car rest))) (on? (cdr (car rest))))
              (apply km/rect x (+ y 2) table-width (- row-height 4) (if (equal? settings now) ochre paper))
              (for-each (lambda (on? column) (cell (if on? "on" "off") column (+ y 15) ink)) (append settings (list on?)) columns)
              (when (member settings (tried t))
                (let ((teal (qb-palette-color 'accent-teal)))
                  (apply km/line (+ x 208) (+ y 22) (+ x 214) (+ y 29) 4 teal)
                  (apply km/line (+ x 214) (+ y 29) (+ x 226) (+ y 14) 4 teal))))
            (loop (cdr rest) (+ i 1))))
        (apply km/rect-lines x table-top table-width (+ header-height (* row-height (length (rows t)))) 2 ink)))))
