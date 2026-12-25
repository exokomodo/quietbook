;;; (quietbook history) — Time Travel: steps back and forward through every edit.
;;; Snapshots are kept as they are, not copied, so a room must not change one after pushing it.
(define-library (quietbook history)
  (export history-new history-push! history-rewind! history-forward! history-seek! history-can-rewind?
          history-can-forward? history-cursor history-count history-current)
  (import (scheme base))
  (begin
    ;; `past` runs from the current snapshot back to the oldest. `future` runs forward from the next one.
    (define-record-type <history>
      (make-history past future max-steps)
      history?
      (past past set-past!)
      (future future set-future!)
      (max-steps max-steps))

    (define (history-new initial-snapshot max-steps)
      (unless (and (exact-integer? max-steps) (> max-steps 0))
        (error "history-new: max-steps must be a positive integer" max-steps))
      (make-history (list initial-snapshot) '() max-steps))

    (define (history-current hist) (car (past hist)))
    (define (history-cursor hist) (- (length (past hist)) 1))
    (define (history-count hist) (+ (length (past hist)) (length (future hist))))
    (define (history-can-rewind? hist) (pair? (cdr (past hist))))
    (define (history-can-forward? hist) (pair? (future hist)))

    ;; The first `n` items, or all of them if there are fewer.
    (define (take items n)
      (let loop ((items items) (n n) (taken '()))
        (if (or (null? items) (= n 0))
            (reverse taken)
            (loop (cdr items) (- n 1) (cons (car items) taken)))))

    ;; Drops everything after the current snapshot, and the oldest one if there are too many.
    (define (history-push! hist snapshot)
      (set-past! hist (cons snapshot (take (past hist) (- (max-steps hist) 1))))
      (set-future! hist '()))

    ;; These three return the snapshot they land on.
    (define (history-rewind! hist)
      (when (history-can-rewind? hist)
        (set-future! hist (cons (history-current hist) (future hist)))
        (set-past! hist (cdr (past hist))))
      (history-current hist))

    (define (history-forward! hist)
      (when (history-can-forward? hist)
        (set-past! hist (cons (car (future hist)) (past hist)))
        (set-future! hist (cdr (future hist))))
      (history-current hist))

    (define (history-seek! hist index)
      (let loop ((distance (- index (history-cursor hist))))
        (cond ((and (< distance 0) (history-can-rewind? hist))
               (history-rewind! hist)
               (loop (+ distance 1)))
              ((and (> distance 0) (history-can-forward? hist))
               (history-forward! hist)
               (loop (- distance 1)))
              (else (history-current hist)))))))
