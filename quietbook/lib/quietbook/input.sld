;;; (quietbook input) — key codes, Sticky Shift, and other help for small hands.
(define-library (quietbook input)
  (export key-backspace key-tab key-enter key-escape key-delete key-left key-right key-up key-down key-home key-end
          key-pgup key-pgdn key-f1 key-f2 key-f3 key-f4 key-f5 key-f6 key-f7 key-f8 key-f9 key-f10 key-f11 key-f12
          mod-shift mod-ctrl mod-alt mod-gui
          make-sticky-input sticky-input-update! sticky-shift-armed? sticky-shift-consume! sticky-input-apply-shift
          switcher-key-pressed? letter-key-codes held-color-keys)
  (import (scheme base) (scheme char) (quietbook komodo) (quietbook theme))
  (begin
    ;; These match komodo/km_types.h. Printable keys use their unshifted ASCII code.
    (define key-backspace 8)
    (define key-tab 9)
    (define key-enter 13)
    (define key-escape 27)
    (define key-delete 127)
    (define key-left 128)
    (define key-right 129)
    (define key-up 130)
    (define key-down 131)
    (define key-home 132)
    (define key-end 133)
    (define key-pgup 134)
    (define key-pgdn 135)
    (define key-f1 136)
    (define key-f2 137)
    (define key-f3 138)
    (define key-f4 139)
    (define key-f5 140)
    (define key-f6 141)
    (define key-f7 142)
    (define key-f8 143)
    (define key-f9 144)
    (define key-f10 145)
    (define key-f11 146)
    (define key-f12 147)
    (define mod-shift 1)
    (define mod-ctrl 2)
    (define mod-alt 4)
    (define mod-gui 8)

    ;; Sticky Shift: tapping Shift alone shifts the next character, and a second tap cancels that.
    ;; `hold` is up, tapping (Shift is down and nothing else has happened), or used (Shift is down with another key).
    (define-record-type <sticky-input>
      (new-sticky-input armed? hold)
      sticky-input?
      (armed? sticky-shift-armed? set-armed!)
      (hold sticky-hold set-hold!))

    (define (make-sticky-input) (new-sticky-input #f 'up))

    (define (any-key-pressed?)
      (let loop ((code 0))
        (and (< code 256) (or (km/key-pressed? code) (loop (+ code 1))))))

    ;; Call once per frame, as (sticky-input-update! sticky). Tests can pass the modifier bits and whether any key was
    ;; pressed this frame.
    (define (sticky-input-update! sticky . input)
      (let* ((mods (if (pair? input) (car input) (km/mods)))
             (shift? (odd? mods))
             (hold (sticky-hold sticky)))
        (when (or shift? (not (eq? hold 'up)))
          (let ((used? (or (eq? hold 'used)
                           (> mods mod-shift)
                           (if (pair? input) (cadr input) (any-key-pressed?)))))
            (unless (or shift? used?)
              (set-armed! sticky (not (sticky-shift-armed? sticky))))
            (set-hold! sticky (cond ((not shift?) 'up) (used? 'used) (else 'tapping)))))))

    ;; Turns the latch off and returns whether it was on.
    (define (sticky-shift-consume! sticky)
      (let ((armed? (sticky-shift-armed? sticky)))
        (set-armed! sticky #f)
        armed?))

    (define plain-symbols (string->list "1234567890-=[]\\;',./`"))
    (define shifted-symbols (string->list "!@#$%^&*()_+{}|:\"<>?~"))
    (define symbol-shifts (map cons plain-symbols shifted-symbols))

    (define (shift-char ch)
      (let ((entry (assv ch symbol-shifts)))
        (if entry (cdr entry) (char-upcase ch))))

    ;; Returns the character to type for `ch`. A printable character uses up the latch.
    (define (sticky-input-apply-shift sticky ch)
      (let ((code (char->integer ch)))
        (if (and (>= code 32) (not (= code key-delete)) (sticky-shift-consume! sticky))
            (shift-char ch)
            ch)))

    ;; Esc, or the key left of 1 for laptops whose Esc is on a touch bar.
    (define (switcher-key-pressed?)
      (or (km/key-pressed? key-escape) (km/key-pressed? 96) (km/key-pressed? 126)))

    (define color-key-codes (map char->integer (string->list "abcdefghijklmnopqrstuvwxyz0123456789")))

    (define (letter-key-codes) color-key-codes)

    ;; A list of (code . color) for the letter and number keys that are down now.
    (define (held-color-keys)
      (let loop ((codes color-key-codes) (held '()))
        (cond ((null? codes) (reverse held))
              ((km/key-down? (car codes))
               (loop (cdr codes) (cons (cons (car codes) (qb-key->color (car codes))) held)))
              (else (loop (cdr codes) held)))))))
