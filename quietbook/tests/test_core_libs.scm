;;; Tests for (quietbook theme), (quietbook input), (quietbook history), and (quietbook profiles).
(import (scheme base)
        (scheme cxr)
        (scheme write)
        (quietbook host)
        (quietbook theme)
        (quietbook input)
        (quietbook history)
        (quietbook profiles)
        (summa color))

(define (check name got want)
  (unless (equal? got want)
    (let ((out (open-output-string)))
      (write got out)
      (display ", not " out)
      (write want out)
      (error (string-append name ": got " (get-output-string out))))))

(define (raises? thunk)
  (guard (e (#t #t)) (thunk) #f))

;;; Theme

(define (byte? n) (and (exact-integer? n) (<= 0 n 255)))
(define (color? c) (and (list? c) (= (length c) 4) (byte? (car c)) (byte? (cadr c)) (byte? (caddr c)) (byte? (cadddr c))))

(check "canvas-bg" (qb-palette-color 'canvas-bg) '(246 241 231 255))
(check "accent-sky" (qb-palette-color 'accent-sky) '(91 130 163 255))
(check "unknown palette name" (raises? (lambda () (qb-palette-color 'neon))) #t)

(for-each
 (lambda (row)
   (string-for-each
    (lambda (ch) (check (string #\k #\e #\y #\space ch) (color? (qb-key->color ch)) #t))
    row))
 '("0123456789" "qwertyuiop" "asdfghjkl" "zxcvbnm"))
(define key-colors (map qb-key->color (letter-key-codes)))
(check "36 keys" (length key-colors) 36)
(check "keys have different colors"
       (let loop ((colors key-colors))
         (or (null? colors) (and (not (member (car colors) (cdr colors))) (loop (cdr colors)))))
       #t)
(check "char, string, code, and capital agree"
       (list (qb-key->color "g") (qb-key->color 103) (qb-key->color #\G))
       (list (qb-key->color #\g) (qb-key->color #\g) (qb-key->color #\g)))
(check "unmapped keys" (map qb-key->color (list #\! "" "ab" 27 200 -1 1.5 #f)) '(#f #f #f #f #f #f #f #f))

(define red '(255 0 0 255))
(define blue '(0 0 255 255))
(define purple (qb-mix-colors (list red blue)))
(check "mix is a color" (color? purple) #t)
(check "mix is new" (or (equal? purple red) (equal? purple blue)) #f)
(define (oklab c) (color->oklab (map (lambda (n) (/ n 255.0)) c)))
(for-each
 (lambda (got a b) (check "OKLab midpoint" (< (abs (- got (/ (+ a b) 2))) 0.01) #t))
 (oklab purple) (oklab red) (oklab blue))
(check "mix none" (qb-mix-colors '()) '(0 0 0 0))
(check "mix one" (qb-mix-colors (list red)) red)
(check "mix same" (qb-mix-colors (list red red red)) red)
(check "mix alpha" (cadddr (qb-mix-colors '((9 9 9 0) (9 9 9 255)))) 128)

;;; Input

(check "key codes"
       (list key-backspace key-tab key-enter key-escape key-delete key-left key-pgdn key-f1 key-f12)
       '(8 9 13 27 127 128 135 136 147))
(check "modifiers" (list mod-shift mod-ctrl mod-alt mod-gui) '(1 2 4 8))

(define sticky (make-sticky-input))
(define (armed?) (sticky-shift-armed? sticky))
(define (frame mods pressed?) (sticky-input-update! sticky mods pressed?))
(define (tap-shift) (frame mod-shift #f) (frame mod-shift #f) (frame 0 #f))

(check "starts off" (armed?) #f)
(check "off changes nothing" (sticky-input-apply-shift sticky #\a) #\a)
(tap-shift)
(check "tap arms" (armed?) #t)
(frame 0 #f)
(check "stays armed" (armed?) #t)
(tap-shift)
(check "second tap cancels" (armed?) #f)
(tap-shift)
(check "letter" (sticky-input-apply-shift sticky #\a) #\A)
(check "only one letter" (sticky-input-apply-shift sticky #\a) #\a)
(for-each
 (lambda (plain shifted)
   (tap-shift)
   (check "shifted key" (sticky-input-apply-shift sticky plain) shifted)
   (check "latch is used up" (armed?) #f))
 (string->list "1234567890-=[]\\;',./` ")
 (string->list "!@#$%^&*()_+{}|:\"<>?~ "))
(tap-shift)
(check "newline does not use the latch" (sticky-input-apply-shift sticky #\newline) #\newline)
(check "still armed" (armed?) #t)
(check "consume" (sticky-shift-consume! sticky) #t)
(check "consume again" (sticky-shift-consume! sticky) #f)
(frame mod-shift #f) (frame mod-shift #t) (frame 0 #f)
(check "Shift+letter is not a tap" (armed?) #f)
(frame mod-shift #f) (frame 0 #t)
(check "a key as Shift is let go is not a tap" (armed?) #f)
(frame (+ mod-shift mod-ctrl) #f) (frame mod-shift #f) (frame 0 #f)
(check "Ctrl+Shift is not a tap" (armed?) #f)
(sticky-input-update! sticky)
(check "no keys are down in a headless run" (list (armed?) (switcher-key-pressed?) (held-color-keys)) '(#f #f ()))

;;; Time Travel

(define hist (history-new 'a 3))
(define (where) (list (history-current hist) (history-cursor hist) (history-count hist)))
(check "new history" (where) '(a 0 1))
(check "nowhere to go" (list (history-can-rewind? hist) (history-can-forward? hist)) '(#f #f))
(check "rewind at start" (history-rewind! hist) 'a)
(check "forward at end" (history-forward! hist) 'a)
(history-push! hist 'b)
(history-push! hist 'c)
(check "pushed" (where) '(c 2 3))
(check "rewind" (list (history-rewind! hist)) '(b))
(check "both ways" (list (history-can-rewind? hist) (history-can-forward? hist)) '(#t #t))
(check "rewind keeps the count" (where) '(b 1 3))
(check "forward" (history-forward! hist) 'c)
(history-push! hist 'd)
(check "oldest is dropped" (where) '(d 2 3))
(check "seek low" (history-seek! hist -5) 'b)
(check "seek high" (history-seek! hist 99) 'd)
(check "seek middle" (history-seek! hist 1) 'c)
(history-seek! hist 0)
(history-push! hist 'e)
(check "branching drops the old future" (where) '(e 1 2))
(check "no future" (history-can-forward? hist) #f)
(check "bad capacity" (raises? (lambda () (history-new 'a 0))) #t)

;;; Profiles

(check "slugs"
       (map profiles-slugify '("Explorer" "../Ada Lovelace!" ".hidden" "Zoë_2" "" "a/b\\c\n" "李"))
       '("explorer" "ada-lovelace" "hidden" "zo_2" "kid" "abc" "kid"))
(check "slugs fit in a filename" (<= (string-length (profiles-slugify (make-string 500 #\a))) 64) #t)

(define p (profiles-new))
(check "default profile" (list (profiles-active-slug p) (profiles-active-name p) (profiles-list p))
       '("explorer" "Explorer" (("explorer" . "Explorer"))))
(check "default settings"
       (list (profiles-littles? p) (profiles-littles-room p) (profiles-no-screen? p) (profiles-write-enabled? p)
             (profiles-parent-menu-open? p))
       '(#f art #f #f #f))
(check "add" (profiles-add! p "Ada \"Ace\"") "ada-ace")
(check "add keeps the active profile" (profiles-active-slug p) "explorer")
(check "same name gets its own slug" (profiles-add! p "Ada Ace") "ada-ace-2")
(check "shared is reserved" (profiles-add! p "Shared") "shared-2")
(check "blank name" (profiles-add! p "  ") #f)
(check "switch" (list (profiles-switch! p "ada-ace") (profiles-active-slug p) (profiles-active-name p))
       '(#t "ada-ace" "Ada \"Ace\""))
(check "switch to nobody" (list (profiles-switch! p "ghost") (profiles-active-slug p)) '(#f "ada-ace"))
(profiles-set-littles! p #t)
(profiles-set-littles-room! p 'music)
(profiles-set-no-screen! p #t)
(profiles-set-write-enabled! p #t)
(profiles-set-parent-menu-open! p #t)
(check "bad littles room" (raises? (lambda () (profiles-set-littles-room! p 'logic))) #t)

(define saved (profiles->sexp p))
(define copy (sexp->profiles saved))
(check "round trip" (profiles->sexp copy) saved)
(check "settings survive"
       (list (profiles-list copy) (profiles-active-slug copy) (profiles-littles? copy) (profiles-littles-room copy)
             (profiles-no-screen? copy) (profiles-write-enabled? copy))
       (list (profiles-list p) "ada-ace" #t 'music #t #t))
(check "the Parent Menu is never saved open" (profiles-parent-menu-open? copy) #f)

(define fresh (profiles->sexp (profiles-new)))
(for-each
 (lambda (junk) (check "junk becomes the default" (profiles->sexp (sexp->profiles junk)) fresh))
 '(#f 7 (1 2 . 3) ((profiles . 4)) ((profiles)) ((profiles ("../x" "X") ("shared" "S") ("ok" 5)) (active "../x"))
   ((active "ghost") (littles-room logic))))

(check "nothing saved yet" (profiles->sexp (profiles-load!)) fresh)
(check "save" (profiles-save! p) #t)
(check "load" (profiles->sexp (profiles-load!)) saved)
(qb/storage-save! "shared" "profiles.dron" "((profiles (")
(check "damaged file" (profiles->sexp (profiles-load!)) fresh)
(qb/storage-save! "shared" "profiles.dron" "")
(check "empty file" (profiles->sexp (profiles-load!)) fresh)

;;; Drawing must run without errors in a real frame; an error here fails the test.

(define (km-init) (qb-apply-ui-theme!) (check "UI theme" (cdr (assq 'text (km/ui-get-theme))) (qb-palette-color 'ink)))

(define (km-draw)
  (km/clear 246 241 231 255)
  (qb-draw-room-header "Art" "Paint" "Esc: rooms")
  (qb-draw-pill 20 80 90 24 "SHIFT" (qb-palette-color 'accent-teal) (qb-palette-color 'canvas-bg))
  (qb-draw-pill 20 120 200 40 "" purple red)
  (qb-draw-pill 20 170 10 40 "narrow" purple red))
