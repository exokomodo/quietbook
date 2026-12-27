;;; Tests for (quietbook room-write).
(import (scheme base)
        (scheme write)
        (quietbook host)
        (quietbook input)
        (quietbook komodo)
        (quietbook tooltip)
        (quietbook room-write))

(define (check name got want)
  (unless (equal? got want)
    (let ((out (open-output-string)))
      (write got out)
      (display ", not " out)
      (write want out)
      (error (string-append name ": got " (get-output-string out))))))

(define file "write-notebook.txt")
(define sticky (make-sticky-input))
(define room (room-write-init))
(define (saved) (qb/storage-load "explorer" file))
;; Opens the room on a story that is already saved, with the cursor at the top.
(define (reset! text)
  (qb/storage-save! "explorer" file text)
  (set! sticky (make-sticky-input))
  (set! room (room-write-init "explorer"))
  (press-times! 40 key-pgup)
  (press! key-home))

;; One frame with these keys newly pressed and these held, then one with none.
(define (frame! dt pressed down mods text) (room-write-update! room dt sticky pressed down mods text))
(define (press! . keys)
  (for-each (lambda (key) (frame! 0.01 (list key) (list key) 0 "") (frame! 0.01 '() '() 0 "")) keys))
(define (press-times! n key) (when (> n 0) (press! key) (press-times! (- n 1) key)))
(define (ctrl! key) (frame! 0.01 (list key) (list key) mod-ctrl "") (frame! 0.01 '() '() 0 ""))
(define (type! text) (frame! 0.01 '() '() 0 text))
(define (wait! seconds) (frame! seconds '() '() 0 ""))
(define (text) (room-write-text room))
(define (cursor) (room-write-cursor room))
(define (summary) (room-write-state-summary room))

;;; Wrapping

(check "wrap" (write-wrap-text "the quick brown fox" 10) '("the quick" "brown fox"))
(check "exact fit" (write-wrap-text "the quick" 9) '("the quick"))
(check "one too long" (write-wrap-text "the quick" 8) '("the" "quick"))
(check "empty" (write-wrap-text "" 10) '(""))
(check "blank lines" (write-wrap-text "a\n\nb c\n" 10) '("a" "" "b c" ""))
(check "long word" (write-wrap-text "abcdefghij" 4) '("abcd" "efgh" "ij"))
(check "long word after a short one" (write-wrap-text "hi abcdefg yo" 4) '("hi" "abcd" "efg" "yo"))
(check "narrow" (write-wrap-text "ab c" 1) '("a" "b" "c"))
(check "too narrow" (write-wrap-text "ab" 0) '("a" "b"))
(check "only spaces" (write-wrap-text "     " 2) '("  " "  "))
(check "accents are one column" (write-wrap-text "\xe9;t\xe9; \xe9;t\xe9;" 3) '("\xe9;t\xe9;" "\xe9;t\xe9;"))

;;; Words

(check "no words" (map write-count-words '("" "   " "\n\n")) '(0 0 0))
(check "one line" (write-count-words "  The cat's  hat. ") 3)
(check "many lines" (write-count-words "one two\n\nthree\nfour") 4)

;;; Typing and moving

(check "a missing file is an empty page" (summary) "lines=1 words=0 chars=0 dirty=#f saved=0")
(type! "Once [upon] a time")
(press! key-enter key-tab)
(type! "a cat; ")
(check "typed" (text) "Once [upon] a time\n  a cat; ")
(check "summary" (summary) "lines=2 words=6 chars=28 dirty=#t saved=0")
(check "cursor" (cursor) '(1 . 9))
(type! "`~\x1b;\x7f;\t")
(check "the room switcher key and control characters do not type" (cursor) '(1 . 9))
(sticky-input-update! sticky mod-shift #f)
(sticky-input-update! sticky 0 #f)
(type! "sam")
(check "Sticky Shift" (text) "Once [upon] a time\n  a cat; Sam")
(frame! 0.01 '(120) '(120) mod-alt "x")
(check "Alt does not type" (cursor) '(1 . 12))

(reset! "abc\n\nlonger line")
(press! key-up key-left key-backspace key-home)
(check "top left edge" (list (text) (cursor)) '("abc\n\nlonger line" (0 . 0)))
(press! key-end key-end)
(check "End" (cursor) '(0 . 3))
(press! key-down)
(check "Down clamps the column" (cursor) '(1 . 0))
(press! key-down)
(check "and remembers it" (cursor) '(2 . 3))
(press! key-end key-down key-right key-delete)
(check "bottom right edge" (list (text) (cursor)) '("abc\n\nlonger line" (2 . 11)))
(press! key-pgup key-pgup key-end key-right)
(check "Right goes to the next line" (cursor) '(1 . 0))
(press! key-left)
(check "Left goes back" (cursor) '(0 . 3))
(press! key-delete)
(check "Delete joins lines" (list (text) (cursor)) '("abc\nlonger line" (0 . 3)))
(press! key-right key-backspace key-backspace)
(check "Backspace joins lines" (list (text) (cursor)) '("ablonger line" (0 . 2)))
(check "counts follow" (summary) "lines=1 words=2 chars=13 dirty=#t saved=0")

;; 30 words of "abcd " are 150 characters, so they wrap whatever the width of the page.
(define long (let loop ((n 30) (text "")) (if (= n 0) text (loop (- n 1) (string-append text "abcd ")))))
(reset! long)
(press! key-right key-down)
(define below (cdr (cursor)))
(check "Down moves within a wrapped line" (and (= 0 (car (cursor))) (< 1 below 150)) #t)
(press! key-home)
(check "Home goes to the start of the row" (cursor) (cons 0 (- below 1)))
(press! key-left)
(define row-end (cdr (cursor)))
(press! key-home key-end)
(check "End goes to the end of the row" (cursor) (cons 0 row-end))
(reset! (make-string 150 #\a))
(press! key-end)
(define hard-end (cdr (cursor)))
(press! key-end)
(check "End stays on a row that breaks inside a word" (cursor) (cons 0 hard-end))

;; The caret never leaves the page.
(define (visible? name)
  (let ((view (room-write-view room))) (check name (<= 0 (car view) (- (cdr view) 1)) #t)))
(define (visit! n key) (when (> n 0) (press! key) (visible? "caret") (visit! (- n 1) key)))
(reset! (make-string 200 #\newline))
(visit! 60 key-down)
(check "a long way down" (cursor) '(60 . 0))
(visit! 70 key-up)
(visit! 15 key-pgdn)
(check "PgDn reaches the end" (cursor) '(200 . 0))
(room-write-draw room)
(visit! 15 key-pgup)
(check "PgUp reaches the start" (cursor) '(0 . 0))
(room-write-draw room)

;;; Saving

(reset! "")
(type! "hello")
(wait! 1.5)
(check "not yet" (list (summary) (saved)) '("lines=1 words=1 chars=5 dirty=#t saved=0" ""))
(type! "!")
(wait! 1.5)
(check "typing starts the wait again" (saved) "")
(wait! 0.5)
(check "auto-save" (list (summary) (saved)) '("lines=1 words=1 chars=6 dirty=#f saved=1" "hello!"))
(wait! 5)
(check "once" (summary) "lines=1 words=1 chars=6 dirty=#f saved=1")
(check "says so" (room-write-status room) "Saved")
(type! "?")
(ctrl! 115)
(check "Ctrl+S" (list (summary) (saved)) '("lines=1 words=1 chars=7 dirty=#f saved=2" "hello!?"))
(frame! 0.01 '(115) '(115) mod-ctrl "")
(frame! 0.01 '(115) '(115) mod-ctrl "")
(check "holding Ctrl+S saves once" (summary) "lines=1 words=1 chars=7 dirty=#f saved=3")
(set! room (room-write-init))
(check "opens where the story ends" (list (text) (cursor)) '("hello!?" (0 . 7)))
(qb/storage-save! "explorer" file "a\r\n\tb\x1;")
(set! room (room-write-init))
(check "loading tidies" (text) "a\n  b")

(set! room (room-write-init "../bad"))
(type! "keep me")
(wait! 2.0)
(check "a failed save stays dirty" (list (summary) (room-write-status room))
       '("lines=1 words=2 chars=7 dirty=#t saved=0" "Could not save"))
(check "and does not switch away" (list (room-write-set-profile! room "sam") (text)) '(#f "keep me"))
(ctrl! 112)
(check "a failed PDF says so" (room-write-status room) "Could not make the PDF")

;;; Profiles

(reset! "one")
(press! key-end)
(type! " two")
(check "same profile" (list (room-write-set-profile! room "explorer") (text)) '(#t "one two"))
(check "switches" (room-write-set-profile! room "sam") #t)
(check "the old story is saved" (saved) "one two")
(check "the new page is empty" (summary) "lines=1 words=0 chars=0 dirty=#f saved=0")
(ctrl! 91)
(check "Time Travel does not cross profiles" (text) "")
(type! "Sam")
(room-write-set-profile! room "explorer")
(check "and back" (list (text) (qb/storage-load "sam" file)) '("one two" "Sam"))

;;; Time Travel

(reset! "")
(type! "one")
(press! key-enter)
(type! "two")
(wait! 2.0)
(type! "three")
(define (travel! key) (ctrl! key) (text))
(check "back through each draft"
       (let* ((a (travel! 91)) (b (travel! 91)) (c (travel! 91)) (d (travel! 91))) (list a b c d))
       '("one\ntwo" "one\n" "" ""))
(check "rewinding is an edit" (summary) "lines=1 words=0 chars=0 dirty=#t saved=1")
(wait! 2.0)
(check "a rewound draft is saved" (saved) "")
(check "and forward again"
       (let* ((a (travel! 93)) (b (travel! 93)) (c (travel! 93)) (d (travel! 93))) (list a b c d))
       '("one\n" "one\ntwo" "one\ntwothree" "one\ntwothree"))
(check "counts travel too" (summary) "lines=2 words=2 chars=12 dirty=#t saved=2")
(check "the cursor too" (cursor) '(1 . 8))
(ctrl! 91)
(type! "X")
(check "typing starts a new future" (let* ((a (travel! 93)) (b (travel! 91))) (list a b)) '("one\ntwoX" "one\ntwo"))

;;; PDF

(ctrl! 112)
(check "PDF" (list (member "story.pdf" (qb/storage-list "explorer")) (room-write-status room))
       '(("story.pdf" "write-notebook.txt") "Your PDF is ready"))
(wait! 5)
(check "the message goes away" (room-write-status room) "Saved")

;;; The size limit, in bytes

(qb/storage-save! "explorer" file (string-append (make-string 65530 #\newline) "\xe9;\xe9;"))
(set! room (room-write-init))
(type! "abc")
(check "full" (list (cursor) (room-write-status room)) '((65530 . 2) "This notebook is full"))
(type! "ab")
(press! key-enter)
(check "Enter counts too" (cursor) '(65530 . 4))
(press! key-backspace key-enter)
(check "there is room again" (cursor) '(65531 . 0))

;;; Mouse

;; Screen geometry at default 1280x800: columns=64, text-width=768, text-left=256, paper-left=192, paper-width=896,
;; text-top=64, line-height=28, char-width=12.
(define (mouse-frame! dt pressed down mods text mouse)
  (room-write-update! room dt sticky pressed down mods text mouse))
(define (m-click! x y)
  (mouse-frame! 0.01 '() '() 0 "" (list x y #t 0)))
(define (m-scroll! sy)
  (mouse-frame! 0.01 '() '() 0 "" (list 500 200 #f sy)))

(reset! "hello world\nsecond line\nthird")
(m-click! 304 64) ; row 0, col 4 ((304-256)/12 = 4)
(check "click row 0 col 4" (cursor) '(0 . 4))
(m-click! 220 96) ; left margin on row 1 -> col 0
(check "click left margin clamps to col 0" (cursor) '(1 . 0))
(m-click! 900 96) ; right of row 1 -> end of line
(check "click right of line clamps to end" (cursor) '(1 . 11))
(m-click! 280 500) ; below last line -> row 2, col 2
(check "click below last line clamps to last row" (cursor) '(2 . 2))
(m-click! 50 64) ; off paper left
(check "click outside paper ignored" (cursor) '(2 . 2))
(m-click! 280 790) ; in status bar below paper
(check "click in status bar ignored" (cursor) '(2 . 2))
(frame! 0.01 '() '() 0 "")
(check "4-arg update ignores mouse" (cursor) '(2 . 2))

;; Wrapped line clicking (soft word wrap and hard word break).
(reset! long)
(press! key-down)
(define wrap-col (cdr (cursor))) ; start of wrapped row 1
(m-click! (+ 256 (* 3 12)) (+ 64 28)) ; wrapped row 1, col 3 within row
(check "click on soft-wrapped row 1" (cursor) (cons 0 (+ wrap-col 3)))
(m-click! 1080 64) ; far right of wrapped row 0 -> row-end, never spills to row 1
(check "click right of soft-wrapped row 0 clamps to row-end" (cursor) (cons 0 (- wrap-col 1)))

(reset! (make-string 150 #\a))
(m-click! 1080 64) ; far right of hard-broken row 0 -> row-end (63)
(check "click right of hard-wrapped row 0 clamps to row-end" (cursor) '(0 . 63))
(m-click! (+ 256 (* 5 12)) (+ 64 28)) ; hard-broken row 1 -> col 64 + 5 = 69
(check "click on hard-wrapped row 1" (cursor) '(0 . 69))

;; Mouse wheel scrolling stays put until user types, moves caret, or clicks.
(reset! (let loop ((n 0) (s "")) (if (= n 80) s (loop (+ n 1) (string-append s "line " (number->string n) "\n")))))
(m-scroll! 5) ; already at top -> stays at top
(check "wheel up at top stays put" (car (room-write-view room)) 0)
(m-scroll! -1) ; scroll down 3 rows
(wait! 1.0) ; let glide settle
(check "wheel down keeps scrolled offset over idle frames" (< (car (room-write-view room)) 0) #t)
(room-write-draw room)
(m-click! 256 64) ; row 0 at top of viewport is now line 3
(check "clicking visible top row after wheel down hits scrolled line" (cursor) '(3 . 0))

;; Scrolling down then typing or pressing a key snaps back to keep caret visible.
(m-scroll! -4) ; scroll down 12 rows (caret on line 3 is now off-screen above)
(wait! 1.0)
(check "wheel down moved caret above viewport" (< (car (room-write-view room)) 0) #t)
(press! key-up)
(check "movement key snaps back to caret" (<= 0 (car (room-write-view room)) (- (cdr (room-write-view room)) 1)) #t)

(m-scroll! -4)
(wait! 1.0)
(check "wheel down again before typing" (< (car (room-write-view room)) 0) #t)
(type! "!")
(check "typing snaps back to caret" (<= 0 (car (room-write-view room)) (- (cdr (room-write-view room)) 1)) #t)

;; Wheel past the end clamps cleanly.
(m-scroll! -100)
(wait! 1.0)
(m-click! 256 64)
(check "wheel down clamps to max-top" (> (car (cursor)) 50) #t)
(room-write-draw room)

;; Short document does not scroll past row 0.
(reset! "short")
(m-scroll! -5)
(wait! 1.0)
(check "wheel down on short doc stays at top" (car (room-write-view room)) 0)

;;; Tips

(define (titles) (map tip-title (room-write-tips room)))
(define (check-clicks-have-tips name)
  (for-each
   (lambda (y)
     (let loop ((x 1))
       (when (< x (km/width))
         (press! key-home)
         (let ((before (cursor)))
           (m-click! x y)
           (unless (or (equal? before (cursor)) (tip-at (room-write-tips room) x y))
             (error (string-append name ": no tip at " (number->string x) "," (number->string y)))))
         (loop (+ x 31)))))
   (list 1 24 66 400 (- (km/height) 45) (- (km/height) 20))))
(reset! "One two three\nfour")
(check "tips" (map (lambda (tip) (list (tip-title tip) (tip-key tip))) (room-write-tips room))
       '(("Paper" #f) ("Words" #f) ("Save" "Ctrl+S") ("PDF" "Ctrl+P") ("Time" "Ctrl+[ ]") ("Rooms" "Esc")))
(check-clicks-have-tips "a story")
(check "in a row"
       (map (lambda (x) (let ((tip (tip-at (room-write-tips room) x (- (km/height) 22)))) (and tip (tip-title tip))))
            '(30 330 500 700 900 1200))
       '("Words" "Save" "PDF" "Time" "Rooms" #f))
(reset! "")
(check-clicks-have-tips "an empty page")

;; Without extra arguments the room reads the real keyboard, which is idle in a headless run.
(reset! "The end")
(define idle (summary))
(room-write-update! room 0.016 sticky)
(check "idle keyboard" (summary) idle)

(define (km-update dt)
  (room-write-update! room dt sticky)
  (km/set-state! "write" (summary)))
(define (km-draw) (room-write-draw room))
