;;; (quietbook room-write) — a quiet page for stories. It saves itself, and Time Travel goes back through the drafts.
(define-library (quietbook room-write)
  (export room-write-init room-write-update! room-write-draw room-write-state-summary room-write-tips room-write-set-profile!
          room-write-save! room-write-flush! room-write-text room-write-cursor room-write-status room-write-view
          write-wrap-text write-count-words)
  (import (scheme base) (scheme char) (scheme inexact)
          (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input) (quietbook history)
          (quietbook tooltip))
  (begin
    (define filename "write-notebook.txt")
    (define max-bytes 65536)
    (define max-drafts 200)
    (define save-seconds 2.0)
    (define message-seconds 3)
    (define blink-seconds 1.2)

    (define char-width 12) ; the built-in font at scale 2
    (define char-height 14)
    (define line-height 28)
    (define max-columns 64)
    (define side-margin 64) ; from the edge of the paper to the text
    (define top-margin 40)
    (define paper-top 24)
    (define status-height 44)
    (define context-rows 2) ; kept in view above and below the caret

    (define (clamp n low high) (max low (min high n)))

    ;;; Pure text helpers

    ;; Splits one line into rows of at most `cols` characters, as (start . end) pairs. The space a row breaks at belongs
    ;; to no row. A word longer than a row is cut.
    (define (wrap-line text cols)
      (let loop ((chars (string->list text)) (i 0) (start 0) (gap #f) (rows '()))
        (cond ((null? chars) (reverse (cons (cons start i) rows)))
              ((< (- i start) cols)
               (loop (cdr chars) (+ i 1) start (if (and (char=? (car chars) #\space) (> i start)) i gap) rows))
              ((char=? (car chars) #\space) (loop (cdr chars) (+ i 1) (+ i 1) #f (cons (cons start i) rows)))
              (gap (loop chars i (+ gap 1) #f (cons (cons start gap) rows)))
              (else (loop chars i i #f (cons (cons start i) rows))))))

    (define (split-lines text)
      (let loop ((chars (string->list text)) (line '()) (lines '()))
        (cond ((null? chars) (reverse (cons (list->string (reverse line)) lines)))
              ((char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) lines)))
              (else (loop (cdr chars) (cons (car chars) line) lines)))))

    ;; Returns the list of rows that `text` fills on a page `max-cols` wide.
    (define (write-wrap-text text max-cols)
      (apply append
             (map (lambda (line)
                    (map (lambda (row) (string-copy line (car row) (cdr row))) (wrap-line line (max 1 max-cols))))
                  (split-lines text))))

    (define (write-count-words text)
      (let loop ((chars (string->list text)) (inside? #f) (n 0))
        (cond ((null? chars) n)
              ((char-whitespace? (car chars)) (loop (cdr chars) #f n))
              (else (loop (cdr chars) #t (if inside? n (+ n 1)))))))

    ;; Tabs become two spaces, and other control characters are dropped.
    (define (tidy text)
      (let loop ((chars (string->list text)) (kept '()))
        (cond ((null? chars) (list->string (reverse kept)))
              ((char=? (car chars) #\tab) (loop (cdr chars) (cons #\space (cons #\space kept))))
              ((or (char=? (car chars) #\newline) (printable? (car chars))) (loop (cdr chars) (cons (car chars) kept)))
              (else (loop (cdr chars) kept)))))

    (define (printable? ch) (or (char<=? #\space ch #\~) (> (char->integer ch) 159)))

    ;;; Drafts

    ;; A line never changes, except that it remembers how it last wrapped.
    (define-record-type <line>
      (make-line text chars bytes words cols rows)
      line?
      (text line-text)
      (chars line-chars)
      (bytes line-bytes)
      (words line-words)
      (cols line-cols set-line-cols!)
      (rows line-rows set-line-rows!))

    (define (new-line text)
      (make-line text (string-length text) (bytevector-length (string->utf8 text)) (write-count-words text) 0 '()))

    (define (rows-of line)
      (let ((cols (columns)))
        (unless (= cols (line-cols line))
          (set-line-rows! line (wrap-line (line-text line) cols))
          (set-line-cols! line cols))
        (line-rows line)))

    ;; Never changed after it is made, so Time Travel can keep it. `lines` is a vector with at least one line, and the
    ;; cursor is always inside the text. The counts are for the whole text, newlines included.
    (define-record-type <draft>
      (make-draft lines row col chars bytes words)
      draft?
      (lines lines)
      (row row)
      (col col)
      (chars chars)
      (bytes bytes)
      (words words))

    (define (sum count lines)
      (let loop ((i (- (vector-length lines) 1)) (total 0))
        (if (< i 0) total (loop (- i 1) (+ total (count (vector-ref lines i)))))))

    ;; Opens at the end, ready to go on writing.
    (define (text->draft text)
      (let* ((lines (list->vector (map new-line (split-lines (tidy text)))))
             (last (- (vector-length lines) 1)))
        (make-draft lines last (line-chars (vector-ref lines last))
                    (+ last (sum line-chars lines)) (+ last (sum line-bytes lines)) (sum line-words lines))))

    (define (draft-text d)
      (let ((out (open-output-string)))
        (vector-for-each (lambda (line) (write-string (line-text line) out) (newline out)) (lines d))
        (let ((text (get-output-string out)))
          (string-copy text 0 (chars d))))) ; without the last newline

    (define (line-at d row) (vector-ref (lines d) row))
    (define (line d) (line-at d (row d)))
    (define (last-row d) (- (vector-length (lines d)) 1))
    (define (before-cursor d) (string-copy (line-text (line d)) 0 (col d)))
    (define (after-cursor d) (string-copy (line-text (line d)) (col d)))

    (define (move d row col) (make-draft (lines d) row col (chars d) (bytes d) (words d)))

    ;; Replaces the lines from `from` up to but not including `to`, and puts the cursor at `row` and `col`.
    (define (replace d from to row col . texts)
      (let* ((new (list->vector (map new-line texts)))
             (old (vector-copy (lines d) from to))
             (newlines (- (vector-length new) (vector-length old)))
             (change (lambda (count) (- (sum count new) (sum count old)))))
        (make-draft (vector-append (vector-copy (lines d) 0 from) new (vector-copy (lines d) to))
                    row col
                    (+ (chars d) newlines (change line-chars))
                    (+ (bytes d) newlines (change line-bytes))
                    (+ (words d) (change line-words)))))

    (define (insert d text)
      (replace d (row d) (+ (row d) 1) (row d) (+ (col d) (string-length text))
               (string-append (before-cursor d) text (after-cursor d))))

    (define (split d) (replace d (row d) (+ (row d) 1) (+ (row d) 1) 0 (before-cursor d) (after-cursor d)))

    (define (left d)
      (cond ((> (col d) 0) (move d (row d) (- (col d) 1)))
            ((> (row d) 0) (move d (- (row d) 1) (line-chars (line-at d (- (row d) 1)))))
            (else d)))

    (define (right d)
      (cond ((< (col d) (line-chars (line d))) (move d (row d) (+ (col d) 1)))
            ((< (row d) (last-row d)) (move d (+ (row d) 1) 0))
            (else d)))

    ;; Removes the character after the cursor, or joins the next line to this one.
    (define (delete d)
      (let ((r (row d)))
        (cond ((< (col d) (line-chars (line d)))
               (replace d r (+ r 1) r (col d) (string-append (before-cursor d) (string-copy (after-cursor d) 1))))
              ((< r (last-row d))
               (replace d r (+ r 2) r (col d) (string-append (line-text (line d)) (line-text (line-at d (+ r 1))))))
              (else d))))

    (define (backspace d) (if (= 0 (row d) (col d)) d (delete (left d))))

    ;;; Places: a row on the page, as (line . row within that line)

    (define (caret-place d)
      (let loop ((rows (rows-of (line d))) (i 0))
        (if (or (null? (cdr rows)) (< (col d) (car (cadr rows))))
            (cons (row d) i)
            (loop (cdr rows) (+ i 1)))))

    (define (place-row d place) (list-ref (rows-of (line-at d (car place))) (cdr place)))
    (define (last-place d line) (cons line (- (length (rows-of (line-at d line))) 1)))
    (define (place<? a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))

    ;; These two return #f past the ends.
    (define (place-after d place)
      (cond ((< (cdr place) (cdr (last-place d (car place)))) (cons (car place) (+ (cdr place) 1)))
            ((< (car place) (last-row d)) (cons (+ (car place) 1) 0))
            (else #f)))
    (define (place-before d place)
      (cond ((> (cdr place) 0) (cons (car place) (- (cdr place) 1)))
            ((> (car place) 0) (last-place d (- (car place) 1)))
            (else #f)))

    ;; Takes up to `n` steps, stopping at the ends.
    (define (walk d place n step)
      (let ((next (and (> n 0) (step d place)))) (if next (walk d next (- n 1) step) place)))

    ;; How many rows `b` is below `a`, counting no more than `limit`.
    (define (distance d a b limit)
      (let loop ((a a) (n 0))
        (if (and (< n limit) (place<? a b)) (loop (place-after d a) (+ n 1)) n)))

    ;; The last cursor column that is still on this row. If the row ends inside a word, the next one starts at its end.
    (define (row-end d place)
      (let* ((span (place-row d place)) (next (place-after d place)))
        (if (and next (> (cdr next) 0) (= (cdr span) (car (place-row d next))))
            (max (car span) (- (cdr span) 1))
            (cdr span))))

    ;;; The room

    ;; `goal` is the column that Up and Down aim for, or #f. `top` is the place at the top of the page, and `glide` is how
    ;; many rows the page still has to scroll to get there. `scrolled?` stays #t after wheel scrolling until the user
    ;; types, navigates, or clicks. `idle` is the time since the last edit, and `blink` since the caret last moved.
    (define-record-type <notebook>
      (make-notebook profile draft history goal top glide dirty? idle saved blink shortcut? message message-time
                     scrolled?)
      notebook?
      (profile profile set-profile!)
      (draft draft set-draft!)
      (history history set-history!)
      (goal goal set-goal!)
      (top top set-top!)
      (glide glide set-glide!)
      (dirty? dirty? set-dirty!)
      (idle idle set-idle!)
      (saved saved set-saved!)
      (blink blink set-blink!)
      (shortcut? shortcut? set-shortcut!)
      (message message set-message!)
      (message-time message-time set-message-time!)
      (scrolled? scrolled? set-scrolled!))

    ;; Work is loaded and saved for `profile`, a slug.
    (define (room-write-init . profile)
      (let ((st (make-notebook #f #f #f #f #f 0 #f 0 0 0 #f #f 0 #f)))
        (open! st (if (pair? profile) (car profile) "explorer"))
        st))

    (define (open! st profile)
      (let ((d (text->draft (or (qb/storage-load profile filename) ""))))
        (set-profile! st profile)
        (set-draft! st d)
        (set-history! st (history-new d max-drafts))
        (set-goal! st #f)
        (set-top! st '(0 . 0))
        (set-dirty! st #f)
        (set-saved! st 0)
        (set-message! st #f)
        (set-scrolled! st #f)
        (keep-caret-visible! st)
        (set-glide! st 0)))

    (define (room-write-text st) (draft-text (draft st)))
    (define (room-write-cursor st) (cons (row (draft st)) (col (draft st))))

    ;; What the corner of the page says.
    (define (room-write-status st)
      (or (message st) (if (and (> (saved st) 0) (not (dirty? st))) "Saved" "")))

    (define (say! st text)
      (set-message! st text)
      (set-message-time! st message-seconds))

    (define (same-text? a b) (eq? (lines a) (lines b)))

    (define (remember! st)
      (unless (same-text? (draft st) (history-current (history st)))
        (history-push! (history st) (draft st))))

    ;; Returns whether it worked. If not, the text stays dirty, and the auto-save tries again.
    (define (room-write-save! st)
      (let ((ok? (qb/storage-save! (profile st) filename (room-write-text st))))
        (remember! st)
        (set-idle! st 0)
        (if ok?
            (begin (set-dirty! st #f) (set-saved! st (+ (saved st) 1)) (set-message! st #f))
            (say! st "Could not save"))
        ok?))

    ;; Saves only what is not saved yet. Returns #f if that did not work.
    (define (room-write-flush! st) (or (not (dirty? st)) (room-write-save! st)))

    ;; Saves the old story and opens the new kid's. Returns #f, and stays, if the old one cannot be saved.
    (define (room-write-set-profile! st profile-slug)
      (or (string=? profile-slug (profile st))
          (and (room-write-flush! st)
               (begin (open! st profile-slug) #t))))

    (define (print! st)
      (say! st (if (qb/print-pdf! (profile st) "story.pdf" "My QuietBook Story" (room-write-text st) #t)
                   "Your PDF is ready"
                   "Could not make the PDF")))

    (define (travel! st step!)
      (remember! st)
      (set-draft! st (step! (history st)))
      (set-goal! st #f))

    ;;; One frame

    (define (columns)
      (clamp (exact (floor (/ (- (km/width) (* 2 side-margin)) char-width))) 1 max-columns))
    (define (paper-height) (- (km/height) paper-top status-height))
    (define (page-rows) (max 1 (exact (floor (/ (- (paper-height) (* 2 top-margin)) line-height)))))
    (define (text-left) (/ (- (km/width) (* char-width (columns))) 2))
    (define (paper-left) (- (text-left) side-margin))
    (define (paper-width) (+ (* char-width (columns)) (* 2 side-margin)))
    (define (text-top) (+ paper-top top-margin))
    (define (on-paper? mx my)
      (and (<= (paper-left) mx) (< mx (+ (paper-left) (paper-width)))
           (<= paper-top my) (< my (+ paper-top (paper-height)))))

    (define (clamp-top d place)
      (let ((end (last-place d (min (car place) (last-row d)))))
        (if (place<? end place) end place)))

    (define caret-keys
      (list key-left key-right key-up key-down key-pgup key-pgdn key-home key-end
            key-backspace key-delete key-tab key-enter))

    (define (any-pressed? codes pressed?)
      (and (pair? codes) (or (pressed? (car codes)) (any-pressed? (cdr codes) pressed?))))

    (define (change! st d)
      (set-draft! st d)
      (set-goal! st #f))

    ;; Moves up or down by rows on the page, back to the same column where the row is long enough.
    (define (move-rows! st n step)
      (let* ((d (draft st))
             (from (caret-place d))
             (goal (or (goal st) (- (col d) (car (place-row d from)))))
             (to (walk d from n step)))
        (unless (equal? from to)
          (set-draft! st (move d (car to) (min (+ goal (car (place-row d to))) (row-end d to))))
          (set-goal! st goal))))

    (define (add! st d)
      (if (> (bytes d) max-bytes)
          (say! st "This notebook is full")
          (change! st d)))

    ;; What can be typed. The key left of 1 belongs to the room switcher.
    (define (typed-text sticky text)
      (let loop ((chars (string->list text)) (typed '()))
        (cond ((null? chars) (list->string (reverse typed)))
              ((and (printable? (car chars)) (not (memv (car chars) '(#\` #\~))))
               (loop (cdr chars) (cons (sticky-input-apply-shift sticky (car chars)) typed)))
              (else (loop (cdr chars) typed)))))

    (define (edit! st sticky pressed? text)
      (when (pressed? key-left) (change! st (left (draft st))))
      (when (pressed? key-right) (change! st (right (draft st))))
      (when (pressed? key-up) (move-rows! st 1 place-before))
      (when (pressed? key-down) (move-rows! st 1 place-after))
      (when (pressed? key-pgup) (move-rows! st (max 1 (- (page-rows) 1)) place-before))
      (when (pressed? key-pgdn) (move-rows! st (max 1 (- (page-rows) 1)) place-after))
      (when (pressed? key-home)
        (let ((d (draft st))) (change! st (move d (row d) (car (place-row d (caret-place d)))))))
      (when (pressed? key-end)
        (let ((d (draft st))) (change! st (move d (row d) (row-end d (caret-place d))))))
      (when (pressed? key-backspace) (change! st (backspace (draft st))))
      (when (pressed? key-delete) (change! st (delete (draft st))))
      (when (pressed? key-tab) (add! st (insert (draft st) "  ")))
      (let ((typed (typed-text sticky text)))
        (unless (string=? typed "") (add! st (insert (draft st) typed))))
      (when (pressed? key-enter)
        (add! st (split (draft st)))
        (remember! st)))

    (define (click-paper! st mx my)
      (let* ((d (draft st))
             (t (clamp-top d (top st)))
             (behind (exact (ceiling (max 0 (glide st)))))
             (offset (max (- behind) (exact (floor (- (/ (- my (text-top)) line-height) (glide st))))))
             (place (if (< offset 0)
                        (walk d t (- offset) place-before)
                        (walk d t offset place-after)))
             (span (place-row d place))
             (rel (exact (round (/ (- mx (text-left)) char-width))))
             (target-col (clamp (+ (car span) rel) (car span) (row-end d place))))
        (change! st (move d (car place) target-col))
        (set-scrolled! st #f)))

    (define (scroll-page! st amount)
      (unless (= amount 0)
        (let* ((d (draft st))
               (rows (page-rows))
               (old (clamp-top d (top st)))
               (steps (max 1 (exact (round (* 3 (abs amount))))))
               (max-top (walk d (last-place d (last-row d)) (- rows 1) place-before))
               (candidate (if (> amount 0)
                              (walk d old steps place-before)
                              (walk d old steps place-after)))
               (new (if (place<? max-top candidate) max-top candidate))
               (moved (- (distance d old new rows) (distance d new old rows))))
          (set-top! st new)
          (unless (= moved 0)
            (set-glide! st (clamp (+ (glide st) moved) (- rows) rows))
            (set-scrolled! st #t)))))

    ;; Scrolls no farther than it must. The page glides there, but never so far behind that the caret is off it.
    (define (keep-caret-visible! st)
      (let* ((d (draft st))
             (rows (page-rows))
             (context (min context-rows (quotient (- rows 1) 2)))
             (caret (caret-place d))
             (old (clamp-top d (top st)))
             (highest (walk d caret (- rows 1 context) place-before))
             (lowest (walk d caret context place-before))
             (new (cond ((place<? old highest) highest) ((place<? lowest old) lowest) (else old)))
             (caret-row (distance d new caret rows)))
        (set-top! st new)
        (set-glide! st (clamp (+ (glide st) (distance d old new rows) (- (distance d new old rows)))
                              (- caret-row) (- rows 1 caret-row)))))

    ;; The caret's row on the page, a fraction while it scrolls, and how many rows the page has.
    (define (room-write-view st)
      (let* ((d (draft st))
             (rows (page-rows))
             (t (clamp-top d (top st)))
             (caret (caret-place d)))
        (cons (+ (glide st) (distance d t caret rows) (- (distance d caret t rows))) rows)))

    ;; `sticky` must already be updated for this frame. Tests can pass the key codes pressed this frame, the key codes
    ;; that are down, the modifier bits, the typed text, and optionally the mouse as (mx my left-pressed? scroll-y).
    (define (room-write-update! st dt sticky . input)
      (let* ((test? (pair? input))
             (pressed? (if test? (lambda (code) (memv code (car input))) km/key-pressed?))
             (down? (if test? (lambda (code) (memv code (cadr input))) km/key-down?))
             (mods (if test? (list-ref input 2) (km/mods)))
             (text (if test? (list-ref input 3) (qb/text-input)))
             (mouse (cond ((not test?) (list (km/mouse-x) (km/mouse-y) (km/mouse-pressed? 0) (km/scroll-y)))
                          ((>= (length input) 5) (list-ref input 4))
                          (else #f)))
             (before (draft st)))
        (when (message st)
          (set-message-time! st (- (message-time st) dt))
          (when (<= (message-time st) 0) (set-message! st #f)))
        (set-glide! st (if (< (abs (glide st)) 0.02) 0 (* (glide st) (max 0 (- 1 (* 14 dt))))))
        (cond ((<= mods mod-shift) ; no Ctrl, Alt, or Gui
               (edit! st sticky pressed? text)
               (when (any-pressed? caret-keys pressed?) (set-scrolled! st #f)))
              ((= mods mod-ctrl)
               ;; Komodo reports a key held with Ctrl as pressed again and again. That suits Time Travel only.
               (when (pressed? 91) (travel! st history-rewind!)) ; [
               (when (pressed? 93) (travel! st history-forward!)))) ; ]
        (unless (eq? before (draft st)) (set-scrolled! st #f))
        (when mouse
          (let ((mx (list-ref mouse 0))
                (my (list-ref mouse 1))
                (left-pressed? (list-ref mouse 2))
                (scroll-y (list-ref mouse 3)))
            (when (and left-pressed? (on-paper? mx my)) (click-paper! st mx my))
            (when (not (= scroll-y 0)) (scroll-page! st scroll-y))))
        (set-blink! st (if (eq? before (draft st)) (+ (blink st) dt) 0))
        (cond ((not (same-text? before (draft st)))
               (set-dirty! st #t)
               (set-idle! st 0))
              ((dirty? st)
               (set-idle! st (+ (idle st) dt))
               (when (>= (idle st) save-seconds) (room-write-save! st))))
        (when (and (= mods mod-ctrl) (not (shortcut? st)))
          (when (pressed? 115) (room-write-save! st)) ; s
          (when (pressed? 112) (print! st))) ; p
        (set-shortcut! st (or (down? 115) (down? 112)))
        (unless (scrolled? st) (keep-caret-visible! st))))

    ;; The keys in the status bar, as (key word title text).
    (define hints
      '(("Ctrl+S" "save" "Save" "Keep your story now.")
        ("Ctrl+P" "PDF" "PDF" "Make your story into pages to print.")
        ("Ctrl+[ ]" "time" "Time" "Go back to how your story was, or forward again.")
        ("Esc" "rooms" "Rooms" "Go to another room.")))
    (define (hint-label hint) (string-append (car hint) ": " (cadr hint)))
    (define (label-width text) (* char-width (string-length text)))
    (define hint-gap (* 2 char-width))

    ;; Calls (visit hint x width) for each hint that shows, and returns the list of results.
    (define (map-hints visit)
      (let ((widths (map (lambda (hint) (label-width (hint-label hint))) hints)))
        (if (< (km/width) 1200) ; they would run into the other two
            '()
            (let loop ((rest hints) (widths widths)
                       (x (/ (- (km/width) (apply + (* hint-gap (- (length hints) 1)) widths)) 2)))
              (if (null? rest)
                  '()
                  (cons (visit (car rest) x (car widths))
                        (loop (cdr rest) (cdr widths) (+ x (car widths) hint-gap))))))))

    (define (count-label st)
      (let ((n (words (draft st)))) (string-append (number->string n) (if (= n 1) " word" " words"))))

    (define (room-write-tips st)
      (define (bar-rect x w) (list x (- (km/height) status-height) w status-height))
      (append (list (make-tip (list (paper-left) paper-top (paper-width) (paper-height)) "Paper"
                              "Click where you want to write." #f)
                    (make-tip (bar-rect 24 (label-width (count-label st))) "Words" "This is how many words you wrote." #f))
              (map-hints (lambda (hint x w) (make-tip (bar-rect x w) (list-ref hint 2) (list-ref hint 3) (car hint))))))

    (define (room-write-state-summary st)
      (let ((d (draft st)) (number number->string))
        (string-append "lines=" (number (vector-length (lines d)))
                       " words=" (number (words d))
                       " chars=" (number (chars d))
                       " dirty=" (if (dirty? st) "#t" "#f")
                       " saved=" (number (saved st)))))

    ;;; Drawing

    (define (draw-label text x y color) (apply km/text text x y 2 color))

    (define (draw-page st x y)
      (let* ((d (draft st))
             (caret (caret-place d))
             (t (clamp-top d (top st)))
             (behind (exact (ceiling (max 0 (glide st)))))
             (first (walk d t behind place-before))
             (row-y (+ y (* line-height (- (glide st) (distance d first t behind)))))
             (ink (qb-palette-color 'ink)))
        (let loop ((place first) (n (+ (page-rows) behind (exact (ceiling (abs (glide st)))))) (y row-y))
          (when (and place (> n 0))
            (let ((span (place-row d place)))
              (draw-label (string-copy (line-text (line-at d (car place))) (car span) (cdr span)) x y ink)
              (when (and (equal? place caret)
                         (let ((beats (/ (blink st) blink-seconds))) (< (- beats (floor beats)) 0.6)))
                (apply km/rect (+ x -2 (* char-width (- (col d) (car span)))) (- y 4) 2 (+ char-height 8)
                       (qb-palette-color 'accent-teal))))
            (loop (place-after d place) (- n 1) (+ y line-height))))))

    (define (draw-status st)
      (let* ((y (- (km/height) 29))
             (muted (qb-palette-color 'muted-ink))
             (status (room-write-status st)))
        (draw-label (count-label st) 24 y muted)
        (map-hints (lambda (hint x w) (draw-label (hint-label hint) x y muted)))
        (draw-label status (- (km/width) 24 (label-width status)) y muted)))

    (define (room-write-draw st)
      (let* ((x (text-left))
             (px (paper-left))
             (pw (paper-width)))
        (apply km/clear (qb-palette-color 'panel-bg))
        (apply km/rect px paper-top pw (paper-height) (qb-palette-color 'canvas-bg))
        (apply km/rect-lines px paper-top pw (paper-height) 1 (qb-palette-color 'panel-border))
        (km/push-clip px (+ paper-top 1) pw (- (paper-height) 2))
        (draw-page st x (text-top))
        (km/pop-clip)
        (draw-status st)
        (qb-draw-help)))))
