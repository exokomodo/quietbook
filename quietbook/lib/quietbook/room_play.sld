;;; (quietbook room-play) — type a word, a sum, or a number pattern, spelled any old way, and see it drawn.
;;; Reading a line gives an alist, always with a `kind`. A picture is a symbol, one of the names in `drawings`.
;;;   ((kind . empty))
;;;   ((kind . word) (word . "dino") (picture . dino)), or kind `color` for a paint splash
;;;   ((kind . math) (value . 6) (expr . "2 * 3") (icon . star) (grid . (2 . 3)) (noun . "stars") (items 2 * 3))
;;;   ((kind . pattern) (numbers 2 4 6 8) (step . 2) (next 10 12 14))
;;;   ((kind . sentence) (text . "the dog") (pictures dog))
(define-library (quietbook room-play)
  (export room-play-init room-play-update! room-play-draw room-play-state-summary room-play-merge-custom-words!
          room-play-input room-play-result room-play-recent
          play-vocabulary play-evaluate-input play-detect-pattern play-normalize-math play-spoken-text)
  (import (scheme base) (scheme char) (scheme inexact) (summa color) (summa expr) (summa fuzzy)
          (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input))
  (begin
    (define strip-height 40)
    (define max-input 60) ; characters
    (define max-recent 30)
    (define max-digits 15) ; what fits in a double

    (define (field name alist) (let ((entry (assq name alist))) (and entry (cdr entry))))
    (define (keep keep? items)
      (cond ((null? items) '())
            ((keep? (car items)) (cons (car items) (keep keep? (cdr items))))
            (else (keep keep? (cdr items)))))
    (define (take items n)
      (if (or (= n 0) (null? items)) '() (cons (car items) (take (cdr items) (- n 1)))))
    (define (join strings between)
      (if (null? strings)
          ""
          (apply string-append (car strings) (map (lambda (s) (string-append between s)) (cdr strings)))))

    ;;; Pictures

    (define colors
      (map (lambda (entry)
             (cons (car entry) (map (lambda (n) (exact (round (* 255 n)))) (color-parse (cadr entry)))))
           '((red "#b8504a") (blue "#5b82a3") (green "#6b8e78") (yellow "#e0bc6a") (purple "#7d6a8f")
             (teal "#3d6b66") (orange "#d08158") (pink "#d99aa0")
             (paper "#f6f1e7") (white "#fffdf8") (ink "#2b2723") (brown "#82603f") (tan "#c9a06c") (gray "#9c9388")
             (sky "#8fb4cc") (leaf "#557a66") (cream "#ebdcb4") (mist "#bccbd2"))))

    (define radians (/ (acos -1.0) 180))
    (define (around count start radius) ; points on a circle
      (let loop ((n 0) (points '()))
        (if (= n count)
            (reverse points)
            (let ((angle (* radians (+ start (* n (/ 360 count))))))
              (loop (+ n 1) (cons (list (* radius (cos angle)) (* radius (sin angle))) points))))))

    ;; Each shape is (circle x y radius color), (rect x y w h color), (triangle x y x y x y color), or
    ;; (line x y x y thickness color), in a square from -50 to 50 that is `paper` underneath.
    (define (splash name)
      `((circle 0 0 27 ,name) (circle -20 -12 15 ,name) (circle 19 -14 17 ,name) (circle -17 16 16 ,name)
        (circle 18 15 14 ,name) (circle 2 -28 9 ,name) (circle -42 -28 5 ,name) (circle 41 -36 6 ,name)
        (circle 43 24 4 ,name) (circle -38 34 6 ,name) (circle 6 43 5 ,name)
        (circle -12 -12 6 white) (circle -2 -17 3 white)))

    (define drawings
      `((sun ,@(map (lambda (in out) `(line ,@in ,@out 6 orange)) (around 8 0 33) (around 8 0 46))
             (circle 0 0 27 yellow) (circle -9 -4 3 ink) (circle 9 -4 3 ink)
             (line -7 8 0 11 2 ink) (line 0 11 7 8 2 ink))
        (moon (circle 0 0 40 yellow) (circle 18 -10 33 paper) (circle 30 -26 3 yellow) (circle 20 4 2 yellow))
        ;; Five overlapping triangles, each from a tip to the two inner corners beyond the middle.
        (star ,@(map (lambda (tip a b) `(triangle ,@tip ,@a ,@b yellow))
                     (around 5 270 46) (around 5 378 21) (around 5 522 21)))
        (cat (triangle -34 -6 -32 -46 -4 -28 gray) (triangle 34 -6 32 -46 4 -28 gray)
             (triangle -30 -20 -28 -38 -14 -28 pink) (triangle 30 -20 28 -38 14 -28 pink)
             (circle 0 4 36 gray) (circle -14 -4 5 ink) (circle 14 -4 5 ink) (circle -13 -6 2 white)
             (circle 15 -6 2 white) (triangle -5 9 5 9 0 15 pink) (line -8 17 0 22 2 ink) (line 0 22 8 17 2 ink)
             (line -20 12 -46 7 2 ink) (line -20 17 -46 20 2 ink) (line 20 12 46 7 2 ink) (line 20 17 46 20 2 ink))
        (dog (circle 0 0 34 tan) (circle -32 -14 12 brown) (circle 32 -14 12 brown) (rect -44 -14 24 28 brown)
             (rect 20 -14 24 28 brown) (circle -32 14 12 brown) (circle 32 14 12 brown) (circle 0 16 18 cream)
             (circle -11 -8 5 ink) (circle 11 -8 5 ink) (circle -10 -10 2 white) (circle 12 -10 2 white)
             (circle 0 8 6 ink) (line 0 12 0 20 2 ink) (rect -4 21 8 5 pink) (circle 0 26 4 pink))
        (dino (triangle -4 -2 -50 26 -6 30 green) (triangle -30 8 -20 0 -24 -10 orange)
              (triangle -18 0 -6 -6 -14 -18 orange) (triangle -4 -6 8 -12 0 -26 orange)
              (triangle 5 -14 13 -24 4 -36 orange)
              (circle -2 14 22 green) (line 8 8 21 -28 17 green) (circle 22 -32 13 green) (rect 22 -36 20 15 green)
              (circle 42 -28 7 green) (rect -17 26 11 20 green) (rect 4 26 11 20 green)
              (circle -4 18 11 cream) (circle 23 -36 3 ink) (line 32 -25 45 -25 2 ink))
        (rocket (triangle -13 24 13 24 0 48 orange) (triangle -7 24 7 24 0 38 yellow)
                (triangle -14 2 -34 28 -14 24 red) (triangle 14 2 34 28 14 24 red)
                (rect -15 -20 30 46 mist) (triangle -15 -20 15 -20 0 -48 red)
                (circle 0 -4 9 blue) (circle 0 -4 6 white) (rect -15 16 30 4 red))
        (tree (rect -7 10 14 38 brown) (circle -18 0 20 green) (circle 18 0 20 green) (circle 0 -20 24 green)
              (circle 0 4 18 green) (circle -10 -16 4 leaf) (circle 12 -6 4 leaf) (circle -16 6 4 leaf))
        (flower (line 0 0 0 48 5 leaf) (triangle 0 40 22 24 6 26 leaf) (triangle 0 44 -22 28 -6 30 leaf)
                ,@(map (lambda (at) `(circle ,(car at) ,(- (cadr at) 16) 11 pink)) (around 6 30 18))
                (circle 0 -16 11 yellow))
        (house (rect 16 -42 9 24 brown) (rect -32 -8 64 52 cream) (triangle -44 -8 44 -8 0 -44 red)
               (rect -8 14 16 30 brown) (circle 4 30 2 yellow) (rect -26 4 13 13 sky) (rect 13 4 13 13 sky))
        (boat (rect -2 -46 4 58 brown) (triangle 5 -42 5 6 34 6 white) (triangle 5 -38 5 6 30 6 orange)
              (triangle -5 -30 -5 6 -28 6 yellow)
              (rect -26 12 52 20 red) (triangle -44 12 -26 12 -26 32 red) (triangle 44 12 26 12 26 32 red)
              (line -48 38 -24 38 4 blue) (line -14 38 14 38 4 blue) (line 24 38 48 38 4 blue))
        (rainbow ,@(map (lambda (radius color) `(circle 0 22 ,radius ,color))
                        '(48 42 36 30 24 18) '(red orange yellow green blue purple))
                 (circle 0 22 12 paper) (rect -50 22 100 49 paper)
                 (circle -38 24 9 mist) (circle -27 22 11 mist) (circle -18 26 8 mist)
                 (circle 38 24 9 mist) (circle 27 22 11 mist) (circle 18 26 8 mist))
        (heart (circle -18 -14 21 red) (circle 18 -14 21 red) (triangle -36 -3 36 -3 0 42 red) (rect -18 -14 36 12 red)
               (circle -22 -20 6 pink))
        (music (circle -24 30 12 purple) (circle 22 22 12 purple) (rect -17 -32 5 62 purple) (rect 29 -40 5 62 purple)
               (triangle -17 -32 34 -40 34 -26 purple) (triangle -17 -32 34 -26 -17 -18 purple))
        (cloud (circle -24 8 18 mist) (circle 26 8 16 mist) (circle -6 -8 23 mist) (circle 14 -2 18 mist)
               (rect -24 6 50 18 mist) (circle 0 12 14 mist))
        (fish (triangle 16 0 46 -24 46 24 orange) (triangle -14 -18 14 -18 8 -36 orange) (circle -8 0 27 orange)
              (triangle -14 0 10 0 6 14 yellow) (circle -21 -6 5 white) (circle -22 -6 3 ink)
              (circle -44 -20 3 sky) (circle -40 -32 4 sky))
        (bird (triangle 14 4 48 -8 40 16 blue) (circle 0 6 26 blue) (circle -17 -16 17 blue)
              (triangle -31 -20 -31 -10 -48 -13 orange) (triangle -4 2 24 2 12 24 sky) (circle -21 -20 3 ink)
              (line -4 30 -4 44 3 orange) (line 8 30 8 44 3 orange) (line -10 44 -2 44 3 orange) (line 2 44 10 44 3 orange))
        (apple (circle -14 4 24 red) (circle 14 4 24 red) (circle -9 20 22 red) (circle 9 20 22 red) (line 0 -12 4 -34 5 brown)
               (triangle 4 -24 28 -38 22 -20 leaf) (circle -20 -2 5 pink))
        ,@(map (lambda (name) (cons name (splash name))) '(red blue green yellow purple teal orange pink))))

    (define color-names '(red blue green yellow purple teal orange pink))

    ;; What a kid can type, as (word . picture). Family words go in front of these.
    (define play-vocabulary
      (append (map (lambda (entry) (cons (symbol->string (car entry)) (car entry))) drawings)
              '(("dinosaur" . dino))))

    ;;; Forgiving words

    ;; Letters that sound or look alike. Mixing up any others gives a real word too often: mouse is not a house.
    (define alike (map string->list '("aeiouy" "cksq" "sz" "fv" "bdpq" "gj")))
    (define (alike? a b)
      (let loop ((groups alike))
        (and (pair? groups) (or (and (memv a (car groups)) (memv b (car groups)) #t) (loop (cdr groups))))))

    ;; Whether two words of the same length differ only by swapped neighbors and, past three letters, alike letters.
    (define (same-length-slip? a b)
      (let loop ((as (string->list a)) (bs (string->list b)))
        (cond ((null? as) #t)
              ((char=? (car as) (car bs)) (loop (cdr as) (cdr bs)))
              ((and (pair? (cdr as)) (char=? (car as) (cadr bs)) (char=? (cadr as) (car bs)))
               (loop (cddr as) (cddr bs)))
              (else (and (> (string-length a) 3) (alike? (car as) (car bs)) (loop (cdr as) (cdr bs)))))))

    ;; How far `typed` is from `word`, or #f if that is too far to be a slip.
    (define (slip typed word)
      (let ((n (string-length typed)) (m (string-length word)))
        (and (> n 2) (> m 2)
             (<= (abs (- n m)) 2)
             (or (not (= n m)) (same-length-slip? typed word))
             (let ((distance (fuzzy-damerau typed word))) (and (<= distance (if (< n 6) 1 2)) distance)))))

    (define (closest typed words)
      (let loop ((words words) (best #f) (best-distance 3))
        (if (null? words)
            best
            (let ((distance (slip typed (caar words))))
              (if (and distance (< distance best-distance))
                  (loop (cdr words) (car words) distance)
                  (loop (cdr words) best best-distance))))))

    (define (without-ending word ending)
      (let ((n (- (string-length word) (string-length ending))))
        (and (> n 0) (string=? (string-copy word n) ending) (string-copy word 0 n))))

    ;; These take a lowercase word and return its (word . picture) entry, or #f.
    (define (known-word typed vocab)
      (let ((one (without-ending typed "s")) (each (without-ending typed "es")))
        (or (assoc typed vocab) (and one (assoc one vocab)) (and each (assoc each vocab)))))
    (define (match-word typed vocab)
      (let ((one (without-ending typed "s")))
        (or (known-word typed vocab) (closest typed vocab) (and one (closest one vocab)))))

    ;;; Numbers

    (define (digit? ch) (char<=? #\0 ch #\9))
    (define (letter? ch) (or (char<=? #\a ch #\z) (char=? ch #\')))

    ;; The exact value of digits with an optional minus and decimal point, or #f.
    (define (parse-number text)
      (let ((negative? (and (> (string-length text) 0) (char=? (string-ref text 0) #\-))))
        (let loop ((chars (string->list (if negative? (string-copy text 1) text))) (value 0) (place #f) (digits 0))
          (cond ((null? chars) (and (<= 1 digits max-digits) (if negative? (- value) value)))
                ((and (char=? (car chars) #\.) (not place)) (loop (cdr chars) value 1 digits))
                ((digit? (car chars))
                 (let ((digit (- (char->integer (car chars)) 48)) (place (and place (/ place 10))))
                   (loop (cdr chars) (if place (+ value (* digit place)) (+ (* 10 value) digit)) place (+ digits 1))))
                (else #f)))))

    (define (number->label n) (number->string (if (integer? n) (exact n) (inexact n))))
    (define (nearest-hundredth n) (/ (round (* 100 (exact n))) 100))
    (define (almost? a b) (< (abs (- a b)) 1e-9))
    (define (huge? n) (>= (abs n) 1e15))
    ;; An answer to show or say. Doubles cannot count one by one past `huge?`.
    (define (answer->label n)
      (cond ((huge? n) "a very, very big number")
            ((almost? n (nearest-hundredth n)) (number->label (nearest-hundredth n)))
            (else (string-append "about " (number->label (nearest-hundredth n))))))

    ;;; Patterns

    ;; The pieces of `text` between spaces, and commas if `commas?`.
    (define (split text commas?)
      (let loop ((chars (string->list text)) (piece '()) (pieces '()))
        (let ((ended (if (null? piece) pieces (cons (list->string (reverse piece)) pieces))))
          (cond ((null? chars) (reverse ended))
                ((or (char=? (car chars) #\space) (and commas? (char=? (car chars) #\,))) (loop (cdr chars) '() ended))
                (else (loop (cdr chars) (cons (car chars) piece) pieces))))))

    ;; Three or more numbers with the same step between them, or #f.
    (define (play-detect-pattern text)
      (let ((numbers (map parse-number (split text #t))))
        (and (>= (length numbers) 3)
             (not (memv #f numbers))
             (let ((step (- (cadr numbers) (car numbers))))
               (let loop ((rest numbers))
                 (if (pair? (cdr rest))
                     (and (= step (- (cadr rest) (car rest))) (loop (cdr rest)))
                     (let ((last (car rest)))
                       `((kind . pattern) (numbers . ,numbers) (step . ,step)
                         (next . ,(map (lambda (n) (+ last (* n step))) '(1 2 3)))))))))))

    ;;; Math

    (define operator-words
      '(("plus" . +) ("add" . +) ("and" . +) ("minus" . -) ("take" . -) ("away" . -) ("subtract" . -)
        ("times" . *) ("x" . *) ("by" . *) ("multiply" . *) ("multiplied" . *)
        ("div" . /) ("divide" . /) ("divided" . /)))
    (define operator-chars '((#\+ . +) (#\- . -) (#\* . *) (#\/ . /)))

    (define (span chars in?) ; the characters from the start that are `in?`
      (if (and (pair? chars) (in? (car chars))) (cons (car chars) (span (cdr chars) in?)) '()))

    ;; Numbers, operators (symbols), and words (strings) up to any `=`, or #f if there is something else.
    (define (tokens text)
      (let loop ((chars (string->list text)) (before #\space) (found '()))
        (let ((ch (if (pair? chars) (car chars) #\=)))
          (define (number negative?)
            (let* ((digits (span (if negative? (cdr chars) chars) (lambda (ch) (or (digit? ch) (char=? ch #\.)))))
                   (n (parse-number (list->string digits))))
              (and n (loop (list-tail chars (+ (length digits) (if negative? 1 0))) #\0 (cons (if negative? (- n) n) found)))))
          (cond ((char=? ch #\=) (reverse found))
                ((char=? ch #\space) (loop (cdr chars) ch found))
                ((or (digit? ch) (char=? ch #\.)) (number #f))
                ;; A minus that touches its number, where a number should come next. In 5--3 it is a doubled key.
                ((and (char=? ch #\-) (or (null? found) (symbol? (car found))) (not (char=? before #\-))
                      (pair? (cdr chars)) (digit? (cadr chars)))
                 (number #t))
                ((and (char=? ch #\-) (null? found) (pair? (cdr chars)) (char=? (cadr chars) #\space))
                 (loop (cons ch (cddr chars)) before found)) ; at the start it is a sign even with a space after it
                ((assv ch operator-chars) => (lambda (entry) (loop (cdr chars) ch (cons (cdr entry) found))))
                ((letter? ch)
                 (let ((word (span chars letter?)))
                   (loop (list-tail chars (length word)) ch (cons (list->string word) found))))
                (else #f)))))

    (define (word->operator word vocab)
      (let ((entry (or (assoc word operator-words)
                       (and (not (known-word word vocab)) (closest word operator-words)))))
        (and entry (cdr entry))))

    (define (all-same? items)
      (or (null? items) (null? (cdr items)) (and (eq? (car items) (cadr items)) (all-same? (cdr items)))))

    ;; Reads `text` as a sum, or returns #f. Extra operators are dropped: the first of a run counts, and none of those
    ;; at either end. Words after a number say what is being counted: `noun` is the last such words, as typed.
    (define (play-normalize-math text vocab)
      (let loop ((rest (or (tokens (string-downcase text)) '())) (items '()) (nouns '()) (icons '()) (after-noun? #f))
        ;; `items` is newest first, and so is `icons`, with one for every number that has a noun.
        (define (next items after-noun?) (loop (cdr rest) items nouns icons after-noun?))
        (define (operator op)
          (if (or (null? items) (symbol? (car items))) (next items #f) (next (cons op items) #f)))
        (cond ((null? rest)
               (let ((items (reverse (if (and (pair? items) (symbol? (car items))) (cdr items) items))))
                 (and (pair? items)
                      (sum items (and (pair? icons) (all-same? icons) (car icons))
                           (and (pair? nouns) (all-same? icons) (join (reverse nouns) " "))))))
              ((number? (car rest))
               (and (or (null? items) (symbol? (car items))) (next (cons (car rest) items) #f)))
              ((symbol? (car rest)) (operator (car rest)))
              ((word->operator (car rest) vocab) => operator)
              ((and (pair? items) (number? (car items)))
               (let* ((entry (match-word (car rest) vocab)) (icon (and entry (cdr entry))))
                 (if after-noun?
                     (loop (cdr rest) items (cons (car rest) nouns) (if icon (cons icon (cdr icons)) icons) #t)
                     (loop (cdr rest) items (list (car rest)) (cons icon icons) #t))))
              (else #f))))

    (define (sum items icon noun)
      `((expr . ,(join (map (lambda (item) (if (symbol? item) (symbol->string item) (number->label item))) items) " "))
        (items . ,items) (icon . ,icon) (noun . ,noun)
        (grid . ,(and (= (length items) 3) (eq? (cadr items) '*)
                      (let ((rows (car items)) (columns (list-ref items 2)))
                        (and (integer? rows) (integer? columns) (> rows 0) (> columns 0) (cons rows columns)))))))

    ;; Summa's `expr-eval` reports an error with a message whose memory is already gone, so never let it fail:
    ;; no dividing by zero, and no text long enough to pass 1e308, the largest double.
    (define (answerable? text items)
      (and (<= (string-length text) 300)
           (let loop ((items items))
             (or (null? (cdr items))
                 (and (not (and (eq? (car items) '/) (zero? (cadr items)))) (loop (cdr items)))))))

    ;; #f for a sum with no answer, such as 1 / 0.
    (define (evaluate-math text vocab)
      (let* ((math (play-normalize-math text vocab))
             (expr (and math (field 'expr math)))
             (value (and expr (answerable? text (field 'items math)) (expr-valid? expr) (expr-eval expr))))
        (and value
             `((kind . math) (value . ,(if (and (not (huge? value)) (integer? value)) (exact value) value)) ,@math))))

    ;;; Reading a line

    (define (trim text) ; without spaces at the start, or at the end spaces and marks that end a sentence
      (let* ((skip (lambda (chars marks)
                     (let loop ((chars chars)) (if (and (pair? chars) (memv (car chars) marks)) (loop (cdr chars)) chars))))
             (chars (skip (string->list text) '(#\space))))
        (list->string (reverse (skip (reverse chars) '(#\space #\. #\, #\? #\! #\=))))))

    (define (play-evaluate-input text vocab)
      (let* ((line (string-downcase (trim text))) (word (and (not (string=? line "")) (match-word line vocab))))
        (cond ((string=? line "") '((kind . empty)))
              (word `((kind . ,(if (memq (cdr word) color-names) 'color 'word)) (word . ,(car word)) (picture . ,(cdr word))))
              ((play-detect-pattern line))
              ((evaluate-math line vocab))
              (else
               `((kind . sentence) (text . ,(trim text))
                 (pictures . ,(map cdr (keep pair? (map (lambda (word) (match-word (trim word) vocab)) (split line #t))))))))))

    (define (spoken-number n)
      (if (< n 0) (string-append "minus " (number->label (- n))) (number->label n)))
    (define (spoken-answer n)
      (let ((label (answer->label (abs n))))
        (if (and (< n 0) (not (huge? n))) (string-append "minus " label) label)))

    (define (play-spoken-text result)
      (case (field 'kind result)
        ((empty) "")
        ((word color) (field 'word result))
        ((pattern) (join (map spoken-number (append (field 'numbers result) (field 'next result))) ", "))
        ((math)
         (let* ((items (field 'items result))
                (sum (map (lambda (item)
                            (let ((op (assq item '((+ . "plus") (- . "minus") (* . "times") (/ . "divided by")))))
                              (if op (cdr op) (spoken-number item))))
                          items))
                (noun (field 'noun result)))
           (join (append sum
                         (if (pair? (cdr items)) (list "is" (spoken-answer (field 'value result))) '())
                         (if noun (list noun) '()))
                 " ")))
        (else (field 'text result))))

    ;;; The room

    ;; `recent` is newest first, without repeats in a row. While Up and Down look through it, `recalled` is an index into
    ;; it and `draft` is what was being typed before. After Enter the line is `done?`, so typing starts a new one.
    (define-record-type <play>
      (make-play input result vocab custom-count recent recalled draft done?)
      play?
      (input room-play-input set-input!)
      (result room-play-result set-result!)
      (vocab vocab set-vocab!)
      (custom-count custom-count set-custom-count!)
      (recent room-play-recent set-recent!)
      (recalled recalled set-recalled!)
      (draft draft set-draft!)
      (done? done? set-done!))

    (define (room-play-init) (make-play "" '((kind . empty)) play-vocabulary 0 '() #f "" #f))

    (define (show! play text)
      (let ((text (string-copy text 0 (min max-input (string-length text)))))
        (set-input! play text)
        (set-result! play (play-evaluate-input text (vocab play)))
        (set-done! play #f)))

    ;; Adds (word . picture) entries, whose words and pictures can be strings or symbols. Skips what it cannot read. A
    ;; word with no picture, or one we cannot draw, gets a heart. A newer word replaces the same older one.
    (define (room-play-merge-custom-words! play word-alist)
      (define (name value)
        (let ((text (cond ((string? value) value) ((symbol? value) (symbol->string value)) (else ""))))
          (string-downcase (trim (string-copy text 0 (min max-input (string-length text)))))))
      (let loop ((entries word-alist))
        (when (pair? entries)
          (let* ((entry (car entries))
                 (word (name (if (pair? entry) (car entry) entry)))
                 (picture (and (pair? entry) (if (pair? (cdr entry)) (cadr entry) (cdr entry))))
                 (known (assoc (name picture) play-vocabulary)))
            (unless (string=? word "")
              (let* ((old (vocab play))
                     (custom (take old (custom-count play)))
                     (others (keep (lambda (entry) (not (string=? (car entry) word))) custom)))
                (set-vocab! play (cons (cons word (if known (cdr known) 'heart)) (append others play-vocabulary)))
                (set-custom-count! play (+ 1 (length others))))))
          (loop (cdr entries))))
      (let ((was-done? (done? play)))
        (show! play (room-play-input play))
        (set-done! play was-done?)))

    (define (enter! play)
      (let ((text (trim (room-play-input play))) (old (room-play-recent play)))
        (unless (string=? text "")
          (qb/speak! (play-spoken-text (room-play-result play)))
          (unless (and (pair? old) (string=? (car old) text))
            (set-recent! play (take (cons text old) max-recent)))
          (set-recalled! play #f)
          (set-done! play #t))))

    ;; One step back in time is 1, and one step forward is -1.
    (define (recall! play step)
      (let* ((from (or (recalled play) -1))
             ;; A finished line is the newest one, so the first step back goes past it.
             (from (if (and (done? play) (= from -1)) 0 from))
             (to (max -1 (min (+ from step) (- (length (room-play-recent play)) 1)))))
        (unless (= to from)
          (when (not (recalled play)) (set-draft! play (if (done? play) "" (room-play-input play))))
          (set-recalled! play (and (>= to 0) to))
          (show! play (if (>= to 0) (list-ref (room-play-recent play) to) (draft play))))))

    ;; The key left of 1 belongs to the room switcher.
    (define (typed-characters text)
      (keep (lambda (ch) (and (char<=? #\space ch #\}) (not (char=? ch #\`)))) (string->list text)))

    ;; Visible recent pills in the bottom strip, as (index x y w h label text).
    (define (recent-pills play)
      (let ((top (- (km/height) strip-height))
            (first (max 0 (- (or (recalled play) 0) 2))))
        (let loop ((lines (list-tail (room-play-recent play) first)) (n first) (x 16) (pills '()))
          (if (null? lines)
              (reverse pills)
              (let* ((text (car lines))
                     (label (if (> (string-length text) 24) (string-append (string-copy text 0 22) "..") text))
                     (width (+ 32 (* 12 (string-length label)))))
                (if (< (+ x width) (- (km/width) 16))
                    (loop (cdr lines) (+ n 1) (+ x width 10)
                          (cons (list n x (+ top 6) width 28 label text) pills))
                    (reverse pills)))))))

    (define (pill-at pills mx my)
      (cond ((null? pills) #f)
            ((let* ((p (car pills))
                    (x (list-ref p 1))
                    (y (list-ref p 2))
                    (w (list-ref p 3))
                    (h (list-ref p 4)))
               (and (<= x mx) (< mx (+ x w)) (<= y my) (< my (+ y h))))
             (car pills))
            (else (pill-at (cdr pills) mx my))))

    (define (select-recent! play index text)
      (unless (recalled play)
        (set-draft! play (if (done? play) "" (room-play-input play))))
      (show! play text)
      (set-recalled! play index)
      (set-done! play #t)
      (qb/speak! (play-spoken-text (room-play-result play))))

    ;; `sticky` must already be updated for this frame. Tests can pass the key codes pressed this frame, the key codes
    ;; that are down, the modifier bits, the typed text, and optionally the mouse as (mx my left-pressed?).
    (define (room-play-update! play dt sticky . input)
      (let* ((test? (pair? input))
             (pressed? (if test? (lambda (code) (memv code (car input))) km/key-pressed?))
             (mods (if test? (list-ref input 2) (km/mods)))
             (text (if test? (list-ref input 3) (qb/text-input)))
             (mouse (cond ((not test?) (list (km/mouse-x) (km/mouse-y) (km/mouse-pressed? 0)))
                          ((>= (length input) 5) (list-ref input 4))
                          (else #f))))
        (when (<= mods mod-shift) ; no Ctrl, Alt, or Gui
          (when (pressed? key-up) (recall! play 1))
          (when (pressed? key-down) (recall! play -1))
          (let ((line (room-play-input play)))
            (when (and (pressed? key-backspace) (> (string-length line) 0))
              (show! play (string-copy line 0 (- (string-length line) 1)))))
          (let ((typed (list->string (map (lambda (ch) (sticky-input-apply-shift sticky ch)) (typed-characters text)))))
            (unless (string=? typed "")
              (show! play (if (done? play) typed (string-append (room-play-input play) typed)))))
          (when (pressed? key-enter) (enter! play))
          (when (and mouse (list-ref mouse 2))
            (let ((pill (pill-at (recent-pills play) (car mouse) (cadr mouse))))
              (when pill (select-recent! play (car pill) (list-ref pill 6))))))))

    (define (room-play-state-summary play)
      (let* ((result (room-play-result play)) (value (field 'value result)))
        (string-append "input=\"" (room-play-input play) "\""
                       " kind=" (symbol->string (field 'kind result))
                       " word=" (or (field 'word result) "-")
                       " value=" (if value (answer->label value) "-")
                       " custom=" (number->string (custom-count play))
                       " recent=" (number->string (length (room-play-recent play))))))

    ;;; Drawing

    (define (color name) (let ((entry (assq name colors))) (if entry (cdr entry) (qb-palette-color name))))

    (define (draw-picture name x y size)
      (let ((s (/ size 100.0)))
        (define (px n) (+ x (* s n)))
        (define (py n) (+ y (* s n)))
        (for-each
         (lambda (shape)
           (let ((n (lambda (i) (list-ref shape i))))
             (case (car shape)
               ((circle) (apply km/circle (px (n 1)) (py (n 2)) (* s (n 3)) (color (n 4))))
               ((rect) (apply km/rect (px (n 1)) (py (n 2)) (* s (n 3)) (* s (n 4)) (color (n 5))))
               ((line) (apply km/line (px (n 1)) (py (n 2)) (px (n 3)) (py (n 4)) (max 1 (* s (n 5))) (color (n 6))))
               (else (apply km/triangle (px (n 1)) (py (n 2)) (px (n 3)) (py (n 4)) (px (n 5)) (py (n 6)) (color (n 7)))))))
         (field name drawings))))

    ;; Centered on x and y, and shrunk if it is wider than `width`.
    (define (text-scale text scale width) (min scale (/ width (max 1 (- (* 6 (string-length text)) 1)))))
    (define (draw-text text x y scale width name)
      (let ((scale (text-scale text scale width)))
        (apply km/text text (- x (* scale (/ (- (* 6 (string-length text)) 1) 2))) (- y (* 7/2 scale)) scale (color name))))

    (define box-top 72)
    (define box-height 92)

    (define (draw-input play)
      (let* ((width (min 960 (- (km/width) 80)))
             (left (/ (- (km/width) width) 2))
             (middle (/ (km/width) 2))
             (y (+ box-top (/ box-height 2)))
             (text (room-play-input play))
             (scale (text-scale text 6 (- width 80)))
             (end (+ middle (* scale 3 (string-length text)))))
        (apply km/rect left box-top width box-height (color 'white))
        (apply km/rect-lines left box-top width box-height 2 (color 'panel-border))
        (draw-text text middle y 6 (- width 80) (if (done? play) 'muted-ink 'ink))
        (apply km/rect (+ end 2) (- y 22) 3 44 (color 'accent-teal))))

    (define (draw-caption text y) (draw-text text (/ (km/width) 2) y 4 (- (km/width) 80) 'muted-ink))

    ;; `count` things in rows of `columns`, each in its own square.
    (define (draw-things icon count columns x y width height)
      (let* ((rows (quotient (+ count columns -1) columns))
             (cell (min 110 (/ width columns) (/ height rows)))
             (left (- x (* cell (/ (- columns 1) 2))))
             (top (- y (* cell (/ (- rows 1) 2)))))
        (let loop ((n 0))
          (when (< n count)
            (let ((cx (+ left (* cell (remainder n columns)))) (cy (+ top (* cell (quotient n columns)))))
              (if icon
                  (draw-picture icon cx cy (* 0.85 cell))
                  (apply km/circle cx cy (* 0.36 cell) (color 'accent-sage))))
            (loop (+ n 1))))))

    ;; Three wires of ten beads for hundreds, tens, and ones. The beads that count are pushed to the left.
    (define (draw-abacus n x y width height)
      (let* ((width (min 760 width))
             (height (min 330 height))
             (gap (/ height 3))
             (r (min 22 (* 0.4 gap)))
             (left (- x (/ width 2)))
             (top (- y (/ height 2)))
             (frame 14))
        (for-each
         (lambda (row unit name bead)
           (let ((digit (remainder (quotient n unit) 10)) (cy (+ top (* gap (+ row 1/2)))))
             (apply km/line left cy (+ left width) cy 4 (color 'gray))
             (draw-text name (- left 90) cy 2 130 'muted-ink)
             (draw-text (number->string digit) (+ left width 50) cy 5 60 'ink)
             (let loop ((i 0))
               (when (< i 10)
                 (let ((cx (if (< i digit)
                               (+ left frame r 8 (* i 2 r))
                               (- (+ left width) frame r 8 (* (- 9 i) 2 r)))))
                   (apply km/circle cx cy (- r 1) (color (if (< i digit) bead 'cream)))
                   (apply km/circle-lines cx cy (- r 1) 2 (color (if (< i digit) 'brown 'tan))))
                 (loop (+ i 1))))))
         '(0 1 2) '(100 10 1) '("hundreds" "tens" "ones") '(red yellow blue))
        (apply km/rect left top frame height (color 'brown))
        (apply km/rect (- (+ left width) frame) top frame height (color 'brown))
        (apply km/rect left (- top frame) width frame (color 'brown))
        (apply km/rect left (+ top height) width frame (color 'brown))))

    ;; The last few numbers and the next three, with a jump from each to the one after it.
    (define (draw-pattern result x y width)
      (let* ((numbers (field 'numbers result))
             (step (field 'step result))
             (shown (list-tail numbers (max 0 (- (length numbers) 7))))
             (all (append shown (field 'next result)))
             (gap (min 130 (/ width (length all))))
             (size (* 0.8 gap))
             (label (string-append (if (< step 0) "" "+") (number->label step)))
             (left (- x (* gap (/ (- (length all) 1) 2)))))
        (define (jump from)
          (let loop ((degrees 180) (px from) (py (- y (/ size 2) 8)))
            (when (< degrees 360)
              (let* ((degrees (+ degrees 15))
                     (nx (+ from (* gap 1/2 (+ 1 (cos (* radians degrees))))))
                     (ny (+ (- y (/ size 2) 8) (* 0.45 gap (sin (* radians degrees))))))
                (apply km/line px py nx ny 3 (color 'accent-ochre))
                (loop degrees nx ny))))
          (draw-text label (+ from (/ gap 2)) (- y (/ size 2) (* 0.45 gap) 26) 3 (* 0.9 gap) 'muted-ink))
        (let loop ((rest all) (n 0))
          (when (pair? rest)
            (let ((cx (+ left (* n gap))) (new? (>= n (length shown))))
              (apply km/rect (- cx (/ size 2)) (- y (/ size 2)) size size (color (if new? 'accent-sage 'panel-bg)))
              (draw-text (number->label (car rest)) cx y 5 (* 0.85 size) (if new? 'white 'ink))
              (when (pair? (cdr rest)) (jump cx)))
            (loop (cdr rest) (+ n 1))))))

    (define (draw-math result x y width height caption-y)
      (let* ((value (field 'value result))
             (items (field 'items result))
             (icon (field 'icon result))
             (answer (answer->label value))
             (equation (if (null? (cdr items))
                           answer
                           (string-append (join (map (lambda (item)
                                                       (cond ((eq? item '*) "x")
                                                             ((symbol? item) (symbol->string item))
                                                             (else (number->label item))))
                                                     items)
                                                " ")
                                          (if (string=? answer (number->label value)) " = " " is ")
                                          answer)))
             (equation (if (field 'noun result) (string-append equation " " (field 'noun result)) equation))
             (whole? (integer? value)))
        (cond ((and whole? (= value 0))
               (apply km/circle-lines x y 60 4 (color 'panel-border))
               (draw-caption equation caption-y))
              ((and whole? (<= 1 value 24))
               (draw-things icon value (cond ((field 'grid result) => cdr) (else (min 5 value))) x y width height)
               (draw-caption equation caption-y))
              ((and whole? (<= 25 value 999))
               (draw-abacus value x y (- width 280) (- height 40))
               (draw-caption equation caption-y))
              (else (draw-text equation x y 9 width 'ink)))))

    (define (draw-result play)
      (let* ((result (room-play-result play))
             (x (/ (km/width) 2))
             (width (- (km/width) 80))
             (top (+ box-top box-height 24))
             (caption-y (- (km/height) strip-height 44))
             (height (- caption-y 36 top))
             (y (+ top (/ height 2))))
        (case (field 'kind result)
          ((empty)
           (draw-things 'star 1 1 x (- y 60) 110 110)
           (draw-text "Type a word, a sum, or a number pattern" x (+ y 30) 4 width 'muted-ink)
           (draw-text "dino     2 + 3     2 x 3 stars     2 4 6 8" x (+ y 80) 3 width 'muted-ink))
          ((word color)
           (draw-picture (field 'picture result) x y (min 420 height))
           (draw-caption (field 'word result) caption-y))
          ((math) (draw-math result x y width height caption-y))
          ((pattern)
           (draw-pattern result x y width)
           (draw-caption (string-append "next: " (join (map number->label (field 'next result)) ", ")) caption-y))
          (else
           (let ((pictures (take (field 'pictures result) 5)))
             (when (pair? pictures)
               (let ((cell (min 300 height (/ width (length pictures)))))
                 (let loop ((rest pictures) (cx (- x (* cell (/ (- (length pictures) 1) 2)))))
                   (when (pair? rest)
                     (draw-picture (car rest) cx y (* 0.85 cell))
                     (loop (cdr rest) (+ cx cell))))))
             (draw-caption "Press Enter to hear it" caption-y))))))

    ;; Recent lines, newest first, from a little before the recalled one.
    (define (draw-strip play)
      (let ((top (- (km/height) strip-height)))
        (apply km/rect 0 top (km/width) strip-height (color 'panel-bg))
        (apply km/rect 0 top (km/width) 1 (color 'panel-border))
        (for-each (lambda (pill)
                    (let ((now? (eqv? (car pill) (recalled play))))
                      (qb-draw-pill (list-ref pill 1) (list-ref pill 2) (list-ref pill 3) (list-ref pill 4)
                                    (list-ref pill 5) (color (if now? 'accent-teal 'canvas-bg))
                                    (color (if now? 'white 'ink)))))
                  (recent-pills play))))

    (define (room-play-draw play)
      (apply km/clear (color 'canvas-bg))
      (draw-result play)
      (draw-input play)
      (draw-strip play)
      (qb-draw-room-header "Play" "Explore" "Enter: say it  Up/Down: again  Esc: rooms"))))
