;;; (quietbook room-play) — type a word, a sum, or a number pattern, spelled any old way, and see it drawn.
;;; Reading a line gives an alist, always with a `kind`. A picture is a symbol, one of the names in `drawings`.
;;;   ((kind . empty))
;;;   ((kind . word) (word . "dino") (picture . dino)), or kind `color` for a paint splash
;;;   ((kind . math) (value . 6) (expr . "2 * 3") (icon . star) (grid . (2 . 3)) (noun . "stars") (items 2 * 3))
;;;   ((kind . math) (value . 5) (expr . "2 + 3") (things (2 dog "dogs") (3 cat "cats")) (items 2 + 3)), for different things
;;;   ((kind . pattern) (numbers 2 4 6 8) (step . 2) (next 10 12 14))
;;;   ((kind . sentence) (text . "the dog") (pictures dog) (close)), or with no pictures, up to three (word . picture) in `close`
(define-library (quietbook room-play)
  (export room-play-init room-play-update! room-play-draw room-play-state-summary room-play-tips room-play-merge-custom-words!
          room-play-input room-play-result room-play-recent
          play-pictures play-evaluate-input play-detect-pattern play-normalize-math play-spoken-text play-caption)
  (import (scheme base) (scheme char) (scheme inexact) (summa color) (summa expr) (summa fuzzy)
          (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input) (quietbook play-words))
  (begin
    (define strip-height 40)
    (define box-top 72)
    (define box-height 92)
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

    (define play-pictures (map car drawings))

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

    (define (two-words? text) (and (memv #\space (string->list text)) #t))

    ;; How far `typed` is from `word`, or #f if that is too far to be a slip.
    (define (slip typed word)
      (let ((n (string-length typed)) (m (string-length word)))
        (and (> n 2) (> m 2)
             (<= (abs (- n m)) 2)
             (or (not (= n m)) (same-length-slip? typed word))
             (let ((distance (fuzzy-damerau typed word)))
               (and (<= distance (if (< (min n m) 6) 1 2))
                    (eq? (two-words? typed) (two-words? word)) ; red fish is not reddish
                    distance)))))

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

    (define (plural word)
      (define (ends? . endings)
        (and (pair? endings) (or (without-ending word (car endings)) (apply ends? (cdr endings)))))
      (cond ((assoc word play-odd-plurals) => cdr)
            ((ends? "fish") word)
            ((ends? "ss" "us" "x" "z" "ch" "sh") (string-append word "es"))
            ((ends? "s") word) ; most likely a plural already, such as a family's "cheerios"
            ((and (ends? "y") (not (ends? "ay" "ey" "oy" "uy"))) (string-append (without-ending word "y") "ies"))
            (else (string-append word "s"))))

    (define number-words
      (let loop ((words '("zero" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten" "eleven" "twelve"
                          "thirteen" "fourteen" "fifteen" "sixteen" "seventeen" "eighteen" "nineteen" "twenty"))
                 (n 0))
        (if (null? words) '(("a" . 1) ("an" . 1)) (cons (cons (car words) n) (loop (cdr words) (+ n 1))))))

    ;; These take a lowercase word and return its (word . picture) entry, or #f. The picture is #f for a word that is
    ;; known to have none. Of equally close words the first wins, so family words and pictures come before those.
    (define (known-word typed vocab)
      (define (known word) (and word (assoc word vocab)))
      (or (known typed)
          (known (without-ending typed "s"))
          (known (without-ending typed "es"))
          (let ((stem (without-ending typed "ies"))) (and stem (known (string-append stem "y"))))
          (let ((odd (keep (lambda (entry) (string=? (cdr entry) typed)) play-odd-plurals)))
            (and (pair? odd) (known (caar odd))))))
    (define (match-word typed vocab)
      (let ((one (without-ending typed "s")))
        (or (known-word typed vocab)
            (and (not (assoc typed number-words)) ; three is not a tree
                 (or (closest typed vocab) (and one (closest one vocab)))))))
    (define (match-picture typed vocab) (let ((entry (match-word typed vocab))) (and entry (cdr entry) entry)))

    ;; The longest name of up to three words at the start of `backward`, which has its last word first, as
    ;; (entry . how many words), or #f. So a hot dog is not a dog, and a kitty cat is one cat.
    (define (last-name backward vocab)
      (let loop ((n (min 3 (length backward))))
        (and (> n 0)
             ;; Names of three words are rare, and a forgiving match looks at every word we know.
             (let ((entry ((if (= n 3) known-word match-word) (join (reverse (take backward n)) " ") vocab)))
               (if entry (cons entry n) (loop (- n 1)))))))

    ;; The pictures of the names in `words`, in order.
    (define (pictures-in words vocab)
      (let loop ((backward (reverse words)) (pictures '()))
        (if (null? backward)
            pictures
            (let* ((name (last-name backward vocab)) (picture (and name (cdar name))))
              (loop (list-tail backward (if name (cdr name) 1)) (if picture (cons picture pictures) pictures))))))

    ;; Up to three words with different pictures to offer for `typed`, closest first. This reaches further than `slip`,
    ;; since these are only offered.
    (define (close-words typed vocab)
      (let* ((n (string-length typed))
             (reach (min 3 (quotient n 2)))
             (near (apply append
                          (map (lambda (entry)
                                 (if (and (cdr entry) (<= (abs (- n (string-length (car entry)))) reach))
                                     (let ((distance (fuzzy-damerau typed (car entry))))
                                       (if (<= distance reach) (list (cons distance entry)) '()))
                                     '()))
                               vocab))))
        (let loop ((distance 0) (rest near) (found '()))
          (cond ((or (= (length found) 3) (> distance reach)) (reverse found))
                ((null? rest) (loop (+ distance 1) near found))
                ((and (= (caar rest) distance) (not (memq (cdr (cdar rest)) (map cdr found))))
                 (loop distance (cdr rest) (cons (cdar rest) found)))
                (else (loop distance (cdr rest) found))))))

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

    (define (word->number word) (let ((entry (assoc word number-words))) (and entry (cdr entry))))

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
      (let ((numbers (map (lambda (piece) (or (word->number piece) (parse-number piece)))
                          (split (string-downcase text) #t))))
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

    ;; A noun is (picture one many), with how to write one of it and many. One with no picture has #f, and is written as
    ;; typed if it is not known. Of several known words the last is the thing, and the others stay around it: 3 red fish.
    (define (read-noun words vocab)
      (let ((whole (match-word (join words " ") vocab)))
        (if whole
            (list (cdr whole) (car whole) (plural (car whole)))
            (let loop ((after '()) (before (reverse words)))
              (if (null? before)
                  (list #f (join words " ") (join words " "))
                  (let* ((name (last-name before vocab)) (entry (and name (car name))) (n (if name (cdr name) 1)))
                    (if (and entry (cdr entry))
                        (let ((phrase (lambda (word)
                                        (join (append (reverse (list-tail before n)) (list word) after) " "))))
                          (list (cdr entry) (phrase (car entry)) (phrase (plural (car entry)))))
                        (loop (append (reverse (take before n)) after) (list-tail before n)))))))))
    (define (noun-text noun count) (if (= (abs count) 1) (cadr noun) (list-ref noun 2)))

    (define (same-nouns? nouns)
      (or (null? nouns) (null? (cdr nouns))
          (let ((a (car nouns)) (b (cadr nouns)))
            (and (eq? (car a) (car b)) (or (not (car a)) (string=? (cadr a) (cadr b))) (same-nouns? (cdr nouns))))))

    ;; Operators (symbols) and operands, each (number . noun) with #f for a missing one, or #f if `text` is not a sum.
    ;; Extra operators are dropped: the first of a run counts, and none of those at either end.
    (define (read-operands text vocab)
      (define (plain? token) (and (string? token) (not (word->number token)) (not (word->operator token vocab))))
      (let loop ((rest (or (tokens (string-downcase text)) '())) (items '())) ; newest first
        (let* ((token (and (pair? rest) (car rest)))
               (number (if (string? token) (word->number token) (and (number? token) token)))
               (operator (cond ((symbol? token) token) ((and token (not number)) (word->operator token vocab)) (else #f)))
               (start? (or (null? items) (symbol? (car items)))))
          (cond ((null? rest) (reverse (if (and start? (pair? items)) (cdr items) items)))
                (operator (loop (cdr rest) (if start? items (cons operator items))))
                ((not start?) #f)
                (else
                 (let* ((after (if number (cdr rest) rest))
                        (words (span after plain?))
                        (noun (and (pair? words) (read-noun words vocab))))
                   (and (cond ((not number) (match-picture (join words " ") vocab))
                              ;; "a big dog" is one dog, but "a cat in the hat" is a sentence.
                              ((and noun (member token '("a" "an")))
                               (or (match-picture (join words " ") vocab)
                                   (let ((name (last-name (reverse words) vocab))) (and name (cdar name)))))
                              (else #t))
                        (loop (list-tail after (length words)) (cons (cons number noun) items)))))))))

    (define (nouns-in items) (keep values (map cdr (keep pair? items))))
    (define (bare? item) (and (pair? item) (not (car item)))) ; a noun without a number

    ;; Splits `items` after its first term, the part up to a + or -, and returns (term . rest).
    (define (split-term items)
      (let ((term (span items (lambda (item) (not (memq item '(+ -))))))) (cons term (list-tail items (length term)))))

    ;; Gives every bare noun its number: `3 * dog` is 3 dogs, and a dog on its own is 1. #f if that makes no sense,
    ;; as in `dog * cat` and `dog / 2`.
    (define (count-bare items)
      (let* ((split (split-term items)) (term (car split)) (rest (cdr split))
             (counted (cond ((null? (keep bare? term)) term)
                            ((or (memq '/ term) (pair? (cdr (nouns-in term)))) #f)
                            ((null? (cdr term)) (list (cons 1 (cdar term))))
                            ;; Only * is left, so the noun can go to the first number.
                            (else (let ((numbers (map car (keep (lambda (item) (and (pair? item) (car item))) term))))
                                    (cons (cons (car numbers) (car (nouns-in term)))
                                          (apply append (map (lambda (n) (list '* (cons n #f))) (cdr numbers))))))))
             (others (if (null? rest) '() (let ((more (count-bare (cdr rest)))) (and more (cons (car rest) more))))))
        (and counted others (append counted others))))

    ;; The (count . noun) of every term, or #f unless `items` adds up whole numbers of known things.
    (define (count-things items)
      (let* ((split (split-term items)) (term (car split)) (rest (cdr split))
             (nouns (nouns-in term)) (count (apply * (map car (keep pair? term)))))
        (and (= (length nouns) 1) (caar nouns) (not (memq '/ term)) (integer? count) (>= count 0)
             (if (null? rest)
                 (list (cons count (car nouns)))
                 (and (eq? (car rest) '+)
                      (let ((more (count-things (cdr rest)))) (and more (cons (cons count (car nouns)) more))))))))

    ;; Reads `text` as a sum, or returns #f. `noun` is (picture one many) for what is counted, if that is one thing, and
    ;; `things` is a list of (count picture name) if there are different ones.
    (define (play-normalize-math text vocab)
      (let* ((typed (read-operands text vocab))
             (items (and (pair? typed)
                         (not (and (null? (cdr typed)) (bare? (car typed)))) ; only a word
                         (count-bare typed)))
             (nouns (if items (nouns-in items) '()))
             (same? (same-nouns? nouns))
             (things (and items (not same?) (count-things items))))
        (and items
             (or same? things (null? (keep bare? typed)))
             (sum (map (lambda (item) (if (pair? item) (car item) item)) items)
                  (and same? (pair? nouns) (car (reverse nouns)))
                  (and things (map (lambda (thing) (list (car thing) (cadr thing) (noun-text (cdr thing) (car thing))))
                                   things))))))

    (define (sum items noun things)
      `((expr . ,(join (map (lambda (item) (if (symbol? item) (symbol->string item) (number->label item))) items) " "))
        (items . ,items) (icon . ,(and noun (car noun))) (noun . ,noun) (things . ,things)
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
             (value (and expr (answerable? text (field 'items math)) (expr-valid? expr) (expr-eval expr)))
             (noun (and value (field 'noun math))))
        (and value
             `((kind . math) (value . ,(if (and (not (huge? value)) (integer? value)) (exact value) value))
               (noun . ,(and noun (string-append (if (huge? value) "of " "") (noun-text noun value))))
               ,@(keep (lambda (entry) (not (eq? (car entry) 'noun))) math)))))

    ;;; Reading a line

    (define (trim text) ; without spaces at the start, or at the end spaces and marks that end a sentence
      (let* ((skip (lambda (chars marks)
                     (let loop ((chars chars)) (if (and (pair? chars) (memv (car chars) marks)) (loop (cdr chars)) chars))))
             (chars (skip (string->list text) '(#\space))))
        (list->string (reverse (skip (reverse chars) '(#\space #\. #\, #\? #\! #\=))))))

    (define (play-evaluate-input text vocab)
      (let* ((line (string-downcase (trim text))) (word (known-word line vocab)))
        (define (show word entry)
          `((kind . ,(if (memq (cdr entry) color-names) 'color 'word)) (word . ,word) (picture . ,(cdr entry))))
        (cond ((string=? line "") '((kind . empty)))
              ((and word (cdr word)) (show line word)) ; as typed: stars, not star
              ((play-detect-pattern line))
              ((evaluate-math line vocab)) ; before the forgiving match, which would take "3 stars" for "star"
              ((match-picture line vocab) => (lambda (entry) (show (car entry) entry)))
              (else
               (let ((pictures (pictures-in (map trim (split line #t)) vocab)))
                 `((kind . sentence) (text . ,(trim text)) (pictures . ,pictures)
                   (close . ,(if (null? pictures) (close-words line vocab) '()))))))))

    (define (spoken-number n)
      (if (< n 0) (string-append "minus " (number->label (- n))) (number->label n)))
    (define (spoken-answer n)
      (let ((label (answer->label (abs n))))
        (if (and (< n 0) (not (huge? n))) (string-append "minus " label) label)))

    ;; "2 dogs, 1 cat and 3 birds, 6 in all"
    (define (things-text result)
      (let ((names (reverse (map (lambda (thing) (string-append (number->label (car thing)) " " (list-ref thing 2)))
                                 (field 'things result)))))
        (string-append (join (reverse (cdr names)) ", ") " and " (car names)
                       ", " (answer->label (field 'value result)) " in all")))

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
           (if (field 'things result)
               (things-text result)
               (join (append sum
                             (if (pair? (cdr items)) (list "is" (spoken-answer (field 'value result))) '())
                             (if noun (list noun) '()))
                     " "))))
        (else (field 'text result))))

    ;; What is written under a sum.
    (define (play-caption result)
      (let* ((value (field 'value result))
             (items (field 'items result))
             (noun (field 'noun result))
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
                                          answer))))
        (cond ((field 'things result) (things-text result))
              (noun (string-append equation " " noun))
              (else equation))))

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
                (set-vocab! play (cons (cons word (or (and known (cdr known)) 'heart)) (append others play-vocabulary)))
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

    ;; Where the answer goes, as (middle-x middle-y width height), between the typing box and the caption.
    (define (caption-y) (- (km/height) strip-height 44))
    (define (result-area)
      (let* ((top (+ box-top box-height 24)) (height (- (caption-y) 36 top)))
        (list (/ (km/width) 2) (+ top (/ height 2)) (- (km/width) 80) height)))

    ;; The close words to click under an unknown one, as (left top size word picture).
    (define (close-cards play)
      (let* ((words (or (field 'close (room-play-result play)) '()))
             (area (result-area))
             (space (- (list-ref area 3) 130)) ; below the big word
             (size (max 1 (min 260 space (/ (list-ref area 2) 3))))
             (top (+ (- (cadr area) (/ (list-ref area 3) 2)) 130 (/ (- space size) 2))))
        (let loop ((words words) (left (- (car area) (/ (- (* (+ size 24) (length words)) 24) 2))) (cards '()))
          (if (null? words)
              (reverse cards)
              (loop (cdr words) (+ left size 24)
                    (cons (list left top size (caar words) (cdar words)) cards))))))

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
              (when pill (select-recent! play (car pill) (list-ref pill 6))))
            (let ((cards (keep (lambda (card)
                                 (let ((right (- (car mouse) (car card))) (down (- (cadr mouse) (cadr card))))
                                   (and (<= 0 right) (< right (list-ref card 2)) (<= 0 down) (< down (list-ref card 2)))))
                               (close-cards play))))
              (when (pair? cards)
                (show! play (list-ref (car cards) 3))
                (enter! play)))))))

    (define (room-play-tips play) '()) ; none yet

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

    ;; One thing for each of `icons`, or a dot for #f, in rows of `columns`, each in its own square.
    (define (draw-things icons columns x y width height)
      (let* ((count (length icons))
             (rows (quotient (+ count columns -1) columns))
             (cell (min 110 (/ width columns) (/ height rows)))
             (left (- x (* cell (/ (- columns 1) 2))))
             (top (- y (* cell (/ (- rows 1) 2)))))
        (let loop ((icons icons) (n 0))
          (when (pair? icons)
            (let ((icon (car icons)) (cx (+ left (* cell (remainder n columns)))) (cy (+ top (* cell (quotient n columns)))))
              (if icon
                  (draw-picture icon cx cy (* 0.85 cell))
                  (apply km/circle cx cy (* 0.36 cell) (color 'accent-sage))))
            (loop (cdr icons) (+ n 1))))))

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
             (things (or (field 'things result) (list (list value (field 'icon result)))))
             (equation (play-caption result))
             (whole? (integer? value)))
        (cond ((and whole? (= value 0))
               (apply km/circle-lines x y 60 4 (color 'panel-border))
               (draw-caption equation caption-y))
              ((and whole? (<= 1 value 24))
               (draw-things (apply append (map (lambda (thing) (make-list (car thing) (cadr thing))) things))
                            (cond ((field 'grid result) => cdr) (else (min 5 value)))
                            x y width height)
               (draw-caption equation caption-y))
              ((and whole? (<= 25 value 999))
               (draw-abacus value x y (- width 280) (- height 40))
               (draw-caption equation caption-y))
              (else (draw-text equation x y 9 width 'ink)))))

    (define (draw-result play)
      (let* ((result (room-play-result play))
             (area (result-area))
             (x (car area))
             (y (cadr area))
             (width (list-ref area 2))
             (height (list-ref area 3))
             (caption-y (caption-y)))
        (case (field 'kind result)
          ((empty)
           (draw-things '(star) 1 x (- y 60) 110 110)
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
           (let ((pictures (take (field 'pictures result) 5)) (cards (close-cards play)))
             (if (null? pictures)
                 (draw-text (field 'text result) x (if (null? cards) y (+ (- y (/ height 2)) 56)) 14 width 'ink)
               (let ((cell (min 300 height (/ width (length pictures)))))
                 (let loop ((rest pictures) (cx (- x (* cell (/ (- (length pictures) 1) 2)))))
                   (when (pair? rest)
                     (draw-picture (car rest) cx y (* 0.85 cell))
                     (loop (cdr rest) (+ cx cell))))))
             (for-each
              (lambda (card)
                (let* ((left (car card)) (top (cadr card)) (size (list-ref card 2)) (middle (+ left (/ size 2))))
                  (apply km/rect left top size size (color 'paper))
                  (apply km/rect-lines left top size size 2 (color 'panel-border))
                  (draw-picture (list-ref card 4) middle (+ top (* 0.43 size)) (* 0.7 size))
                  (draw-text (list-ref card 3) middle (+ top (* 0.9 size)) 3 (* 0.9 size) 'ink)))
              cards)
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
