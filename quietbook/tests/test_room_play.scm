;;; Tests for (quietbook room-play).
(import (scheme base)
        (scheme write)
        (quietbook host)
        (quietbook input)
        (quietbook room-play))

(define (check name got want)
  (unless (equal? got want)
    (let ((out (open-output-string)))
      (write got out)
      (display ", not " out)
      (write want out)
      (error (string-append name ": got " (get-output-string out))))))

(define (look text) (play-evaluate-input text play-vocabulary))
(define (field name result) (let ((entry (and result (assq name result)))) (and entry (cdr entry))))
(define (fields names text) (let ((result (look text))) (map (lambda (name) (field name result)) names)))
(define (kind text) (field 'kind (look text)))
(define (word text) (field 'word (look text)))
(define (value text) (field 'value (look text)))
(define (expr text) (field 'expr (play-normalize-math text play-vocabulary)))
(define (spoken text) (play-spoken-text (look text)))

;;; Words

(for-each (lambda (typed want) (check typed (word typed) want))
          '("dino" "dno" "rcket" "snu" "flwer" "DOG" " cat! " "stars" "fishes" "hause" "musik" "yelow" "purpel" "flowr")
          '("dino" "dino" "rocket" "sun" "flower" "dog" "cat" "star" "fish" "house" "music" "yellow" "purple" "flower"))
;; Real words that are one letter from a picture are not typos.
(for-each (lambda (typed) (check typed (kind typed) 'sentence))
          '("car" "hat" "bed" "horse" "mouse" "goat" "sink" "pocket" "no" "zzzz" "-" "?!x" "a.b"))
(check "color" (fields '(kind word picture) "blu") '(color "blue" blue))
(check "nothing" (list (kind "") (kind "   ") (kind "?")) '(empty empty empty))
(check "sentence" (fields '(kind pictures) "the dog and a caat") '(sentence (dog cat)))
(check "vocabulary has 18 words and 8 colors"
       (let loop ((words '("sun" "moon" "star" "cat" "dog" "dino" "rocket" "tree" "flower" "house" "boat" "rainbow"
                           "heart" "music" "cloud" "fish" "bird" "apple"
                           "red" "blue" "green" "yellow" "purple" "teal" "orange" "pink")))
         (or (null? words) (and (equal? (word (car words)) (car words)) (loop (cdr words)))))
       #t)

;;; Math

(for-each (lambda (typed want) (check typed (value typed) want))
          '("2 plsu 3" "2 + + 3" "3 times 4" "2 x 3 stars" "7 minsu 2" "3 tiems 4" "8 divided by 2" "9 take away 4"
            "2x3" "2+3=" "2 + 3 = ?" "2 + 3 = 6" "2 +" "5" "2 + -3" "5 - -3" "5--3" "-5 + 8" "- 5 + 8" "2 + 3 * 4"
            "10 / 4" "0.5 + 0.5" ".5 + 1" "007 + 1" "2 cats and 3 dogs")
          '(5 5 12 6 5 12 4 5 6 5 5 5 2 5 -1 8 2 3 3 14 2.5 1 1.5 8 5))
(check "normal forms" (map expr '("2 + + 3" "2 +" "2 x 3 stars" "+ 2" "2 plsu 3" "10 / 4"))
       '("2 + 3" "2" "2 * 3" "2" "2 + 3" "10 / 4"))
(check "stars" (fields '(kind value icon grid) "2 x 3 stars") '(math 6 star (2 . 3)))
(check "typo in the noun" (fields '(value icon) "3 strs") '(3 star))
(check "last noun wins" (fields '(value icon) "3 red fish") '(3 fish))
(check "unknown noun" (fields '(value icon) "2 + 2 ducks") '(4 #f))
(check "mixed nouns" (fields '(value icon) "2 cats + 3 dogs") '(5 #f))
(check "same nouns" (fields '(value icon) "2 cats + 3 cats") '(5 cat))
(check "no grid for a sum" (field 'grid (look "2 + 3")) #f)
(check "divide by zero" (map kind '("10 / 0" "1 / 0.0" "1 / -0" "0 / 0" "2 + 1 / 0 + 3" "0 / 5"))
       '(sentence sentence sentence sentence sentence math))
(check "too big for a double"
       (kind (let loop ((n 30) (text "1")) (if (= n 0) text (loop (- n 1) (string-append text " * 999999999999999")))))
       'sentence)
(check "not math" (map kind '("i have 2 dogs" "2 3" "1.2.3 + 1" "(2 + 3" "2 ^ 3" "+" "plus" "1,000 + 1" "2 dogs 3"))
       '(sentence sentence sentence sentence sentence sentence sentence sentence sentence))
(check "big" (kind "999999999999999 * 999999999999999") 'math)
(check "pure" (play-normalize-math "cat" play-vocabulary) #f)

;;; Counting things

;; What a line shows and says. `shown` is the picture, or (count picture) for each different thing.
(define (counted text)
  (let* ((result (look text)) (things (field 'things result)))
    (list (field 'kind result) (if things (map (lambda (thing) (list (car thing) (cadr thing))) things) (field 'icon result))
          (field 'value result) (and (eq? (field 'kind result) 'math) (play-caption result)) (play-spoken-text result))))
(define (check-counted text shown value caption . speech)
  (check text (counted text) (list 'math shown value caption (if (pair? speech) (car speech) caption))))
(for-each (lambda (text) (check-counted text 'dog 3 "3 dogs"))
          '("3 x dog" "dog x 3" "3 * dog" "3 times dog" "dog times three" "3 dogs" "3 dog" "three dogs" "Three x Dog"
            "dogs x 3" "3 x dgo" "dgo x 3" "3x dog"))
(check-counted "a dog" 'dog 1 "1 dog")
(check-counted "1 dogs" 'dog 1 "1 dog")
(check-counted "one dog" 'dog 1 "1 dog")
(check-counted "an apple" 'apple 1 "1 apple")
(check-counted "a big dog" 'dog 1 "1 big dog")
(check-counted "2 fish" 'fish 2 "2 fish")
(check-counted "fishes x 2" 'fish 2 "2 fish")
(check-counted "3 stars" 'star 3 "3 stars")
(check-counted "3 x strs" 'star 3 "3 stars")
(check-counted "0 x dog" 'dog 0 "0 dogs")
(check-counted "dog x zero" 'dog 0 "0 dogs")
(check-counted "24 x dog" 'dog 24 "24 dogs")
(check-counted "dog x 30" 'dog 30 "30 dogs")
(check-counted "5000 x dog" 'dog 5000 "5000 dogs")
(check-counted "dog + dog" 'dog 2 "1 + 1 = 2 dogs" "1 plus 1 is 2 dogs")
(check-counted "3 dogs - dog" 'dog 2 "3 - 1 = 2 dogs" "3 minus 1 is 2 dogs")
(check-counted "2 x 3 stars" 'star 6 "2 x 3 = 6 stars" "2 times 3 is 6 stars")
(check-counted "2 x 3 x star" 'star 6 "2 x 3 = 6 stars" "2 times 3 is 6 stars")
(check-counted "3 x 4" #f 12 "3 x 4 = 12" "3 times 4 is 12")
(check-counted "2 dogs + 3 cats" '((2 dog) (3 cat)) 5 "2 dogs and 3 cats, 5 in all")
(check-counted "dog x 2 + three x caat" '((2 dog) (3 cat)) 5 "2 dogs and 3 cats, 5 in all")
(check-counted "a dog and a cat" '((1 dog) (1 cat)) 2 "1 dog and 1 cat, 2 in all")
(check-counted "2 x 2 dogs + cat + 0 fish" '((4 dog) (1 cat) (0 fish)) 5 "4 dogs, 1 cat and 0 fish, 5 in all")
(check-counted "20 dogs + 30 cats" '((20 dog) (30 cat)) 50 "20 dogs and 30 cats, 50 in all")
(check-counted "2 red fish + 3 blue fish" '((2 fish) (3 fish)) 5 "2 red fish and 3 blue fish, 5 in all")
(check "grids" (map (lambda (text) (field 'grid (look text))) '("2 x 3 stars" "two x three stars" "2 x 3 x star" "3 x dog"))
       '((2 . 3) (2 . 3) (2 . 3) #f))
(check "still sentences"
       (map (lambda (text) (fields '(kind pictures) text)) '("dog x cat" "dog - cat" "dog / 2" "a cat in the hat" "x" "3 x zzzz"))
       '((sentence (dog cat)) (sentence (dog cat)) (sentence (dog)) (sentence (cat)) (sentence ()) (sentence ())))
(check "number words"
       (map value '("zero" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten" "eleven" "twelve" "thirteen"
                    "fourteen" "fifteen" "sixteen" "seventeen" "eighteen" "nineteen" "twenty" "two plus three"))
       '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 5))
(check "three is not a tree" (field 'pictures (look "i see three dogs")) '(dog))

;;; Patterns

(define (pattern text) (let ((p (play-detect-pattern text))) (and p (list (field 'step p) (field 'next p)))))
(check "up" (pattern "2 4 6 8") '(2 (10 12 14)))
(check "down" (pattern "10 8 6") '(-2 (4 2 0)))
(check "commas" (pattern "5, 10, 15,") '(5 (20 25 30)))
(check "below zero" (pattern "2 1 0") '(-1 (-1 -2 -3)))
(check "same" (pattern "3 3 3") '(0 (3 3 3)))
(check "halves" (pattern "0.5 1 1.5") '(1/2 (2 5/2 3)))
(check "no pattern" (map pattern '("2 4" "2 4 7" "2 4 6 cats" "" "2 - 4 - 6")) '(#f #f #f #f #f))
(check "number words in a pattern" (pattern "two four 6") '(2 (8 10 12)))
(check "evaluate" (fields '(kind step next) "2 4 6 8") '(pattern 2 (10 12 14)))

;;; Speech

(check "speech" (map spoken '("dno" "2 plsu 3" "2 x 3 stars" "3 cats" "10 / 4" "10 / 3" "2 - 5" "2 4 6" "hello you" ""))
       '("dino" "2 plus 3 is 5" "2 times 3 is 6 stars" "3 cats" "10 divided by 4 is 2.5" "10 divided by 3 is about 3.33"
         "2 minus 5 is minus 3" "2, 4, 6, 8, 10, 12" "hello you" ""))

;;; The room

(define sticky (make-sticky-input))
(define play (room-play-init))
(define (frame! pressed mods text) (room-play-update! play 0.016 sticky pressed pressed mods text))
(define (type! text) (frame! '() 0 text))
(define (press! key) (frame! (list key) 0 ""))
(define (run! text) (type! text) (press! key-enter))
(define (summary) (room-play-state-summary play))

(check "first summary" (summary) "input=\"\" kind=empty word=- value=- custom=0 recent=0")
(type! "d") (type! "no")
(check "live preview" (summary) "input=\"dno\" kind=word word=dino value=- custom=0 recent=0")
(room-play-draw play)
(press! key-backspace)
(check "backspace" (room-play-input play) "dn")
(type! "o`~")
(check "room keys are not typed" (room-play-input play) "dno")
(frame! (list key-backspace) mod-ctrl "x")
(check "shortcuts do nothing" (room-play-input play) "dno")
(press! key-enter)
(check "enter keeps the picture" (list (room-play-input play) (room-play-recent play)) '("dno" ("dno")))
(press! key-enter)
(check "enter again only speaks" (room-play-recent play) '("dno"))
(run! "2 + 3")
(check "typing after enter starts over" (list (room-play-input play) (room-play-recent play)) '("2 + 3" ("2 + 3" "dno")))
(type! "ca")
(press! key-up)
(check "up" (room-play-input play) "2 + 3")
(press! key-up) (press! key-up)
(check "up to the oldest" (summary) "input=\"dno\" kind=word word=dino value=- custom=0 recent=2")
(press! key-down) (press! key-down) (press! key-down)
(check "down to the draft" (room-play-input play) "ca")
(press! key-up)
(press! key-backspace)
(check "a recalled line can be changed" (summary) "input=\"2 + \" kind=math word=- value=2 custom=0 recent=2")
(set! play (room-play-init))
(press! key-enter) (run! "   ")
(check "blank lines are not kept" (room-play-recent play) '())
(sticky-input-update! sticky mod-shift #f)
(sticky-input-update! sticky 0 #f)
(set! play (room-play-init))
(type! "cat")
(check "Sticky Shift" (room-play-input play) "Cat")
(set! play (room-play-init))
(type! (make-string 500 #\9))
(check "bounded" (< (string-length (room-play-input play)) 100) #t)
(let loop ((n 0)) (when (< n 60) (run! (number->string n)) (loop (+ n 1))))
(check "history is bounded" (<= (length (room-play-recent play)) 30) #t)

;;; Family words

(set! play (room-play-init))
(type! "gradma")
(check "not known yet" (field 'kind (room-play-result play)) 'sentence)
(room-play-merge-custom-words! play '(("Grandma" . "flower") ("rex" . dino) (biscuit . "no such picture") ("Aunt Sue" . sun)))
(check "known at once" (summary) "input=\"gradma\" kind=word word=grandma value=- custom=4 recent=0")
(check "its picture" (field 'picture (room-play-result play)) 'flower)
(press! key-enter)
(define (family text) (run! text) (map (lambda (name) (field name (room-play-result play))) '(word picture)))
(check "symbols" (family "rex") '("rex" dino))
(check "unknown pictures become a heart" (family "biscit") '("biscuit" heart))
(check "two words" (family "aunt seu") '("aunt sue" sun))
(check "as a noun" (begin (run! "2 rexs") (field 'icon (room-play-result play))) 'dino)
(define (plurals . words)
  (let ((vocab (append (map (lambda (word) (cons word 'heart)) words) play-vocabulary)))
    (map (lambda (word)
           (let ((caption (play-caption (play-evaluate-input (string-append word " x 2") vocab))))
             ;; What we say can be typed back.
             (check caption (play-caption (play-evaluate-input caption vocab)) caption)
             caption))
         words)))
(check "plurals" (plurals "cherry" "baby" "monkey" "box" "bus" "mouse" "aunt sue" "cheerios" "goldfish")
       '("2 cherries" "2 babies" "2 monkeys" "2 boxes" "2 buses" "2 mice" "2 aunt sues" "2 cheerios" "2 goldfish"))
(room-play-merge-custom-words! play '(("rex" . "dog") 5 ("" . "sun") (7 . 8) "momo" ("cat" "dog")))
(check "replaced, skipped, and bare" (summary) "input=\"2 rexs\" kind=math word=- value=2 custom=6 recent=5")
(check "replaced" (family "rex") '("rex" dog))
(check "a list entry also works" (family "cat") '("cat" dog))
(room-play-merge-custom-words! play 'junk)

;;; Mouse

(define (mouse-frame! pressed mods text mouse)
  (room-play-update! play 0.016 sticky pressed pressed mods text mouse))
(define (m-click! x y)
  (mouse-frame! '() 0 "" (list x y #t)))

(set! play (room-play-init))
;; Empty recent strip ignores clicks cleanly.
(m-click! 30 780)
(check "empty strip click does nothing" (summary) "input=\"\" kind=empty word=- value=- custom=0 recent=0")

;; Pill geometry at 1280x800: top=760, pill y=766..794, first pill x=16, width=32 + 12*len, gap=10.
(run! "dino")
(run! "2 + 3")
(type! "ca") ; unsent draft
;; recent is ("2 + 3" "dino")
;; Pill 0 ("2 + 3", len 5): x=16..108 (w=92)
;; Pill 1 ("dino", len 4): x=118..198 (w=80)
(mouse-frame! '() 0 "" (list 130 780 #f))
(check "hover without press does not recall" (room-play-input play) "ca")
(m-click! 130 740) ; above strip
(check "click above strip does nothing" (room-play-input play) "ca")
(m-click! 112 780) ; in gap between pills
(check "click in pill gap does nothing" (room-play-input play) "ca")
(m-click! 130 780) ; click pill 1 ("dino")
(check "clicking pill 1 recalls and evaluates" (summary) "input=\"dino\" kind=word word=dino value=- custom=0 recent=2")
(room-play-draw play)
(press! key-down)
(check "Down after pill 1 goes to pill 0" (room-play-input play) "2 + 3")
(press! key-down)
(check "Down past pill 0 restores unsent draft" (room-play-input play) "ca")
(m-click! 40 780) ; click pill 0 ("2 + 3")
(check "clicking pill 0 recalls math" (summary) "input=\"2 + 3\" kind=math word=- value=5 custom=0 recent=2")
(type! "cat")
(check "typing after clicking pill starts a new line (done?=#t)" (room-play-input play) "cat")

;; Long pill (>24 chars) displays truncated label but clicking recalls full text.
(define long-entry "the dog and the cat and the bird")
(set! play (room-play-init))
(run! long-entry)
(type! "x")
(m-click! 40 780)
(check "clicking truncated pill recalls full entry" (room-play-input play) long-entry)
(check "full entry is evaluated live" (field 'pictures (room-play-result play)) '(dog cat bird))
(frame! '() 0 "")
(check "4-arg update ignores mouse" (room-play-input play) long-entry)

;;; Every picture and layout draws

(for-each (lambda (text) (run! text) (room-play-draw play))
          (append (map car play-vocabulary)
                  '("0" "1" "24" "24 cats" "1 x 24" "24 x 1 stars" "25" "347" "999" "1000" "10 / 4" "10 / 3" "-7" "2 4 6 8" "10 8 6"
                    "1 2 3 4 5 6 7 8 9 10 11 12 13" "100000000000 200000000000 300000000000"
                    "999999999999999 * 999999999999999" "the cat and the dog" "hello there" "10 / 0"
                    "0 x dog" "dog x 3" "dog x 30" "2 dogs + 3 cats" "20 dogs + 30 cats" "2000 dogs + 3 cats")))
(set! play (room-play-init))
(room-play-draw play)

(define (km-update dt) #f)
(define (km-draw) (room-play-draw play))
