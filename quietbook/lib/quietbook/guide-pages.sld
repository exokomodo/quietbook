;;; (quietbook guide-pages) — the pages of the guide, as data. (quietbook guide) shows them.
;;;
;;; A page is (id section title part ...). Pages with the same section stay together, and the first one has the section's
;;; name as its id: it is the overview. A section is a room, more about a room (see section-room), or `around` or
;;; `parents`. A title fits in the contents.
;;; Each page has one picture or one live example, which gets the space that the other parts leave:
;;;   (heading text)                 one line
;;;   (text words)
;;;   (keys (key what-it-does) ...)  drawings of keys
;;;   (link id)                      a button that opens another page
;;;   (functions category)           the names in a category of (quietbook function-catalog)
;;;   (picture scene (tip-title ...) [prepare!])    a room, drawn by the room, with those of its tips as labels
;;;   (example scene goal met? [prepare!])          a small room to use. `goal` is a sentence, and `met?` takes its state.
;;; `met?` can also look at the sandbox, where the example's own programs run, once they ran.
;;; `prepare!` changes the new state of the scene before it shows. The scenes are in (quietbook guide), and in the shell.
(define-library (quietbook guide-pages)
  (export guide-pages page-id page-section page-title page-parts page-part find-page page-words page-overview?
          section-room category-entries)
  (import (scheme base) (scheme char) (scheme cxr)
          (quietbook komodo) (quietbook theme) (quietbook input)
          (quietbook room-art) (quietbook room-music) (quietbook room-play) (quietbook room-write)
          (quietbook host) (quietbook function-catalog) (quietbook playback) (quietbook blocks-compiler)
          (quietbook room-blocks) (quietbook room-scheme) (quietbook room-logic) (quietbook guide-gates)
          (simplogic kernel))
  (begin
    (define page-id car)
    (define page-section cadr)
    (define page-title caddr)
    (define page-parts cdddr)
    (define (page-part page kind) (assq kind (page-parts page)))
    (define (page-overview? page) (eq? (page-id page) (page-section page)))
    (define (find-page id) (assq id guide-pages))
    ;; The room that a section is about.
    (define (section-room section)
      (case section
        ((functions mistakes) 'scheme)
        ((gates adder) 'logic)
        (else section)))

    ;;; Keys for `prepare!`, one frame for each

    (define (codes text) (map char->integer (string->list text)))

    (define (art-keys! art text)
      (for-each (lambda (code) (room-art-update! art 0 (make-sticky-input) (list code) '() 0 "")) (codes text)))
    (define (art-press! art code text) (room-art-update! art 0 (make-sticky-input) (list code) '() 0 text))
    ;; Moves the brush, by a whole number of tenths of a second.
    (define (art-glide! art key tenths) (room-art-update! art (/ tenths 10) (make-sticky-input) '() (list key) 0 ""))

    (define (art-row! art text)
      (for-each (lambda (code)
                  (art-press! art code "")
                  (art-glide! art key-right 2))
                (codes text)))

    (define (paint-art! art)
      (art-glide! art key-left 8)
      (art-row! art "qrsdk")
      (art-keys! art " ")
      (art-row! art "cbm")
      (art-glide! art key-left 14)
      (art-glide! art key-down 3)
      (art-row! art "m") ; a circle, and then a diamond and a star
      (for-each (lambda (n) (art-keys! art " ") (art-glide! art key-right 2)) '(1 2))
      (art-row! art "sos"))

    (define (music-keys! music text dt)
      (for-each (lambda (code) (room-music-update! music dt (make-sticky-input) (list code))) (codes text)))
    (define (music-field key music) (cdr (assq key (room-music-state-summary music))))
    (define (play-music! music)
      (music-keys! music " qatgbmpj13" 0.29)
      (music-keys! music " " 0))

    (define (type-play! text)
      (lambda (play) (room-play-update! play 0 (make-sticky-input) '() '() 0 text)))
    (define (play-field key play) (let ((entry (assq key (room-play-result play)))) (and entry (cdr entry))))

    (define (type-story! text)
      (lambda (st) (room-write-update! st 0 (make-sticky-input) '() '() 0 text)))

    (define (some? test items) (and (pair? items) (or (test (car items)) (some? test (cdr items)))))
    (define (count test items) (apply + (map (lambda (item) (if (test item) 1 0)) items)))
    (define (mark? kind) (lambda (mark) (eq? (car mark) kind)))
    (define (shape-mark? mark) (memq (car mark) '(tile circle diamond star)))

    (define key-colors (map qb-key->color (letter-key-codes)))
    ;; Painted with two keys or more, or else its color would belong to a key or to the brush at the start.
    (define (mixed? mark)
      (and (shape-mark? mark)
           (let ((color (list-ref mark 3)))
             (not (or (member color key-colors) (equal? color (qb-palette-color 'accent-teal))
                      (equal? color (qb-palette-color 'ink)))))))

    (define (contains? text part)
      (let ((n (string-length part)))
        (let loop ((i 0))
          (and (<= (+ i n) (string-length text))
               (or (string=? (string-copy text i (+ i n)) part) (loop (+ i 1)))))))

    ;;; Programs in Blocks and Code

    ;; Opens a program in Code, with the cursor at the | in it.
    (define (code . lines)
      (let* ((text (apply string-append (car lines) (map (lambda (line) (string-append "\n" line)) (cdr lines))))
             (at (let loop ((i 0)) (if (char=? (string-ref text i) #\|) i (loop (+ i 1)))))
             (program (string-append (string-copy text 0 at) (string-copy text (+ at 1)))))
        (lambda (st) (room-scheme-load-code! st "Guide" program at))))
    (define (blocks text)
      (lambda (room) (room-blocks-open! room "Guide" text (scheme-string->blocks text) 0)))
    (define square "(repeat 4\n  (lambda ()\n    (forward 60)\n    (turn-right 90)))")

    (define (ran key) (cdr (assq key (qb/sandbox-result))))
    ;; How many of a kind of drawing there are that pass a test. One is (kind x0 y0 x1 y1 radius thickness r g b a).
    (define (drawings kind . test)
      (count (lambda (op) (and (eq? (car op) kind) (or (null? test) ((car test) op)))) (qb/sandbox-turtle-ops)))
    (define (lines-of size)
      (drawings 'line (lambda (op)
                        (let ((across (- (list-ref op 3) (list-ref op 1))) (down (- (list-ref op 4) (list-ref op 2))))
                          (< (abs (- (+ (* across across) (* down down)) (* size size))) 1)))))
    (define (circle-of? size) (= 1 (drawings 'circle (lambda (op) (= (list-ref op 5) size)))))
    ;; The colors are as in qb_sandbox.c.
    (define (dot-in? red green blue)
      (> (drawings 'dot (lambda (op) (equal? (list (list-ref op 7) (list-ref op 8) (list-ref op 9)) (list red green blue)))) 0))
    (define (stepped? player) (and (player-paused? player) (>= (player-step player) 3)))

    ;;; Circuits in Logic

    (define (logic title parts . wires)
      (lambda (st) (room-logic-open! st title (make-parts parts wires) 0)))
    (define (parts-of st kind)
      (let loop ((nodes (circuit-nodes (room-logic-circuit st))) (found '()))
        (cond ((null? nodes) found)
              ((eq? (node-kind (car nodes)) kind) (loop (cdr nodes) (cons (car nodes) found)))
              (else (loop (cdr nodes) found)))))
    (define (light? st name)
      (some? (lambda (n) (and (string=? (node-label n) name) (vector-ref (node-inputs n) 0))) (parts-of st 'OUTPUT)))
    ;; Whether the only gate of this kind has wires from both switches, and one to this light.
    (define (joined? st kind light)
      (let ((c (room-logic-circuit st)) (gates (parts-of st kind)))
        (define (wire? from to) ; names, or the gate
          (define (is? id what) (if (string? what) (equal? (circuit-node-label c id) what) (= id (node-id what))))
          (some? (lambda (w) (and (is? (wire-from-node w) from) (is? (wire-to-node w) to))) (circuit-wires c)))
        (and (pair? gates)
             (let ((gate (car gates))) (and (wire? "A" gate) (wire? "B" gate) (wire? gate light))))))
    (define (logic-field key st) (cdr (assq key (room-logic-state-summary st))))
    (define (ticking? st) (and (logic-field 'running? st) (> (logic-field 'tick-count st) 4)))
    (define blinker '((CLOCK 60 80 "CLOCK") (OUTPUT 300 80 "LIGHT")))

    (define (open-computer! st)
      (for-each (lambda (key) (room-logic-update! st 0 (make-sticky-input) (list key) 0 '(0 0 0 0 #f #f 0)))
                ;; the computer, its memory, the list of programs, and the third one: 7 and then add 5
                (list 55 109 108 key-down key-down key-enter)))
    (define (computer-answer st)
      (let ((program (logic-field 'program st))) (and program (cdr (assq 'answer program)))))

    ;; A page for a gate. The table fills itself in.
    (define (gate-page id kind heading . text)
      `(,id gates ,(symbol->string kind)
            (heading ,heading)
            (text ,@text)
            (example gate "Try every row of the table." ,gate-table-done? ,(lambda (t) (gate-table-open! t kind)))))

    ;;; Functions

    (define (category-entries category)
      (let loop ((entries function-catalog))
        (cond ((null? entries) '())
              ((string=? category (function-category (car entries))) (cons (car entries) (loop (cdr entries))))
              (else (loop (cdr entries))))))

    ;; The id is `functions-` and the first word of the category, in small letters.
    (define (category-page category)
      (let ((word (let loop ((i 0))
                    (if (or (= i (string-length category)) (char=? (string-ref category i) #\space))
                        (string-downcase (string-copy category 0 i))
                        (loop (+ i 1))))))
        `(,(string->symbol (string-append "functions-" word)) functions ,category
          (heading ,category)
          (functions ,category)
          (text "Pick one with Up and Down to see what it does and a small program.")
          (keys ("Up" "") ("Down" "pick") ("Tab" "try it"))
          (example scheme "Press Tab to try one."
                   ;; An empty program has no steps and nothing to say.
                   ,(lambda (st) (or (> (cdr (assq 'count (qb/sandbox-playback))) 0)
                                     (not (member (ran 'result) '("" "#<unspecified>")))))
                   ,(lambda (st) ((code "|") st) (room-scheme-open-functions! st category))))))

    ;; All that a page says, for the search and for "Read to me": a list of sentences.
    (define (page-words page)
      (apply append
             (map (lambda (part)
                    (case (car part)
                      ((heading) (list (string-append (cadr part) ".")))
                      ((text) (cdr part))
                      ((example) (list (caddr part)))
                      (else '())))
                  (page-parts page))))

    (define guide-pages
      `(;;; Getting around
        (around around "Getting around"
                (heading "Welcome to QuietBook")
                (text "QuietBook has rooms. You make different things in each room.")
                (picture rooms ()) ; each tile has its name on it
                (link rooms))
        (rooms around "Change rooms"
               (heading "Go to another room")
               (text "Press Esc to see all the rooms. Then press a number or click a room.")
               (keys ("Esc" "see rooms") ("2" "go to Music"))
               (example rooms "Go to the Music room."
                        ,(lambda (state) (eq? (car state) 'music))))
        (tips around "What is this?"
              (heading "What does this button do?")
              (text "Rest the pointer on a button. A tip tells you. Hold F1 to see all the names.")
              (example tips "Make a tip show up."
                       ,(lambda (state) ((cdr state)))))
        (guide around "This guide"
               (heading "Get help with F1")
               (text "Press F1 or click the ? in any room to open this guide.")
               (keys ("F1" "open") ("Esc" "close") ("PgDn" "next page") ("F3" "find"))
               (picture art ("Guide") ,paint-art!))

        ;;; Art
        (art art "Art"
             (heading "Art is for painting")
             (text "Paint with the keys or the mouse. Nothing can go wrong.")
             (keys ("A" "paint") ("Space" "new shape") ("Ctrl+S" "save"))
             (picture art ("Paper" "Type" "Red" "Shape" "Time") ,paint-art!))
        (art-keys art "Paint with keys"
                  (heading "Every key has a color")
                  (text "Press a letter to paint. Use the arrows to move the brush.")
                  (keys ("Q" "red") ("S" "gold") ("C" "blue") ("Right" "move"))
                  (example art "Paint 3 shapes with letters."
                           ,(lambda (art) (>= (count shape-mark? (room-art-marks art)) 3))))
        (art-shapes art "Shapes"
                    (heading "Pick a shape")
                    (text "Press Space to change the shape. It goes around: square, circle, diamond, star.")
                    (keys ("Space" "next shape"))
                    (example art "Change the shape to a star."
                             ,(lambda (art) (contains? (room-art-state-summary art) "shape=star "))))
        (art-mix art "Mix colors"
                 (heading "Mix two colors")
                 (text "Hold one letter down. Then press another letter. The colors mix.")
                 (keys ("Q" "red") ("S" "gold"))
                 (example art "Hold Q and press S."
                          ,(lambda (art) (some? mixed? (room-art-marks art)))))
        (art-mouse art "Use the mouse"
                   (heading "Paint with the mouse")
                   (text "Hold the button down and move. Click a color at the bottom to change it.")
                   (example art "Paint a long line with the mouse."
                            ,(lambda (art) (>= (count (mark? 'stroke) (room-art-marks art)) 5))))
        (art-type art "Write on it"
                  (heading "Write on your picture")
                  (text "Press Tab and then type. Press Tab again to go back to painting.")
                  (keys ("Tab" "type or paint") ("Enter" "next line"))
                  (example art "Press Tab. Then write HI."
                           ,(lambda (art)
                              (let ((written (lambda (letters)
                                               (some? (lambda (mark) (and (eq? (car mark) 'text) (member (cadr mark) letters)))
                                                      (room-art-marks art)))))
                                (and (written '("h" "H")) (written '("i" "I")))))))
        (art-turtle art "The turtle"
                    (heading "Tell the turtle what to draw")
                    (text "Press F2. Type what the turtle should do, and press Enter.")
                    (keys ("F2" "turtle") ("Enter" "go"))
                    (example art "Press F2 and type: forward 90"
                             ,(lambda (art) (some? (mark? 'line) (room-art-marks art)))))
        (art-time art "Go back in time"
                  (heading "Go back in time")
                  (text "Press [ to go back and ] to go forward. You can always try again.")
                  (keys ("[" "back") ("]" "forward"))
                  (example art "Go back to the empty paper."
                           ,(lambda (art) (= (room-art-history-cursor art) 0))
                           ,(lambda (art) (art-glide! art key-left 5) (art-row! art "qsckm"))))

        ;;; Music
        (music music "Music"
               (heading "Music is for playing songs")
               (text "All the notes sound good together. Just press some keys.")
               (keys ("A" "note") ("1" "drum") ("Space" "record"))
               (picture music ("Notes" "Drums" "Instrument" "Record" "Beats") ,play-music!))
        (music-notes music "Play notes"
                     (heading "Letters are notes")
                     (text "Notes on the left are low. Notes on the right are high.")
                     (keys ("Z" "low") ("P" "high"))
                     (example music "Press P to play a high note."
                              ,(lambda (music)
                                 (some? (lambda (sound) (and (eq? (car sound) 'note) (= (caddr sound) (music-key->midi #\p))))
                                        (room-music-sounds music)))))
        (music-drums music "Play drums"
                     (heading "Numbers are drums")
                     (text "Each number from 1 to 0 has a different drum.")
                     (keys ("1" "drum") ("2" "drum") ("3" "drum"))
                     (example music "Hit a drum."
                              ,(lambda (music) (some? (lambda (sound) (eq? (car sound) 'drum)) (room-music-sounds music)))))
        (music-change music "Instruments"
                      (heading "Pick an instrument")
                      (text "Press F2 to see the instruments. Click one to hear it and play it.")
                      (keys ("F2" "look") ("Enter" "choose"))
                      (example music "Choose the trumpet."
                               ,(lambda (music) (equal? (music-field 'instrument music) "trumpet"))))
        (music-loop music "Make a loop"
                    (heading "Play it again and again")
                    (text "Press Space and play. Your music comes back again and again.")
                    (keys ("Space" "record or stop") ("Backspace" "clear"))
                    (example music "Press Space. Then play 3 notes."
                             ,(lambda (music) (>= (music-field 'loop-event-count music) 3))))
        (music-speed music "Fast and slow"
                     (heading "Make it fast or slow")
                     (text "Press ] for faster and [ for slower. Watch the dot at the bottom.")
                     (keys ("[" "slower") ("]" "faster"))
                     (example music "Make the speed 120."
                              ,(lambda (music) (= (music-field 'bpm music) 120))
                              ,play-music!))

        ;;; Play
        (play play "Play"
              (heading "Play is for words and numbers")
              (text "Type a word and see its picture. Type a sum and see the answer.")
              (picture play ("Type here") ,(type-play! "butterfly")))
        (play-words play "Type a word"
                    (heading "Words turn into pictures")
                    (text "Type any word. It is fine to spell it a little wrong.")
                    (keys ("C" "") ("A" "") ("T" "a cat"))
                    (example play "Type the word cat."
                             ,(lambda (play) (equal? (play-field 'picture play) 'cat))))
        (play-say play "Hear it"
                  (heading "Hear the word")
                  (text "Press Enter to hear it. Press Up to see your last word again.")
                  (keys ("Enter" "say it") ("Up" "last word"))
                  (example play "Press Enter to say dog."
                           ,(lambda (play) (pair? (room-play-recent play)))
                           ,(type-play! "dog")))
        (play-sums play "Do a sum"
                   (heading "Count things")
                   (text "Type a sum with things or only numbers. Use + - x or words.")
                   (keys ("2" "") ("+" "") ("3" "5 dots"))
                   (example play "Type a sum that makes 5."
                            ,(lambda (play)
                               (and (equal? (play-field 'value play) 5) (pair? (cdr (play-field 'items play)))))))
        (play-patterns play "Number patterns"
                       (heading "What comes next?")
                       (text "Type numbers that go up by the same step. Put a space between them.")
                       (example play "Type 2 4 6"
                                ,(lambda (play) (eq? (play-field 'kind play) 'pattern))))

        ;;; Blocks
        (blocks blocks "Blocks"
                (heading "Blocks is for making programs")
                (text "Snap blocks together. Then press Run and watch the turtle.")
                (keys ("A" "add a block") ("F5" "run"))
                (picture blocks ("turn-right 90" "repeat" "Run" "Starter")
                         ,(lambda (room) (room-blocks-update! room 0 (make-sticky-input) '() 0 #f))))
        (blocks-add blocks "Add a block"
                    (heading "Add a block")
                    (text "Click a block on the left, or drag it to where you want it.")
                    (keys ("A" "add a block") ("Backspace" "take it away"))
                    (example blocks "Press A 3 times."
                             ,(lambda (room) (>= (length (room-blocks-blocks room)) 3))
                             ,(blocks "")))
        (blocks-move blocks "Move a block"
                     (heading "Put blocks in order")
                     (text "Blocks run from the top to the bottom. Drag a block up or down to move it.")
                     (keys ("Shift+Up" "") ("Shift+Down" "move it"))
                     (example blocks "Move the dot below forward."
                              ,(lambda (room) (eq? 'forward (car (car (room-blocks-blocks room)))))
                              ,(blocks "(dot 30)\n(forward 60)")))
        (blocks-numbers blocks "Type a number"
                        (heading "Change a number")
                        (text "Click a number and type a new one. Or press Left and Right to change it a little.")
                        (keys ("Enter" "type, keep") ("R" "run"))
                        (example blocks "Make it go 100. Then press R."
                                 ,(lambda (room) (> (lines-of 100) 0))
                                 ,(blocks "(forward 30)")))
        (blocks-repeat blocks "Repeat"
                       (heading "Do it again and again")
                       (text "Repeat does the blocks inside it many times. A square has 4 sides, so it needs 4 times.")
                       (example blocks "Repeat 4 times. Then press R."
                                ,(lambda (room) (= (lines-of 60) 4))
                                ,(blocks "(repeat 1\n  (lambda ()\n    (forward 60)\n    (turn-right 90)))")))
        (blocks-if blocks "If and else"
                   (heading "Choose what to do")
                   (text "If asks a question. When the answer is yes, the first part runs. When it is no, the else part runs.")
                   (example blocks "Change 3 to 9. Then press R."
                            ,(lambda (room) (dot-in? 47 128 128))
                            ,(blocks "(if (> 3 5)\n    (color \"teal\")\n    (color \"coral\"))\n(dot 40)")))
        (blocks-questions blocks "Questions"
                          (heading "Ask a question")
                          (text "A question has pointed ends, and so does its place. The > asks if the first number is bigger.")
                          (example blocks "Drag > onto the word true."
                                   ,(lambda (room)
                                      (some? (lambda (block) (and (eq? (car block) 'if) (pair? (cadr block))))
                                             (room-blocks-blocks room)))
                                   ,(blocks "(if #t (dot 40))")))
        (blocks-steps blocks "Step by step"
                      (heading "Go one step at a time")
                      (text "Next Step does one block and then waits. The block that runs has a bright edge.")
                      (keys ("F7" "next step") ("F8" "how fast"))
                      (example blocks "Press F7 three times."
                               ,(lambda (room) (stepped? (room-blocks-player room)))
                               ,(blocks square)))
        (blocks-mistakes blocks "Find a mistake"
                         (heading "Find a mistake")
                         (text "A block that does not work gets a note. Read the note, and change that block. There is no color bloo!")
                         (example blocks "Pick another color. Then press R."
                                  ,(lambda (room) (> (drawings 'dot) 0))
                                  ,(blocks "(color \"bloo\")\n(dot 40)")))
        (blocks-code blocks "Blocks to code"
                     (heading "See your blocks as code")
                     (text "Blocks make code. Open the program in Code to change any part of it. You can come back.")
                     (keys ("E" "open in Code"))
                     (example blocks "Press E to open it in Code."
                              ,(lambda (room) (and (room-blocks-take-program! room) #t))
                              ,(blocks square))
                     (link scheme))

        ;;; Code
        (scheme scheme "Code"
                (heading "Code is for writing programs")
                (text "Change a number in the program. Then press Run and see what happens.")
                (keys ("F5" "run") ("F3" "all functions"))
                (picture scheme ("Program" "Run" "Next" "Functions")))
        (code-lines scheme "A line of code"
                    (heading "A line of code")
                    (text "This line says what to do, and how much: go forward 50 steps.")
                    (example scheme "Change 50 to 90. Then click Run."
                             ,(lambda (st) (> (lines-of 90) 0))
                             ,(code "(forward 50|)")))
        (code-parens scheme "Parentheses"
                     (heading "Every ( needs a )")
                     (text "The first word after ( is what to do. The ) says that it is all there. They come in pairs.")
                     (example scheme "Type the missing ). Then click Run."
                              ,(lambda (st) (and (ran 'ok?) (> (drawings 'dot) 0)))
                              ,(code "(dot 40|")))
        (code-quotes scheme "Quotes"
                     (heading "Words go in quotes")
                     (text "Put a \" on both sides of words that are not code. A color needs them too: \"teal\".")
                     (example scheme "Type the missing \". Then click Run."
                              ,(lambda (st) (and (ran 'ok?) (contains? (ran 'stdout) "hello")))
                              ,(code "(display \"hello|)")))
        (code-draw scheme "Run and draw"
                   (heading "Once, or again and again")
                   (text "Most code runs once, from the top. The steps in a function called draw run again and again.")
                   (example scheme "Change grow to draw. Then click Run."
                            ,(lambda (st) (let ((draws (ran 'draws))) (and draws (>= draws 10))))
                            ,(code "(define size 0)"
                                   "(define (grow|)"
                                   "  (set! size (modulo (+ size 1) 100))"
                                   "  (circle size))")))
        (code-variables scheme "Names remember"
                        (heading "A name can remember")
                        (text "Define gives a number a name. Use set! to change it later. The name remembers the new number.")
                        (example scheme "Change 20 to 50. Then click Run."
                                 ,(lambda (st) (circle-of? 50))
                                 ,(code "(define size 20|)"
                                        "(circle size)"
                                        "(set! size (+ size 10))"
                                        "(circle size)")))
        (code-functions scheme "Make a function"
                        (heading "Make your own function")
                        (text "Give some steps a name with define. Then use the name. The size is up to you each time.")
                        (example scheme "Type (box 60). Then click Run."
                                 ,(lambda (st) (= (lines-of 60) 4))
                                 ,(code "(define (box size)"
                                        "  (repeat 4"
                                        "    (lambda ()"
                                        "      (forward size)"
                                        "      (turn-right 90))))"
                                        "(box 30)"
                                        "|")))
        (code-suggestions scheme "Suggestions"
                          (heading "Let Code finish the word")
                          (text "Type the start of a word, and a list shows up. Up and Down choose, and Tab puts it in.")
                          (keys ("Tab" "take it") ("Esc" "no, thanks"))
                          (example scheme "Type (forw and then press Tab."
                                   ,(lambda (st) (contains? (room-scheme-code st) "(forward"))
                                   ,(code "|")))
        (code-library scheme "All functions"
                      (heading "Look up a function")
                      (text "The Functions button shows every function. Find one, and Enter puts it in your program.")
                      (example scheme "Click Functions. Then press Enter."
                               ,(lambda (st) (contains? (room-scheme-code st) "("))
                               ,(code "|"))
                      (link functions))
        (code-squiggles scheme "Red squiggles"
                        (heading "A red line means: look here")
                        (text "Code does not know that word. Check the spelling. Rest the pointer on it for a hint.")
                        (example scheme "Fix the word. Then click Run."
                                 ,(lambda (st) (and (null? (room-scheme-undefined-spans st)) (> (lines-of 60) 0)))
                                 ,(code "(forwerd| 60)")))
        (code-blocks scheme "Code to blocks"
                     (heading "See your code as blocks")
                     (text "Every program that can be read has blocks. Open it in Blocks, and come back when you like.")
                     (example scheme "Click Open in Blocks."
                              ,(lambda (st) (and (room-scheme-take-program! st) #t))
                              ,(code "|(repeat 4"
                                     "  (lambda ()"
                                     "    (forward 60)"
                                     "    (turn-right 90)))"))
                     (link blocks))

        ;;; Functions, from the catalog
        (functions functions "Functions"
                   (heading "Words that do things")
                   (text "A function has a name. After it comes what it needs, such as a number or a color.")
                   (example scheme "Type circle to find it."
                            ,(lambda (st)
                               (let ((entry (room-scheme-function st))) (and entry (string=? (function-name entry) "circle"))))
                            ,(lambda (st) ((code "|") st) (room-scheme-open-functions! st (car function-categories)))))
        ,@(map category-page function-categories)

        ;;; Finding mistakes
        (mistakes mistakes "Find mistakes"
                  (heading "Mistakes are fine")
                  (text "Everyone makes them. Go one step at a time, and look for the step that is not what you want.")
                  (keys ("F7" "next step"))
                  (example scheme "Press F7 three times."
                           ,(lambda (st) (stepped? (room-scheme-player st)))
                           ,(code "|(forward 60)" "(turn-right 90)" "(forward 60)" "(turn-right 45)" "(forward 60)")))
        (mistakes-number mistakes "A wrong number"
                         (heading "The square that is not")
                         (text "This should be a square, but the corners do not meet. A square corner turns 90.")
                         (example scheme "Fix the number. Then click Run."
                                  ,(lambda (st)
                                     (and (= (lines-of 60) 4)
                                          (< (+ (abs (ran 'turtle-x)) (abs (ran 'turtle-y))) 1)))
                                  ,(code "(repeat 4"
                                         "  (lambda ()"
                                         "    (forward 60)"
                                         "    (turn-right 80|)))")))
        (mistakes-order mistakes "A wrong order"
                        (heading "The dot that is not coral")
                        (text "The dot should be coral. But the color comes after the dot, and that is too late.")
                        (example scheme "Put the color first. Then click Run."
                                 ,(lambda (st) (dot-in? 226 125 106))
                                 ,(code "|(dot 40)" "(color \"coral\")")))
        (mistakes-name mistakes "A wrong name"
                       (heading "The flower that is not there")
                       (text "The flower has a name. The last line should use the same name, letter by letter.")
                       (example scheme "Fix the name. Then click Run."
                                ,(lambda (st) (= (drawings 'dot) 8))
                                ,(code "(define (flower)"
                                       "  (repeat 8"
                                       "    (lambda ()"
                                       "      (forward 40)"
                                       "      (dot 12)"
                                       "      (backward 40)"
                                       "      (turn-right 45))))"
                                       "(flowr|)")))

        ;;; Logic
        (logic logic "Logic"
               (heading "Logic has switches and lights")
               (text "Turn a switch on and see which lights come on. Then add your own.")
               (keys ("Tab" "next switch") ("Space" "turn on or off"))
               (picture logic ("Light Switch" "Play" "AND" "CLOCK")))
        (logic-switches logic "Switches"
                        (heading "A switch is on or off")
                        (text "Click a switch, or press Space. In the list of parts, a switch is called INPUT.")
                        (keys ("Space" "on or off") ("Tab" "next switch"))
                        (example logic "Turn the switch on."
                                 ,(lambda (st) (light? st "LIGHT"))
                                 ,(logic "Switch" '((INPUT 60 80 "SWITCH") (OUTPUT 300 80 "LIGHT")) '("SWITCH" "LIGHT" 0))))
        (logic-wires logic "Wires"
                     (heading "A wire carries on and off")
                     (text "Drag from the small circle on one part to the small circle on another part.")
                     (example logic "Join the switch to the light."
                              ,(lambda (st) (light? st "LIGHT"))
                              ,(logic "Wire" '((INPUT 60 80 "SWITCH" #t) (OUTPUT 300 80 "LIGHT")))))
        (logic-lights logic "Lights"
                      (heading "A light shows what comes in")
                      (text "In the list of parts, a light is called OUTPUT. One switch can turn on many lights.")
                      (example logic "Click OUTPUT. Then click the table."
                               ,(lambda (st) (>= (length (parts-of st 'OUTPUT)) 2))
                               ,(logic "Light" '((INPUT 60 80 "SWITCH" #t) (OUTPUT 300 80 "LIGHT")) '("SWITCH" "LIGHT" 0))))
        (logic-tidy logic "Tidy the wires"
                    (heading "Make the wires neat")
                    (text "Drag a wire to move it. Tidy finds a short way for every wire.")
                    (keys ("T" "tidy"))
                    (example logic "Press T to tidy the wire."
                             ,(lambda (st)
                                (let ((wires (circuit-wires (room-logic-circuit st))))
                                  (and (pair? wires) (<= (length (wire-points (car wires))) 4))))
                             ,(lambda (st)
                                (let ((c (make-parts '((INPUT 60 80 "SWITCH" #t) (OUTPUT 400 160 "LIGHT"))
                                                     '(("SWITCH" "LIGHT" 0)))))
                                  (circuit-set-wire-points!
                                   c (wire-id (car (circuit-wires c)))
                                   '((140.0 . 100.0) (180.0 . 100.0) (180.0 . 260.0) (240.0 . 260.0) (240.0 . 60.0)
                                     (320.0 . 60.0) (320.0 . 180.0) (400.0 . 180.0)))
                                  (room-logic-open! st "Tidy" c 0)))))
        (logic-names logic "Name a part"
                     (heading "Give a part a name")
                     (text "Click a part and press N. Type a name, and press Enter.")
                     (keys ("N" "name it") ("Enter" "keep it"))
                     (example logic "Name the light LAMP."
                              ,(lambda (st)
                                 (some? (lambda (n) (string=? (string-downcase (node-label n)) "lamp")) (parts-of st 'OUTPUT)))
                              ,(logic "Name" '((INPUT 60 80 "SWITCH" #t) (OUTPUT 300 80 "LIGHT")) '("SWITCH" "LIGHT" 0))))
        (logic-clock logic "The clock"
                     (heading "The clock ticks by itself")
                     (text "A clock turns on and off again and again. Play starts it, and Step goes one tick.")
                     (keys ("P" "play or pause") ("." "one tick"))
                     (example logic "Press P and watch the light blink."
                              ,ticking?
                              ,(logic "Clock" blinker '("CLOCK" "LIGHT" 0))))
        (logic-waves logic "Waves"
                     (heading "See what happened before")
                     (text "Wave draws a line for each part. The line goes up when the part is on.")
                     (keys ("W" "wave") ("P" "play or pause"))
                     (example logic "Press W. Then press P."
                              ,(lambda (st) (and (logic-field 'waveform? st) (ticking? st)))
                              ,(logic "Waves" blinker '("CLOCK" "LIGHT" 0))))
        (logic-computer logic "The computer"
                        (heading "Write a program with numbers")
                        (text "Circuit 7 is a computer. It starts with 7 and adds 5. Type a number to change the marked line.")
                        (keys ("M" "see the program") ("P" "run"))
                        (example computer "Type 8 and press Enter. Then press P."
                                 ,(lambda (st) (eqv? (computer-answer st) 13))
                                 ,open-computer!))

        ;;; Gates
        (gates gates "Gates"
               (heading "A gate answers a question")
               (text "A gate looks at what comes in, and turns its own wire on or off. This circuit has three gates.")
               (example logic "Turn on the light A AND B."
                        ,(lambda (st) (light? st "A AND B"))))
        ,(gate-page 'gate-not 'NOT "NOT turns it around" "On goes in, and off comes out. Off goes in, and on comes out.")
        ,(gate-page 'gate-and 'AND "AND needs both"
                    "The light is on only when A and B are both on. Click a row to set the switches.")
        ,(gate-page 'gate-or 'OR "OR needs one"
                    "The light is on when A or B is on. Both is fine too.")
        ,(gate-page 'gate-xor 'XOR "XOR wants them different"
                    "The light is on when only one switch is on. When both are the same, it is off.")
        ,(gate-page 'gate-nand 'NAND "NAND is NOT and AND"
                    "It is AND turned around. The light is off only when both are on. You can build every other gate from it.")
        ,(gate-page 'gate-nor 'NOR "NOR is NOT and OR"
                    "It is OR turned around. The light is on only when both are off. You can find it in circuit 3.")
        ,(gate-page 'gate-xnor 'XNOR "XNOR wants them the same"
                    "It is XOR turned around. The light is on when both switches are the same.")

        ;;; A half adder
        (adder adder "Build an adder"
               (heading "Build an adder: the sum")
               (text "This circuit will add two switches. 1 and 0 make 1, but 1 and 1 do not. Which gate does that? XOR!")
               (example logic "Click XOR. Then click the table."
                        ,(lambda (st) (pair? (parts-of st 'XOR)))
                        ,(logic "Adder" '((INPUT 60 80 "A") (INPUT 60 200 "B") (OUTPUT 460 80 "SUM") (OUTPUT 460 200 "CARRY")))))
        (adder-sum adder "Wire the sum"
                   (heading "Build an adder: three wires")
                   (text "Drag a wire from A and one from B to the gate. Then drag one from the gate to SUM.")
                   (example logic "Join A, B, and SUM to the XOR."
                            ,(lambda (st) (joined? st 'XOR "SUM"))
                            ,(logic "Adder" '((INPUT 60 80 "A") (INPUT 60 200 "B") (XOR 260 60 "XOR") (OUTPUT 460 80 "SUM")
                                              (OUTPUT 460 200 "CARRY")))))
        (adder-carry adder "Wire the carry"
                     (heading "Build an adder: the carry")
                     (text "1 and 1 make 2. In a computer, 2 is written 10. The carry is the 1 in front, and AND finds it.")
                     (example logic "Join A, B, and CARRY to the AND."
                              ,(lambda (st) (joined? st 'AND "CARRY"))
                              ,(logic "Adder" '((INPUT 60 80 "A") (INPUT 60 200 "B") (XOR 260 60 "XOR") (AND 260 180 "AND")
                                                (OUTPUT 460 80 "SUM") (OUTPUT 460 200 "CARRY"))
                                      '("A" "XOR" 0) '("B" "XOR" 1) '("XOR" "SUM" 0))))
        (adder-try adder "Try the adder"
                   (heading "Your adder can count")
                   (text "It is called a half adder. SUM alone is 1, and CARRY alone is 2. It is circuit 2 in Logic.")
                   (example logic "Turn on A and B to add 1 and 1."
                            ,(lambda (st) (and (light? st "CARRY") (not (light? st "SUM"))))
                            ,(logic "Adder" '((INPUT 60 80 "A") (INPUT 60 200 "B") (XOR 260 60 "XOR") (AND 260 180 "AND")
                                              (OUTPUT 460 80 "SUM") (OUTPUT 460 200 "CARRY"))
                                    '("A" "XOR" 0) '("B" "XOR" 1) '("XOR" "SUM" 0)
                                    '("A" "AND" 0) '("B" "AND" 1) '("AND" "CARRY" 0))))

        ;;; Write
        (write write "Write"
               (heading "Write is for stories")
               (text "Just type. Your story is saved for you. A grown-up can turn this room on.")
               (keys ("Ctrl+S" "save now"))
               (picture write ("Paper" "Words") ,(type-story! "Once there was a fox who liked to read.")))
        (write-words write "Write a story"
                     (heading "Write a story")
                     (text "Type anything. The corner counts your words. Enter starts a new line.")
                     (example write "Write 3 words."
                              ,(lambda (st) (>= (write-count-words (room-write-text st)) 3))))
        (write-save write "Save it"
                    (heading "Keep your story")
                    (text "Your story saves itself when you stop typing. You can also save it now. Here it is only practice.")
                    (keys ("Ctrl+S" "save now"))
                    (example write "Press Ctrl+S. Look for the word Saved."
                             ,(lambda (st) (string=? (room-write-status st) "Saved"))
                             ,(type-story! "The fox read a book")))
        (write-print write "Print it"
                     (heading "Put your story on paper")
                     (text "This makes a PDF, which has pages like a book. If there is a printer, it prints them too.")
                     (keys ("Ctrl+P" "make pages"))
                     (example write "Press Ctrl+P to make pages."
                              ,(lambda (st) (string=? (room-write-status st) "Your PDF is ready"))
                              ,(type-story! "The fox read a book. The end.")))

        ;;; For parents
        (parents parents "For parents"
                 (heading "For parents: the Parent Menu")
                 (text "The settings are in one place. QuietBook never goes online.")
                 (keys ("F10" "Parent Menu") ("Ctrl+Shift+P" "the same"))
                 (picture parents ("Name" "Littles" "No screen" "Words" "Quit")))
        (parents-kids parents "Kids"
                      (heading "A place for each kid")
                      (text "Type a name and press Add. Each kid has their own work. Click a name to switch.")
                      (picture parents ("Name" "Add")))
        (parents-littles parents "Littles Mode"
                         (heading "One room for little kids")
                         (text "Littles Mode stays in Art or Music. Esc does nothing, so they cannot get lost.")
                         (picture parents ("Littles" "Art" "Music")))
        (parents-dark parents "No-Screen Music"
                      (heading "Music with a dark screen")
                      (text "The keys still play. F1 is off in the dark. Use the Parent Menu to light it up.")
                      (picture music () ,(lambda (music) (room-music-set-no-screen! music #t)))
                      (link music))
        (parents-words parents "Family words"
                       (heading "Add your family's words")
                       (text "Put a words file on a USB stick named QUIETBOOK. README.md says how. Then press Reload.")
                       (picture parents ("Words"))
                       (link play))))))
