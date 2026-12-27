;;; (quietbook guide-pages) — the pages of the guide, as data. (quietbook guide) shows them.
;;;
;;; A page is (id section title part ...). Pages with the same section stay together, and the first one has the section's
;;; name as its id: it is the overview. A section is a room, or `around` or `parents`. A title fits in the contents.
;;; Each page has one picture or one live example, which gets the space that the other parts leave:
;;;   (heading text)                 one line
;;;   (text words)
;;;   (keys (key what-it-does) ...)  drawings of keys
;;;   (link id)                      a button that opens another page
;;;   (picture scene (tip-title ...) [prepare!])    a room, drawn by the room, with those of its tips as labels
;;;   (example scene goal met? [prepare!])          a small room to use. `goal` is a sentence, and `met?` takes its state.
;;; `prepare!` changes the new state of the scene before it shows. The scenes are in (quietbook guide), and in the shell.
(define-library (quietbook guide-pages)
  (export guide-pages page-id page-section page-title page-parts page-part find-page page-words page-overview?)
  (import (scheme base) (scheme char) (scheme cxr)
          (quietbook komodo) (quietbook theme) (quietbook input)
          (quietbook room-art) (quietbook room-music) (quietbook room-play) (quietbook room-write))
  (begin
    (define page-id car)
    (define page-section cadr)
    (define page-title caddr)
    (define page-parts cdddr)
    (define (page-part page kind) (assq kind (page-parts page)))
    (define (page-overview? page) (eq? (page-id page) (page-section page)))
    (define (find-page id) (assq id guide-pages))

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

        ;;; The other rooms
        (blocks blocks "Blocks"
                (heading "Blocks is for making programs")
                (text "Snap blocks together. Then press Run and watch the turtle.")
                (keys ("A" "add a block") ("F5" "run"))
                (picture blocks ("turn-right 90" "repeat" "Run" "Starter")))
        (scheme scheme "Code"
                (heading "Code is for writing programs")
                (text "Change a number in the program. Then press Run and see what happens.")
                (keys ("F5" "run") ("F3" "all functions"))
                (picture scheme ("Program" "Run" "Next" "Functions")))
        (logic logic "Logic"
               (heading "Logic has switches and lights")
               (text "Turn a switch on and see which lights come on. Then add your own.")
               (keys ("Tab" "next switch") ("Space" "turn on or off"))
               (picture logic ("Light Switch" "Play" "AND" "CLOCK")))
        (write write "Write"
               (heading "Write is for stories")
               (text "Just type. Your story is saved for you. A grown-up can turn this room on.")
               (keys ("Ctrl+S" "save now"))
               (picture write ("Paper" "Words")
                        ,(lambda (st)
                           (room-write-update! st 0 (make-sticky-input) '() '() 0 "Once there was a fox who liked to read."))))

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
