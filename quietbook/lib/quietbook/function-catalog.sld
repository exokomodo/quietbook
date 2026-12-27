;;; (quietbook function-catalog) — the one list of the functions kids can use, for the Code room's Functions panel and
;;; for (quietbook scheme-syntax). A new sandbox native needs an entry here; qb_shell.test.c checks that, and runs every
;;; example.
(define-library (quietbook function-catalog)
  (export function-categories function-catalog make-function-entry
          function-name function-aliases function-category function-args function-about function-example
          function-call function-find function-search function-values instrument-values)
  (import (scheme base) (scheme char) (quietbook host))
  (begin
    ;; `args` are the names of the arguments, as strings that go into a call as they are. `about` is one sentence that a
    ;; 7-year-old can follow. `example` is a short program, or #f for a function the kid made.
    (define-record-type <function-entry>
      (make-function-entry name aliases category args about example)
      function-entry?
      (name function-name)
      (aliases function-aliases)
      (category function-category)
      (args function-args)
      (about function-about)
      (example function-example))

    (define function-categories
      '("Draw" "Sound" "Repeat and choose" "Numbers" "Words and lists" "Circuits"))

    (define (entry category)
      (lambda (name aliases args about . lines)
        (make-function-entry name aliases category args about
                             (apply string-append (car lines)
                                    (map (lambda (line) (string-append "\n" line)) (cdr lines))))))

    (define draw (entry "Draw"))
    (define sound (entry "Sound"))
    (define choose (entry "Repeat and choose"))
    (define numbers (entry "Numbers"))
    (define words (entry "Words and lists"))
    (define circuits (entry "Circuits"))

    (define function-catalog
      (list
       (draw "forward" '("fd") '("steps") "Moves the turtle ahead and draws a line behind it."
             "(forward 50)")
       (draw "backward" '("bk") '("steps") "Moves the turtle back without turning it around."
             "(backward 50)")
       (draw "turn-right" '("rt" "right") '("degrees") "Turns the turtle to its right, and 90 makes a square corner."
             "(forward 50)" "(turn-right 90)" "(forward 50)")
       (draw "turn-left" '("lt" "left") '("degrees") "Turns the turtle to its left, and 90 makes a square corner."
             "(forward 50)" "(turn-left 90)" "(forward 50)")
       (draw "color" '() '("name") "Picks the color that the turtle draws with."
             "(color \"coral\")" "(dot 30)")
       (draw "pen-up" '("pu") '() "Lifts the pen, so the turtle moves without drawing."
             "(forward 20)" "(pen-up)" "(forward 20)" "(pen-down)" "(forward 20)")
       (draw "pen-down" '("pd") '() "Puts the pen back down, so the turtle draws again."
             "(pen-up)" "(forward 40)" "(pen-down)" "(forward 40)")
       (draw "home" '() '() "Takes the turtle back to the middle, facing up."
             "(turn-right 45)" "(forward 60)" "(home)")
       (draw "goto" '() '("across" "down") "Moves the turtle to a place you choose, counted from the middle."
             "(goto 60 40)" "(goto 60 -40)" "(home)")
       (draw "dot" '() '("size") "Draws a filled-in circle where the turtle is."
             "(dot 30)")
       (draw "circle" '() '("size") "Draws a round line with the turtle in the middle."
             "(circle 30)" "(circle 50)")
       (draw "clear" '() '() "Wipes the drawing away and leaves the turtle where it is."
             "(forward 50)" "(clear)" "(dot 10)")

       (sound "note" '() '("name" "beats") "Plays a note, such as c4, for some beats, on an instrument if you add one."
              "(note 'c4 1)" "(note 'e4 1 'flute)" "(note 'g4 2 'guitar)")
       (sound "drum" '() '("name") "Plays a drum, such as a kick, bongo, tom, clap, or cowbell."
              "(drum 'bongo)")
       (sound "say" '() '("words") "Says your words out loud."
              "(say \"Hello, turtle!\")")

       (choose "repeat" '() '("times" "(lambda () steps)") "Does the same steps again and again."
               "(repeat 4" "  (lambda ()" "    (forward 50)" "    (turn-right 90)))")
       (choose "draw" '() '() "Runs again and again to make a moving picture, once you define it."
               "(define size 0)" "(define (draw)" "  (set! size (modulo (+ size 1) 100))" "  (circle size))")
       (choose "lambda" '() '("(name)" "steps") "Wraps up some steps, so that they can be used later."
               "(for-each" "  (lambda (size) (circle size))" "  (list 10 20 30))")
       (choose "if" '() '("question" "yes" "no") "Does one thing when the answer is yes, and another when it is no."
               "(if (> 5 3)" "    (color \"teal\")" "    (color \"coral\"))" "(dot 30)")
       (choose "when" '() '("question" "steps") "Does the steps only when the answer is yes."
               "(when (> 5 3)" "  (dot 30))")
       (choose "unless" '() '("question" "steps") "Does the steps only when the answer is no."
               "(unless (> 3 5)" "  (dot 30))")
       (choose "cond" '() '("(question answer)" "(else answer)")
               "Asks questions one by one, and uses the first answer that fits."
               "(define size 7)" "(cond ((< size 5) \"small\")" "      ((< size 10) \"medium\")" "      (else \"big\"))")
       (choose "and" '() '("this" "that") "Says yes when every part is true."
               "(and (< 1 2) (< 2 3))")
       (choose "or" '() '("this" "that") "Says yes when at least one part is true."
               "(or (< 5 2) (< 2 3))")
       (choose "not" '() '("this") "Turns yes into no, and no into yes."
               "(not (< 5 2))")

       (numbers "+" '() '("a" "b") "Adds numbers together."
                "(+ 2 3)")
       (numbers "-" '() '("a" "b") "Takes the second number away from the first."
                "(- 7 4)")
       (numbers "*" '() '("a" "b") "Multiplies numbers, so 3 times 4 is 12."
                "(* 3 4)")
       (numbers "/" '() '("a" "b") "Shares the first number into equal parts."
                "(/ 12 3)")
       (numbers "=" '() '("a" "b") "Asks if two numbers are the same."
                "(= 4 (+ 2 2))")
       (numbers "<" '() '("a" "b") "Asks if the first number is smaller."
                "(< 3 5)")
       (numbers ">" '() '("a" "b") "Asks if the first number is bigger."
                "(> 3 5)")
       (numbers "<=" '() '("a" "b") "Asks if the first number is smaller or the same."
                "(<= 5 5)")
       (numbers ">=" '() '("a" "b") "Asks if the first number is bigger or the same."
                "(>= 5 5)")
       (numbers "random-between" '() '("low" "high") "Picks a whole number for you, from low to high."
                "(circle (random-between 10 60))")

       (words "define" '() '("name" "value") "Gives a name to a number, some words, or your own steps."
              "(define (box size)" "  (repeat 4" "    (lambda () (forward size) (turn-right 90))))"
              "(box 40)")
       (words "set!" '() '("name" "value") "Changes what a name stands for."
              "(define size 10)" "(circle size)" "(set! size 40)" "(circle size)")
       (words "let" '() '("((name value))" "steps") "Gives something a name for just a few steps."
              "(let ((size 40))" "  (circle size)" "  (forward size))")
       (words "display" '() '("thing") "Prints words or numbers under the drawing."
              "(display \"I am \")" "(display (+ 3 4))")
       (words "list" '() '("first" "second") "Puts things together in a list."
              "(list \"cat\" \"dog\" \"fish\")")
       (words "for-each" '() '("(lambda (thing) steps)" "things") "Does the steps once for each thing in a list."
              "(for-each" "  (lambda (size) (circle size))" "  (list 10 20 30))")
       (words "map" '() '("(lambda (thing) answer)" "things") "Makes a new list by changing each thing in a list."
              "(map (lambda (n) (* n 2))" "     (list 1 2 3))")
       (words "vector" '() '("first" "second") "Puts things in a row of numbered spots that starts at 0."
              "(vector \"teal\" \"coral\" \"gold\")")
       (words "vector-ref" '() '("vector" "spot") "Gets the thing at a numbered spot, where the first spot is 0."
              "(define pets (vector \"cat\" \"dog\"))" "(vector-ref pets 1)")

       (circuits "gate-reset!" '() '() "Takes every gate away, so that you can start again."
                 "(gate-add \"AND\" 0 0)" "(gate-reset!)" "(gate-count)")
       (circuits "gate-add" '() '("kind" "across" "down") "Adds a gate, such as AND or LED, and tells you its number."
                 "(gate-add \"AND\" 100 50)")
       (circuits "gate-wire" '() '("from" "to" "input") "Joins one gate to input 0 or 1 of another gate."
                 "(define a (gate-add \"INPUT\" 0 0))" "(define light (gate-add \"LED\" 100 0))"
                 "(gate-wire a light 0)" "(gate-set a #t)" "(gate-tick)")
       (circuits "gate-set" '() '("gate" "on") "Turns an INPUT gate on with #t, or off with #f."
                 "(define a (gate-add \"INPUT\" 0 0))" "(gate-set a #t)" "(gate-out a)")
       (circuits "gate-tick" '() '("times") "Lets the signals move along the wires."
                 "(define a (gate-add \"INPUT\" 0 0))" "(define flip (gate-add \"NOT\" 100 0))"
                 "(gate-wire a flip 0)" "(gate-tick 4)" "(gate-out flip)")
       (circuits "gate-out" '() '("gate") "Tells you if a gate is on, with #t, or off, with #f."
                 "(define a (gate-add \"INPUT\" 0 0))" "(gate-out a)")
       (circuits "gate-count" '() '() "Counts the gates you have."
                 "(gate-add \"AND\" 0 0)" "(gate-add \"OR\" 0 80)" "(gate-count)")))

    ;; The functions whose first argument is one of a few names, as (function quote-char value ...). `quote-char` is how to
    ;; write the values: " for a string, or ' for a symbol. qb_sandbox.c takes more: hex colors, and other octaves.
    (define function-values
      (let ((in-octaves (lambda (letters)
                          (apply append
                                 (map (lambda (octave) (map (lambda (letter) (string-append letter octave)) letters))
                                      '("4" "5" "3"))))))
        (list
         '("color" #\" "teal" "coral" "plum" "gold" "rose" "olive" "sage" "sky" "ochre" "terracotta" "indigo" "ink" "paper")
         (cons "note" (cons #\' (append (in-octaves '("c" "d" "e" "f" "g" "a" "b"))
                                        (in-octaves '("c#" "d#" "f#" "g#" "a#")))))
         (cons "drum" (cons #\' (qb/drums)))
         '("gate-add" #\" "INPUT" "LED" "AND" "OR" "NOT" "XOR" "NAND" "CLOCK" "DFF"))))

    ;; The same for the third argument of `note`.
    (define instrument-values (cons "note" (cons #\' (apply append (map cdr (qb/instruments))))))

    ;; A call with the argument names where the arguments go, such as "(forward steps)".
    (define (function-call entry)
      (string-append "(" (function-name entry)
                     (apply string-append (map (lambda (arg) (string-append " " arg)) (function-args entry)))
                     ")"))

    ;; The entry in the catalog with this name or alias, or #f.
    (define (function-find name)
      (let loop ((entries function-catalog))
        (cond ((null? entries) #f)
              ((or (string=? name (function-name (car entries))) (member name (function-aliases (car entries)))) (car entries))
              (else (loop (cdr entries))))))

    ;; Where `part` starts in `text`, or #f.
    (define (index-of text part)
      (let ((n (string-length part)))
        (let loop ((i 0))
          (cond ((> (+ i n) (string-length text)) #f)
                ((string=? part (string-copy text i (+ i n))) i)
                (else (loop (+ i 1)))))))

    ;; How well an entry fits: 0 for the start of one of its names, 1 for another part of a name, 2 for a part of what it
    ;; does, or #f.
    (define (rank entry query)
      (let ((places (map (lambda (name) (index-of (string-downcase name) query))
                         (cons (function-name entry) (function-aliases entry)))))
        (cond ((memv 0 places) 0)
              ((let loop ((places places)) (and (pair? places) (or (car places) (loop (cdr places))))) 1)
              ((index-of (string-downcase (function-about entry)) query) 2)
              (else #f))))

    ;; The entries that fit `query`, best first.
    (define (function-search entries query)
      (let* ((query (string-downcase query))
             (ranked (map (lambda (entry) (cons (rank entry query) entry)) entries)))
        (define (ranked-as n)
          (let loop ((rest ranked))
            (cond ((null? rest) '())
                  ((eqv? n (car (car rest))) (cons (cdr (car rest)) (loop (cdr rest))))
                  (else (loop (cdr rest))))))
        (append (ranked-as 0) (ranked-as 1) (ranked-as 2))))))
