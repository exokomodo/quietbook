;;; (quietbook logic-programs) — programs for the 16-Bit Computer: what a word means, the built-in ones, and the file format.
;;;
;;; The layout of a word, from the wires of preset-16bit-computer. PROG-ROM's output pins are the bits of the word at the
;;; program counter.
;;;   bits 0 to 11   the number: the second input (P, G, and O gates) of the low 12 bits. The high 4 bits get 0.
;;;   bit 12         stop: through ~HALT, it holds the clock back from the counter and the answer, so the word does nothing.
;;;   bit 13         start fresh: through ~USE_A, the first input is 0 instead of the last answer (ACC).
;;;   bits 14 and 15 the operation, the select pins of the ALU's MUX4: 0 add, 1 and, 2 or, 3 xor.
;;; The counter has 4 bits, so a program has 16 words, and word 0 comes after word 15.
(define-library (quietbook logic-programs)
  (export program-size word-operations word-op word-uses-last? word-number make-word word-meaning
          built-in-programs program-words program->text text->program)
  (import (scheme base) (scheme read) (scheme write))
  (begin
    (define program-size 16)
    (define word-operations '(add and or xor stop))

    (define (bits word place count) (modulo (quotient word (expt 2 place)) (expt 2 count)))

    (define (word-op word)
      (if (= (bits word 12 1) 1) 'stop (list-ref word-operations (bits word 14 2))))
    (define (word-uses-last? word) (= (bits word 13 1) 0))
    (define (word-number word) (bits word 0 12))

    ;; A stop is always the same word, because its other parts would do nothing.
    (define (make-word op uses-last? number)
      (if (eq? op 'stop)
          4096
          (+ (* 16384 (- (length word-operations) (length (memq op word-operations))))
             (if uses-last? 0 8192)
             number)))

    (define (word-meaning word)
      (let ((number (number->string (word-number word))) (op (word-op word)))
        (cond ((eq? op 'stop) "stop")
              ((not (word-uses-last? word)) (string-append "start with " (if (eq? op 'and) "0" number)))
              (else (string-append (case op
                                     ((add) "add ")
                                     ((and) "keep the bits of ")
                                     ((or) "turn on bits of ")
                                     (else "flip the bits of "))
                                   number)))))

    (define (start-with n) (make-word 'add #f n))
    (define (add n) (make-word 'add #t n))
    (define stop (make-word 'stop #t 0))

    ;; (name words). The rest of the 16 words are 0. Count Up and Light Pattern never stop.
    (define built-in-programs
      (list (list "Demo" '(#x2005 #x000A #x80F0 #x0001 #xC155 #x400F #x0FFF #x1000)) ; the one in preset-16bit-computer
            (list "Count Up" (make-list program-size (add 1)))
            (list "Add Two Numbers" (list (start-with 7) (add 5) stop))
            (list "Doubling" (append (list (start-with 1)) (map add '(1 2 4 8 16 32 64 128 256 512 1024 2048)) (list stop)))
            (list "Light Pattern" (map start-with '(1 2 4 8 16 32 64 128 256 128 64 32 16 8 4 2)))))

    ;; All 16 words.
    (define (program-words words) (append words (make-list (- program-size (length words)) 0)))

    ;;; Files: (logic-program 1 (word ...)), with 16 words. The 1 is the version.

    (define max-text 1000) ; characters

    (define (program->text words)
      (let ((out (open-output-string)))
        (write (list 'logic-program 1 words) out)
        (get-output-string out)))

    (define (word? value) (and (exact-integer? value) (<= 0 value 65535)))
    (define (words? values)
      (and (list? values) (= (length values) program-size)
           (let loop ((rest values)) (or (null? rest) (and (word? (car rest)) (loop (cdr rest)))))))

    ;; The words, or #f if the text is not a program.
    (define (text->program text)
      (let ((value (and (<= (string-length text) max-text)
                        (guard (e (#t #f)) (read (open-input-string text))))))
        (and (list? value) (= (length value) 3) (eq? (car value) 'logic-program) (eqv? (cadr value) 1)
             (words? (list-ref value 2))
             (list-ref value 2))))))
