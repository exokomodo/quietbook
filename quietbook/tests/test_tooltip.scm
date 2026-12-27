;;; Tests for (quietbook tooltip).
(import (scheme base)
        (scheme write)
        (quietbook komodo)
        (quietbook room-art)
        (quietbook tooltip))

(define (check name got want)
  (unless (equal? got want)
    (let ((out (open-output-string)))
      (write got out)
      (display ", not " out)
      (write want out)
      (error (string-append name ": got " (get-output-string out))))))

(define under (make-tip '(100 100 200 200) "Under" "A big one." #f))
(define over (make-tip '(150 150 40 40) "Over" "A small one on top of the big one." "Tab"))
(define tips (list under over))

(define tt (make-tooltip))
(define (reset!) (set! tt (make-tooltip)))
(define (frame! dt x y . flags) ; which of button, key, and f1 are down
  (tooltip-update! tt dt tips x y (memq 'button flags) (memq 'key flags) (memq 'f1 flags)))
(define (shown) (let ((tip (tooltip-shown tt))) (and tip (tip-title tip))))
(define (rest-at! x y) (frame! 0.1 0 0) (frame! 0.1 x y) (frame! 0.5 x y))

;;; The delay

(frame! 0.1 120 120)
(frame! 5 120 120)
(check "nothing shows before the pointer moves" (shown) #f)
(frame! 0.1 0 0)
(frame! 0.1 120 120)
(frame! 0.25 120 120)
(check "too soon" (shown) #f)
(frame! 0.25 120 120)
(check "after half a second" (shown) "Under")
(frame! 0.1 123 121)
(check "a wobble is still rest" (shown) "Under")
(frame! 0.1 130 120)
(check "moving hides it" (shown) #f)
(frame! 0.25 130 120)
(frame! 0.1 140 120)
(frame! 0.25 140 120)
(check "each move starts the wait again" (shown) #f)
(rest-at! 20 20)
(check "nothing to explain" (shown) #f)

;;; Overlaps

(rest-at! 160 160)
(check "the topmost one" (shown) "Over")
(check "its edges" (map (lambda (x) (tip-title (tip-at tips x 150))) '(149 150 189 190)) '("Under" "Over" "Over" "Under"))
(check "none there" (tip-at tips 300 150) #f)

;;; Hiding

(for-each
 (lambda (flag)
   (reset!)
   (rest-at! 120 120)
   (check "shown" (shown) "Under")
   (frame! 0.1 120 120 flag)
   (check "hidden" (shown) #f)
   (frame! 5 120 120)
   (check "hidden until the pointer moves" (shown) #f)
   (rest-at! 120 120)
   (check "shown again" (shown) "Under"))
 '(button key))
(reset!)
(rest-at! 120 120)
(let drag ((x 120))
  (when (< x 180)
    (frame! 1 x 120 'button)
    (check "hidden during a drag" (shown) #f)
    (drag (+ x 20))))
(frame! 5 160 120)
(check "hidden after a drag" (shown) #f)

;;; Tables

(check "lines after the sentence stay as they are"
       (- (list-ref (tooltip-box (make-tip '(0 0 9 9) "Gate" "On.\nA   B   out\noff off off" #f) 0 0) 3)
          (list-ref (tooltip-box (make-tip '(0 0 9 9) "Gate" "On." #f) 0 0) 3))
       40)
(check "tips for targets" (map tip-title (target-tips '((0 0 9 9 top) (0 0 20 20 none) (0 0 20 20 low 1))
                                                      (lambda (action . args)
                                                        (and (not (eq? action 'none)) (list (symbol->string action) "Words." #f)))))
       '("low" "top"))

;;; Holding F1

(reset!)
(rest-at! 120 120)
(frame! 0.25 120 120 'key 'f1)
(check "a short press shows no labels" (list (shown) (tooltip-labels? tt)) '(#f #f))
(check "still down" (tooltip-tapped? tt) #f)
(frame! 0.1 120 120)
(check "a tap ends when F1 comes up" (tooltip-tapped? tt) #t)
(frame! 0.1 120 120)
(check "only once" (tooltip-tapped? tt) #f)
(frame! 0.25 120 120 'key 'f1)
(check "two short presses do not add up" (tooltip-labels? tt) #f)
(frame! 0.25 120 120 'f1)
(check "held" (tooltip-labels? tt) #t)
(tooltip-draw tt)
(frame! 0.1 200 120 'f1)
(frame! 1 200 120 'f1)
(check "labels replace the tip" (list (shown) (tooltip-labels? tt)) '(#f #t))
(frame! 0.1 0 0)
(check "released" (list (tooltip-labels? tt) (tooltip-tapped? tt)) '(#f #f))

;;; Staying on the screen

(define (on-screen? box)
  (and (<= 0 (car box)) (<= 0 (cadr box))
       (<= (+ (car box) (list-ref box 2)) (km/width)) (<= (+ (cadr box) (list-ref box 3)) (km/height))))
(define right (- (km/width) 1))
(define bottom (- (km/height) 1))
(for-each
 (lambda (corner)
   (let* ((x (car corner)) (y (cadr corner)) (box (tooltip-box over x y)))
     (check "on the screen" (on-screen? box) #t)
     (check "not under the pointer"
            (and (<= (car box) x) (< x (+ (car box) (list-ref box 2)))
                 (<= (cadr box) y) (< y (+ (cadr box) (list-ref box 3))))
            #f)))
 (list (list 0 0) (list right 0) (list 0 bottom) (list right bottom)))

(define (apart? a b)
  (or (<= (+ (car a) (list-ref a 2)) (car b)) (<= (+ (car b) (list-ref b 2)) (car a))
      (<= (+ (cadr a) (list-ref a 3)) (cadr b)) (<= (+ (cadr b) (list-ref b 3)) (cadr a))))
(define (check-labels name tips)
  (let loop ((rects (tooltip-label-rects tips)) (n 0))
    (if (pair? rects)
        (begin
          (check (string-append name ": label on the screen") (on-screen? (car rects)) #t)
          (for-each (lambda (other) (check (string-append name ": labels apart") (apart? (car rects) other) #t)) (cdr rects))
          (loop (cdr rects) (+ n 1)))
        (check (string-append name ": one label each") n (length tips)))))
(check-labels "Art" (room-art-tips (room-art-init)))
(define low-rows (map (lambda (n) (make-tip (list 20 (+ 100 (* 22 n)) 200 19) "Low" "Words." "A")) '(0 1 2 3 4 5 6 7)))
(check-labels "low rows" low-rows)
(check "each low row has its label inside" (map cadr (tooltip-label-rects low-rows))
       (map (lambda (tip) (cadr (tip-rect tip))) low-rows))
(check-labels "corners"
              (map (lambda (x y) (make-tip (list x y 10 10) "A long title" "Words." "Tab"))
                   (list 0 0 right right 0 right) (list 0 0 0 0 bottom bottom)))

(rest-at! 160 160)
(define (km-draw) (tooltip-draw tt))
