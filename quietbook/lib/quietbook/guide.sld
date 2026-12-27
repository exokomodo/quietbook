;;; (quietbook guide) — shows the pages of (quietbook guide-pages), with real rooms drawn small on them.
;;;
;;; A scene is what a page can show. Its state is new each time a page opens, so nothing here can reach a kid's work. It
;;; runs in a view (qb/view-begin!), where the screen is as big as the scene says and nothing can be saved. A picture
;;; takes no keys and no clicks. A live example gets the keys and the mouse, except for the keys of the guide: F1, F3 to F6,
;;; Esc, PgUp, PgDn, and anything with Alt. Saving in one only looks like it. Programs run in a sandbox that is not the
;;; kid's.
(define-library (quietbook guide)
  (export make-scene make-guide guide-open? guide-open! guide-close! guide-update! guide-draw guide-tips guide-help-tip
          guide-page-id guide-state guide-goal-met? guide-find guide-problems
          guide-example-rect guide-example-size)
  (import (scheme base) (scheme char) (scheme cxr)
          (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input) (quietbook tooltip)
          (quietbook guide-pages) (quietbook guide-gates) (quietbook function-catalog) (only (quietbook playback) wrap)
          (quietbook room-art) (quietbook room-music) (quietbook room-play) (quietbook room-blocks)
          (quietbook room-scheme) (quietbook room-logic) (quietbook room-write))
  (begin
    ;;; Scenes

    ;; The size of its screen on a picture, and what a room has: (make), (update! state dt sticky), (draw state), and
    ;; (tips state). `escape!` is given the state when Esc is pressed, and returns whether it used the key.
    (define-record-type <scene>
      (make-scene name width height make update! draw tips escape!)
      scene?
      (name scene-name)
      (width scene-width)
      (height scene-height)
      (make scene-make)
      (update! scene-update!)
      (draw scene-draw)
      (tips scene-tips)
      (escape! scene-escape!))

    (define (no-escape state) #f)

    ;; A live example is small, so that its words are easy to read.
    (define example-width 900)
    (define example-height 562)
    ;; Some scenes have rows that would touch there.
    (define (example-size name) (if (memq name '(blocks computer)) '(1184 . 740) (cons example-width example-height)))

    ;; No kid has this profile, so a room that loads saved work starts empty.
    (define nobody "shared")

    (define (art-with-tips)
      (let ((tooltip (make-tooltip)))
        ;; The second part tells whether a tip shows.
        (cons (cons (room-art-init nobody) tooltip)
              (lambda () (and (or (tooltip-shown tooltip) (tooltip-labels? tooltip)) #t)))))

    (define room-scenes
      (list
       (make-scene 'art 1024 640 (lambda () (room-art-init nobody)) room-art-update! room-art-draw room-art-tips no-escape)
       (make-scene 'tips example-width example-height art-with-tips
                   (lambda (state dt sticky)
                     (room-art-update! (caar state) dt sticky)
                     (tooltip-update! (cdar state) dt (room-art-tips (caar state))))
                   (lambda (state) (room-art-draw (caar state)) (tooltip-draw (cdar state)))
                   (lambda (state) '())
                   no-escape)
       (make-scene 'music 1024 640 room-music-init room-music-update! room-music-draw room-music-tips
                   room-music-close-picker!)
       (make-scene 'play 1024 640 room-play-init room-play-update! room-play-draw room-play-tips no-escape)
       (make-scene 'blocks 1280 800 room-blocks-init room-blocks-update! room-blocks-draw room-blocks-tips
                   room-blocks-close-field!)
       (make-scene 'scheme 1280 800 (lambda () (room-scheme-init nobody))
                   room-scheme-update! room-scheme-draw room-scheme-tips
                   (lambda (st) (or (room-scheme-close-suggestions! st) (room-scheme-close-functions! st))))
       (make-scene 'logic 1280 800 (lambda () (room-logic-init nobody))
                   room-logic-update! room-logic-draw room-logic-tips room-logic-editing?) ; it closes its fields itself
       (make-scene 'computer 1280 800 (lambda () (room-logic-init nobody))
                   room-logic-update! room-logic-draw room-logic-tips room-logic-editing?)
       (make-scene 'gate example-width example-height (lambda () (gate-table-init nobody))
                   gate-table-update! gate-table-draw (lambda (t) '())
                   (lambda (t) (room-logic-editing? (gate-table-logic t))))
       (make-scene 'write 1024 640 (lambda () (room-write-init nobody))
                   room-write-update! room-write-draw room-write-tips no-escape)))

    ;;; State

    ;; `page` is on screen while the guide is open, and #f otherwise. `sections` are the ones to show, or #f for all, and
    ;; `rooms` the ones that "Try it in the room" may open. `state` belongs to the page's scene, and `met?` is whether
    ;; its goal was met. `query` is what is typed in the search box, `picked` the place of the result that Enter opens,
    ;; and `finding?` whether the box has the keys. `release` is a key that an example must not see until it is let go.
    (define-record-type <guide>
      (new-guide scenes page sections rooms state met? query picked finding? release sticky)
      guide?
      (scenes scenes)
      (page page set-page!)
      (sections sections set-sections!)
      (rooms rooms set-rooms!)
      (state guide-state set-state!)
      (met? guide-goal-met? set-met!)
      (query query set-query!)
      (picked picked set-picked!)
      (finding? finding? set-finding!)
      (release release set-release!)
      (sticky sticky set-sticky!))

    ;; `more-scenes` are the ones that only the shell can make.
    (define (make-guide more-scenes)
      (new-guide (append more-scenes room-scenes) #f #f '() #f #f "" 0 #f #f #f))

    (define (guide-open? g) (and (page g) #t))
    (define (guide-page-id g) (and (page g) (page-id (page g))))

    (define (find-scene g name)
      (let loop ((rest (scenes g)))
        (cond ((null? rest) #f)
              ((eq? (scene-name (car rest)) name) (car rest))
              (else (loop (cdr rest))))))

    (define (shown? g page) (or (not (sections g)) (memq (page-section page) (sections g))))
    (define (keep keep? items)
      (cond ((null? items) '())
            ((keep? (car items)) (cons (car items) (keep keep? (cdr items))))
            (else (keep keep? (cdr items)))))
    (define (pages g) (keep (lambda (page) (shown? g page)) guide-pages))

    (define (visual page) (or (page-part page 'example) (page-part page 'picture)))
    (define (live? page) (and (page-part page 'example) #t))
    (define (page-scene g page) (find-scene g (cadr (visual page))))

    ;; The size of the screen in the scene.
    (define (view-size g page)
      (let ((scene (page-scene g page)))
        (if (live? page)
            (example-size (scene-name scene))
            (cons (scene-width scene) (scene-height scene)))))

    ;; Calls `do!` with a view in `rect`.
    (define (in-view rect size live? do!)
      (qb/view-begin! (car rect) (cadr rect) (caddr rect) (cadddr rect) (car size) (cdr size) live?)
      (let ((result (do!)))
        (qb/view-end!)
        result))

    (define (start-over! g)
      (let* ((p (page g)) (part (visual p)) (size (view-size g p))
             (prepare (if (live? p)
                          (and (pair? (cddddr part)) (car (cddddr part)))
                          (and (pair? (cdddr part)) (cadddr part)))))
        (set-met! g #f)
        (set-sticky! g (make-sticky-input))
        ;; A room looks at the size of the screen when it starts.
        (in-view (list 0 0 (car size) (cdr size)) size #f
                 (lambda ()
                   (qb/sandbox-reset!)
                   (set-state! g ((scene-make (page-scene g p))))
                   (when prepare (prepare (guide-state g)))))))
    (define (cddddr items) (cdr (cdddr items)))

    (define (go! g page)
      (set-page! g page)
      (set-query! g "")
      (set-picked! g 0)
      (set-finding! g #f)
      (start-over! g))

    (define (guide-open! g id sections rooms)
      (set-sections! g sections)
      (set-rooms! g rooms)
      (set-release! g #f)
      (go! g (find-page id)))

    (define (guide-close! g)
      (set-page! g #f)
      (set-state! g #f))

    ;; The page `step` pages away, or #f.
    (define (neighbor g step)
      (let loop ((rest (pages g)) (before #f))
        (cond ((null? rest) #f)
              ((eq? (car rest) (page g)) (if (< step 0) before (and (pair? (cdr rest)) (cadr rest))))
              (else (loop (cdr rest) (car rest))))))
    (define (turn! g step)
      (let ((to (neighbor g step))) (when to (go! g to))))

    ;; Whether "Try it in the room" has a room to open.
    (define (room-to-try g) (let ((room (section-room (page-section (page g))))) (and (memq room (rooms g)) room)))

    ;;; Search

    (define max-query 16)

    (define (split-words text)
      (let loop ((chars (reverse (string->list text))) (word '()) (words '()))
        (let ((ended (if (null? word) words (cons (list->string word) words))))
          (cond ((null? chars) ended)
                ((char=? (car chars) #\space) (loop (cdr chars) '() ended))
                (else (loop (cdr chars) (cons (char-downcase (car chars)) word) words))))))

    (define (contains? text part)
      (let ((n (string-length part)))
        (let loop ((i 0))
          (and (<= (+ i n) (string-length text))
               (or (string=? (string-copy text i (+ i n)) part) (loop (+ i 1)))))))

    (define (search-text page)
      (string-downcase
       (apply string-append
              (map (lambda (words) (string-append words " "))
                   (append (list (page-title page))
                           (page-words page)
                           (let ((part (page-part page 'functions)))
                             (if part
                                 (apply append
                                        (map (lambda (entry)
                                               (cons (function-name entry)
                                                     (append (function-aliases entry) (list (function-about entry)))))
                                             (category-entries (cadr part))))
                                 '()))
                           (apply append (cdr (or (page-part page 'keys) '(keys)))))))))

    ;; The pages that have every word of `text` in them, with those that have it in their title first.
    (define (guide-find g text)
      (let* ((words (split-words text))
             (has-all? (lambda (text)
                         (let loop ((words words)) (or (null? words) (and (contains? text (car words)) (loop (cdr words)))))))
             (titled? (lambda (page) (has-all? (string-downcase (page-title page))))))
        (append (keep titled? (pages g))
                (keep (lambda (page) (and (not (titled? page)) (has-all? (search-text page)))) (pages g)))))

    ;;; Layout

    (define bar-height 48) ; at the top
    (define foot-height 52)
    (define contents-width 264)
    (define row-height 28)
    (define pad 24)

    (define (text-width text scale) (* scale (max 0 (- (* 6 (string-length text)) 1))))
    (define (text-left) (+ contents-width pad))
    (define (text-space) (- (km/width) (text-left) pad))
    (define (rows-of text) (wrap text (quotient (text-space) 18)))

    ;; The names of the functions in a category, in rows.
    (define (name-rows category)
      (let ((names (map function-name (category-entries category))))
        (wrap (apply string-append (car names) (map (lambda (name) (string-append "  " name)) (cdr names)))
              (quotient (text-space) 12))))

    ;; The height of a part, or #f for the one that gets the rest.
    (define (part-height part)
      (case (car part)
        ((heading) 42)
        ((text) (+ 12 (* 28 (length (rows-of (cadr part))))))
        ((keys) 52)
        ((functions) (+ 8 (* 22 (length (name-rows (cadr part))))))
        ((link) 44)
        (else #f)))

    (define (shown-parts g)
      (keep (lambda (part) (or (not (eq? (car part) 'link)) (shown? g (find-page (cadr part))))) (page-parts (page g))))

    ;; A list of (part y height).
    (define (layout g)
      (let* ((parts (shown-parts g))
             (top (+ bar-height 18))
             (fixed (apply + (map (lambda (part) (or (part-height part) 0)) parts)))
             (rest (- (km/height) foot-height 10 top fixed)))
        (let loop ((parts parts) (y top))
          (if (null? parts)
              '()
              (let ((h (or (part-height (car parts)) rest)))
                (cons (list (car parts) y h) (loop (cdr parts) (+ y h))))))))

    (define goal-height 44)

    ;; Where the scene goes, as (x y w h).
    (define (scene-rect g)
      (let* ((size (view-size g (page g)))
             (place (assq (visual (page g)) (layout g)))
             (above (if (live? (page g)) goal-height 0))
             (top (+ (cadr place) above))
             (space (- (caddr place) above 8))
             (scale (min (/ (text-space) (car size)) (/ space (cdr size))))
             (w (exact (floor (* scale (car size)))))
             (h (exact (floor (* scale (cdr size))))))
        (list (exact (floor (+ (text-left) (/ (- (text-space) w) 2)))) top w h)))
    (define (guide-example-rect g) (and (live? (page g)) (scene-rect g)))
    (define (guide-example-size g) (and (live? (page g)) (view-size g (page g))))

    ;; A button is as wide as its label with its key after it.
    (define (button-width label key) (+ 20 (* 12 (string-length label)) (if key (+ 16 (* 12 (string-length key))) 0)))

    ;; What the contents list: (page . indent) for the results of a search, or for every section and the pages of the open
    ;; one.
    (define (contents g)
      (if (string=? (query g) "")
          (let ((section (page-section (page g))))
            (map (lambda (page) (cons page (if (page-overview? page) 0 12)))
                 (keep (lambda (page) (or (page-overview? page) (eq? (page-section page) section))) (pages g))))
          (let* ((found (guide-find g (query g)))
                 (space (quotient (- (km/height) contents-top) row-height)))
            (map (lambda (page) (cons page 0)) (take found space)))))
    (define contents-top 100)
    (define (take items n) (if (or (null? items) (= n 0)) '() (cons (car items) (take (cdr items) (- n 1)))))

    ;; Everything to click, as (x y w h action argument ...).
    (define (targets g)
      (let* ((h 32)
             (close-w (button-width "Close" "Esc"))
             (read-w (button-width "Read to me" "F5"))
             (close-x (- (km/width) 8 close-w))
             (foot-y (- (km/height) foot-height -8))
             (back-w (button-width "Back" "PgUp"))
             (next-w (button-width "Next" "PgDn"))
             (try-w (button-width "Try it in the room" "F6"))
             (over-w (button-width "Start over" "F4")))
        (append
         (list (list close-x 8 close-w h 'close)
               (list (- close-x 8 read-w) 8 read-w h 'read)
               (list 8 56 (- contents-width 16) h 'find))
         (let loop ((rows (contents g)) (y contents-top) (i 0))
           (if (null? rows)
               '()
               (cons (list 8 y (- contents-width 16) (- row-height 1) 'page (caar rows) (cdar rows) i)
                     (loop (cdr rows) (+ y row-height) (+ i 1)))))
         (if (neighbor g -1) (list (list (text-left) foot-y back-w h 'back)) '())
         (if (neighbor g 1) (list (list (+ (text-left) back-w 8) foot-y next-w h 'next)) '())
         (if (room-to-try g) (list (list (- (km/width) pad try-w) foot-y try-w h 'try)) '())
         (apply append
                (map (lambda (place)
                       (case (caar place)
                         ((example)
                          (list (list (- (km/width) pad over-w) (+ (cadr place) 2) over-w h 'over)))
                         ((link)
                          (let ((page (find-page (cadar place))))
                            (list (list (text-left) (+ (cadr place) 4) (button-width (link-label page) #f) h 'link page))))
                         (else '())))
                     (layout g))))))
    (define (link-label page) (string-append "Look at: " (page-title page)))

    (define (target-at g x y)
      (let loop ((rest (targets g)))
        (cond ((null? rest) #f)
              ((let ((t (car rest)))
                 (and (<= (car t) x) (< x (+ (car t) (caddr t))) (<= (cadr t) y) (< y (+ (cadr t) (cadddr t)))))
               (car rest))
              (else (loop (cdr rest))))))

    ;; The tip for the "?" in the header of a room.
    (define (guide-help-tip) (make-tip (qb-help-rect) "Guide" "See how everything works." "F1"))

    (define (guide-tips g)
      (target-tips
       (reverse (targets g)) ; none of them overlap
       (lambda (action . args)
         (case action
           ((close) '("Close" "Go back to what you were doing." "Esc"))
           ((read) '("Read to me" "Hear the words on this page." "F5"))
           ((find) '("Find" "Type a word to find a page about it." "F3"))
           ((back) '("Back" "See the page before this one." "PgUp"))
           ((next) '("Next" "See the page after this one." "PgDn"))
           ((try) '("Try it" "Close the guide and open this room." "F6"))
           ((over) '("Start over" "Make this small room new again." "F4"))
           (else #f))))) ; a page has its name on it

    ;;; One frame

    (define (read-to-me g)
      (qb/speak! (apply string-append (map (lambda (words) (string-append words " ")) (page-words (page g))))))

    ;; Returns (go room) for the shell, `close`, or #f.
    (define (act! g action args)
      (case action
        ((close) 'close)
        ((try) (and (room-to-try g) (list 'go (room-to-try g))))
        (else
         (case action
           ((read) (read-to-me g))
           ((find) (set-finding! g #t))
           ((page link) (qb/hush!) (go! g (car args)))
           ((back) (qb/hush!) (turn! g -1))
           ((next) (qb/hush!) (turn! g 1))
           ((over) (when (live? (page g)) (start-over! g))))
         #f)))

    (define (typed) (list->string (keep (lambda (ch) (char<=? #\space ch #\~)) (string->list (qb/text-input)))))

    (define (type-query! g)
      (let ((old (query g)))
        (when (and (km/key-pressed? key-backspace) (not (string=? old "")))
          (set-query! g (string-copy old 0 (- (string-length old) 1))))
        (let ((new (string-append (query g) (typed))))
          (set-query! g (string-copy new 0 (min max-query (string-length new)))))
        (unless (string=? old (query g)) (set-picked! g 0)))
      (unless (string=? (query g) "")
        (let ((last (- (length (contents g)) 1)))
          (when (km/key-pressed? key-down) (set-picked! g (max 0 (min last (+ (picked g) 1)))))
          (when (km/key-pressed? key-up) (set-picked! g (max 0 (- (picked g) 1))))
          (when (and (km/key-pressed? key-enter) (>= last 0))
            (set-release! g key-enter)
            (go! g (car (list-ref (contents g) (picked g))))))))

    ;; Runs the example. A frame without keys for it still moves its loops along.
    (define (run-example! g dt keys?)
      (let ((scene (page-scene g (page g))) (state (guide-state g)) (goal (list-ref (visual (page g)) 3)))
        (in-view (scene-rect g) (view-size g (page g)) keys?
                 (lambda ()
                   (sticky-input-update! (sticky g))
                   ((scene-update! scene) state dt (sticky g))
                   ;; What the sandbox holds belongs to the example only once its own program ran.
                   (when (and (not (cdr (assq 'pending? (qb/sandbox-result)))) (goal state)) (set-met! g #t))))))

    ;; Call once per frame while the guide is open, but not in the frame that opens it. Returns what the shell must do:
    ;; `close`, (go room), or #f.
    (define (guide-update! g dt)
      (when (and (release g) (not (km/key-down? (release g))) (not (km/key-pressed? (release g))))
        (set-release! g #f))
      (let* ((before (page g))
             (target (and (km/mouse-pressed? 0) (target-at g (km/mouse-x) (km/mouse-y))))
             (key (lambda (code action) (and (km/key-pressed? code) action)))
             (action (or (and target (list-ref target 4))
                         (key key-pgup 'back) (key key-pgdn 'next) (key key-f3 'find) (key key-f4 'over)
                         (key key-f5 'read) (key key-f6 'try)
                         ;; An example uses the arrows itself.
                         (and (not (live? (page g))) (not (finding? g))
                              (or (key key-left 'back) (key key-right 'next)))
                         (and (km/key-pressed? key-escape)
                              (not (and (live? (page g)) ((scene-escape! (page-scene g (page g))) (guide-state g))))
                              'close))))
        ;; A press anywhere else, or F3 again, gives the keys back to the page.
        (cond ((and (km/mouse-pressed? 0) (not (eq? action 'find))) (set-finding! g #f))
              ((and (finding? g) (km/key-pressed? key-f3) (not target)) (set-finding! g #f) (set-query! g "") (set! action #f)))
        (let ((result (and action (act! g action (if target (list-tail target 5) '())))))
          (when (and (finding? g) (not action)) (type-query! g))
          (when (and (not result) (live? (page g)) (eq? before (page g)))
            (run-example! g dt (and (not action) (not (finding? g)) (not (release g))
                                    (or (<= (km/mods) mod-shift) (= (km/mods) mod-ctrl)))))
          result)))

    ;;; Checking

    ;; What is wrong with the pages at this size of the screen, as a list of strings. Leaves the guide closed.
    (define (guide-problems g)
      (define found '())
      (define (expect ok? . words) (unless ok? (set! found (cons (apply string-append words) found))))
      (for-each
       (lambda (p)
         (define (say ok? . words) (apply expect ok? (symbol->string (page-id p)) ": " words))
         (say (= 1 (length (keep (lambda (part) (memq (car part) '(picture example))) (page-parts p)))) "needs one picture or example")
         (say (find-page (page-section p)) "no such section")
         (say (<= (+ 28 (text-width (page-title p) 2) (if (page-overview? p) 0 12)) contents-width) "title is too long")
         (say (< (apply + (map (lambda (words) (+ 1 (string-length words))) (page-words p))) 256) "too long to read to a kid")
         (for-each (lambda (part)
                     (case (car part)
                       ((heading) (say (<= (text-width (cadr part) 4) (text-space)) "heading is too wide"))
                       ((keys) (say (<= (apply + (map key-width (cdr part))) (text-space)) "keys are too wide"))
                       ((link) (say (find-page (cadr part)) "link goes nowhere"))
                       ((picture example) (say (find-scene g (cadr part)) "there is no such scene"))))
                   (page-parts p))
         (when (and (visual p) (page-scene g p))
           (guide-open! g (page-id p) #f '(art music play blocks scheme logic write))
           (let ((rect (scene-rect g)))
             (say (>= (caddr rect) (* 0.55 (text-space))) "leaves no room for its picture")
             (if (live? p)
                 (say (<= (+ 40 (text-width (caddr (visual p)) 2) 12 (button-width "Start over" "F4")) (text-space))
                      "goal is too wide")
                 (let ((names (map tip-title (label-tips g rect))))
                   (for-each (lambda (name) (say (member name names) "no tip called " name)) (caddr (visual p))))))
           (for-each (lambda (t)
                       (say (and (>= (car t) 0) (<= (+ (car t) (caddr t)) (km/width))
                                 (>= (cadr t) 0) (<= (+ (cadr t) (cadddr t)) (km/height)))
                            "a button is off the screen"))
                     (targets g))
           (guide-close! g)))
       guide-pages)
      (reverse found))

    ;;; Drawing

    (define (color name) (qb-palette-color name))
    (define (draw-text text x y scale name) (apply km/text text x y scale (color name)))

    (define (draw-button rect label key fill)
      (let ((x (car rect)) (y (cadr rect)) (w (caddr rect)) (h (cadddr rect)))
        (apply km/rect x y w h (color fill))
        (draw-text label (+ x 10) (+ y 9) 2 'canvas-bg)
        (when key
          (let ((key-x (+ x 18 (* 12 (string-length label)))))
            (apply km/rect key-x (+ y 6) (+ 6 (* 12 (string-length key))) 20 (color 'canvas-bg))
            (draw-text key (+ key-x 4) (+ y 9) 2 'ink)))))

    (define (draw-target g x y w h action . args)
      (let ((rect (list x y w h)))
        (case action
          ((close) (draw-button rect "Close" "Esc" 'muted-ink))
          ((read) (draw-button rect "Read to me" "F5" 'accent-plum))
          ((back) (draw-button rect "Back" "PgUp" 'accent-teal))
          ((next) (draw-button rect "Next" "PgDn" 'accent-teal))
          ((try) (draw-button rect "Try it in the room" "F6" 'accent-terracotta))
          ((over) (draw-button rect "Start over" "F4" 'muted-ink))
          ((link) (draw-button rect (link-label (car args)) #f 'accent-sky))
          ((find)
           (if (finding? g)
               (qb-draw-text-field x y w h (query g) (string-length (query g)) #f)
               (begin
                 (apply km/rect x y w h (color 'canvas-bg))
                 (apply km/rect-lines x y w h 1 (color 'panel-border))
                 (draw-text (if (string=? (query g) "") "Find (F3)" (query g)) (+ x 8) (+ y 9) 2 'muted-ink))))
          ((page) (draw-row g rect (car args) (cadr args) (caddr args))))))

    (define section-colors
      '((art . accent-terracotta) (music . accent-ochre) (play . accent-sage) (blocks . accent-sky) (scheme . accent-plum)
        (logic . accent-teal) (write . muted-ink) (around . accent-teal) (parents . ink)))

    (define (draw-row g rect p indent i)
      (let ((x (car rect)) (y (cadr rect)) (w (caddr rect)) (h (cadddr rect)))
        (when (if (string=? (query g) "") (eq? p (page g)) (= i (picked g)))
          (apply km/rect x y w h (color 'canvas-bg))
          (apply km/rect-lines x y w h 2 (color 'ink)))
        (apply km/rect (+ x 4 indent) (+ y 5) 6 (- h 10) (color (cdr (assq (section-room (page-section p)) section-colors))))
        (draw-text (page-title p) (+ x 16 indent) (+ y 7) 2 'ink)))

    ;; A key cap with what it does after it.
    (define (cap-width key) (+ 24 (text-width (car key) 2)))
    (define (key-width key) (+ (cap-width key) 8 (* 12 (string-length (cadr key))) 16))
    (define (draw-keys keys y)
      (let loop ((keys keys) (x (text-left)))
        (when (pair? keys)
          (let ((w (cap-width (car keys))))
            (apply km/rect x y w 38 (color 'panel-border))
            (apply km/rect (+ x 2) (+ y 1) (- w 4) 31 (color 'canvas-bg))
            (apply km/rect-lines x y w 38 2 (color 'ink))
            (draw-text (caar keys) (+ x 12) (+ y 10) 2 'ink)
            (draw-text (cadar keys) (+ x w 8) (+ y 12) 2 'muted-ink)
            (loop (cdr keys) (+ x (key-width (car keys))))))))

    (define (draw-frame rect name)
      (apply km/rect-lines (- (car rect) 2) (- (cadr rect) 2) (+ (caddr rect) 4) (+ (cadddr rect) 4) 2 (color name)))

    (define (draw-scene g rect)
      (in-view rect (view-size g (page g)) #f (lambda () ((scene-draw (page-scene g (page g))) (guide-state g)))))

    ;; The tips that name parts of the picture, as places in it at its size on the page.
    (define (label-tips g rect)
      (let* ((names (caddr (visual (page g))))
             (size (view-size g (page g)))
             (scale (/ (caddr rect) (car size)))
             (tips (in-view rect size #f
                            (lambda () (append ((scene-tips (page-scene g (page g))) (guide-state g)) (list (guide-help-tip)))))))
        (let loop ((names names) (labels '()))
          (if (null? names)
              (reverse labels)
              (let ((named (keep (lambda (tip) (string=? (tip-title tip) (car names))) tips)))
                (loop (cdr names)
                      (if (null? named)
                          labels
                          (cons (make-tip (map (lambda (n) (* scale n)) (tip-rect (car named)))
                                          (tip-title (car named)) (tip-text (car named)) (tip-key (car named)))
                                labels))))))))

    (define (draw-picture g rect)
      (draw-frame rect 'ink)
      (draw-scene g rect)
      ;; The labels are as big as other words on the page, and stay inside of the picture.
      (let ((labels (label-tips g rect)))
        (in-view rect (cons (caddr rect) (cadddr rect)) #f (lambda () (tooltip-draw-labels labels)))))

    ;; A circle to fill, and a check mark in it once the goal is met.
    (define (draw-goal g y)
      (let ((met? (guide-goal-met? g)) (x (text-left)))
        (apply km/circle (+ x 15) (+ y 17) 14 (color (if met? 'accent-sage 'canvas-bg)))
        (apply km/circle-lines (+ x 15) (+ y 17) 14 2 (color 'ink))
        (when met?
          (apply km/line (+ x 8) (+ y 17) (+ x 13) (+ y 23) 4 (color 'canvas-bg))
          (apply km/line (+ x 13) (+ y 23) (+ x 23) (+ y 10) 4 (color 'canvas-bg)))
        (draw-text (if met? "You did it! Keep playing if you like." (caddr (visual (page g)))) (+ x 40) (+ y 10) 2 'ink)))

    (define (draw-part g part y)
      (case (car part)
        ((heading) (draw-text (cadr part) (text-left) y 4 'ink))
        ((text)
         (let loop ((rows (rows-of (cadr part))) (y y))
           (when (pair? rows)
             (draw-text (car rows) (text-left) y 3 'ink)
             (loop (cdr rows) (+ y 28)))))
        ((keys) (draw-keys (cdr part) y))
        ((functions)
         (let loop ((rows (name-rows (cadr part))) (y (+ y 2)))
           (when (pair? rows)
             (draw-text (car rows) (text-left) y 2 'accent-plum)
             (loop (cdr rows) (+ y 22)))))
        ((picture) (draw-picture g (scene-rect g)))
        ((example)
         (draw-goal g y)
         (let ((rect (scene-rect g)))
           (draw-frame rect (if (finding? g) 'panel-border 'accent-teal))
           (draw-scene g rect)))))

    (define (guide-draw g)
      (apply km/clear (color 'canvas-bg))
      (apply km/rect 0 0 contents-width (km/height) (color 'panel-bg))
      (apply km/rect 0 0 (km/width) bar-height (color 'panel-bg))
      (apply km/rect 0 (- bar-height 1) (km/width) 1 (color 'panel-border))
      (draw-text "Guide" 16 13 3 'ink)
      (for-each (lambda (place) (draw-part g (car place) (cadr place))) (layout g))
      (for-each (lambda (target) (apply draw-target g target)) (targets g))
      (when (null? (contents g))
        (draw-text "No page has that." 20 (+ contents-top 8) 2 'muted-ink)
        (draw-text "Try another word." 20 (+ contents-top 32) 2 'muted-ink)))))
