;;; (quietbook shell) — the seven rooms, the room switcher, the Parent Menu, Littles Mode, USB packs, and the guide.
;;;
;;; Rooms read the keyboard and mouse by themselves. To keep input away from the room under a menu, the shell runs it
;;; with the input that its update takes from tests: no keys and no clicks. So its music and auto-save go on. The guide
;;; stops the room instead: it does not run at all until the guide closes.
(define-library (quietbook shell)
  (export shell-init shell-update! shell-draw shell-room-state shell-tips shell-pack-words shell-guide)
  (import (scheme base) (scheme cxr) (scheme read) (scheme write)
          (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input) (quietbook profiles)
          (quietbook tooltip) (quietbook guide)
          (quietbook room-art) (quietbook room-music) (quietbook room-play) (quietbook room-blocks)
          (quietbook room-scheme) (quietbook room-logic) (quietbook room-write))
  (begin
    ;;; Rooms

    (define-record-type <room>
      (make-room name title color update! draw summary tips about quiet)
      room?
      (name room-name)
      (title room-title)
      (color room-color)
      (update! room-update!)
      (draw room-draw)
      (summary room-summary)
      (tips room-tips)
      (about room-about) ; what a kid can do there
      (quiet room-quiet)) ; the input arguments of `update!` when nothing is pressed

    (define no-typing '(() () 0 ""))

    ;; In the order of their number keys.
    (define rooms
      (list
       (make-room 'art "Art" 'accent-terracotta
                  room-art-update! room-art-draw room-art-state-summary
                  room-art-tips "Paint a picture." no-typing)
       (make-room 'music "Music" 'accent-ochre
                  room-music-update! room-music-draw room-music-state-summary
                  room-music-tips "Play notes and drums." '(()))
       (make-room 'play "Play" 'accent-sage
                  room-play-update! room-play-draw room-play-state-summary
                  room-play-tips "Type a word to see its picture." no-typing)
       (make-room 'blocks "Blocks" 'accent-sky
                  room-blocks-update! room-blocks-draw room-blocks-state-summary
                  room-blocks-tips "Snap blocks together to draw and play music." '(() 0 #f))
       (make-room 'scheme "Code" 'accent-plum
                  room-scheme-update! room-scheme-draw room-scheme-state-summary
                  room-scheme-tips "Write your own programs." no-typing)
       (make-room 'logic "Logic" 'accent-teal
                  room-logic-update! room-logic-draw room-logic-state-summary
                  room-logic-tips "Join switches and lights with wires." '(() 0 (0 0 0 0 #f #f 0)))
       (make-room 'write "Write" 'muted-ink
                  room-write-update! room-write-draw room-write-state-summary
                  room-write-tips "Write a story and keep it." no-typing)))

    ;; The last tile of the switcher, which is not a room.
    (define guide-tile (make-room 'guide "Guide" 'ink #f #f #f #f "See how everything works." #f))

    ;; The place of a room in `rooms`.
    (define (room-index name)
      (let loop ((rest rooms) (i 0))
        (if (eq? (room-name (car rest)) name) i (loop (cdr rest) (+ i 1)))))

    ;;; State

    ;; `states` is an alist from room name to state, and `desks` one from slug to the (art scheme blocks) states of each
    ;; kid seen since the start, because the work in those rooms belongs to one kid.
    ;; `selected` is a place in `rooms` while the switcher is open, and #f while it is closed.
    ;; `release` is a key that the room must not see until it is let go, or #f.
    ;; `guide` covers everything else while it is open, and `paused?` is whether it paused a program.
    ;; `blocks-seq` counts the programs that had run when the kid left Blocks, or is #f after a change of kid.
    (define-record-type <shell>
      (make-shell profiles sticky states desks room selected release switcher-held? menu-held? blocks-seq
                  new-name message scroll tooltip guide paused?)
      shell?
      (profiles profiles)
      (sticky sticky)
      (states states)
      (desks desks set-desks!)
      (room room set-room!)
      (selected selected set-selected!)
      (release release set-release!)
      (switcher-held? switcher-held? set-switcher-held!)
      (menu-held? menu-held? set-menu-held!)
      (blocks-seq blocks-seq set-blocks-seq!)
      (new-name new-name set-new-name!)
      (message message set-message!)
      (scroll scroll set-scroll!)
      (tooltip tooltip)
      (guide shell-guide)
      (paused? paused? set-paused!))

    (define (shell-room-state s name) (cdr (assq name (states s))))
    (define (set-state! s name state) (set-cdr! (assq name (states s)) state))
    (define (menu-open? s) (profiles-parent-menu-open? (profiles s)))
    (define (littles? s) (profiles-littles? (profiles s)))

    (define (new-desk slug) (list (room-art-init slug) (room-scheme-init slug) (room-blocks-init)))

    (define (shell-init)
      (let* ((config (qb/config))
             (flag (lambda (key) (cdr (assq key config))))
             (wanted (string->symbol (flag 'initial-room)))
             (p (profiles-load!)))
        (qb-apply-ui-theme!)
        (when (flag 'littles?)
          (profiles-set-littles! p #t)
          (profiles-set-littles-room! p (if (eq? wanted 'art) 'art 'music)))
        (let* ((slug (profiles-active-slug p))
               (desk (new-desk slug))
               (s (make-shell p (make-sticky-input)
                              (list (cons 'art (car desk))
                                    (cons 'music (room-music-init))
                                    (cons 'play (room-play-init))
                                    (cons 'blocks (list-ref desk 2))
                                    (cons 'scheme (cadr desk))
                                    (cons 'logic (room-logic-init slug))
                                    (cons 'write (room-write-init slug)))
                              (list (cons slug desk))
                              (if (profiles-littles? p) (profiles-littles-room p) wanted)
                              #f #f #f #f 0 "" "" 0 (make-tooltip) (make-guide (scenes p)) #f)))
          (keep-music-dark! s)
          (load-pack! s)
          (when (eq? (room s) 'play) (room-play-open! (shell-room-state s 'play)))
          s)))

    ;;; Moving between rooms

    (define (programs-run) (cdr (assq 'seq (qb/sandbox-result))))

    (define (enter! s name)
      (unless (eq? name (room s))
        (case (room s)
          ((blocks)
           (room-blocks-close-field! (shell-room-state s 'blocks))
           (room-blocks-leave! (shell-room-state s 'blocks))
           (set-blocks-seq! s (programs-run)))
          ((scheme) (room-scheme-leave! (shell-room-state s 'scheme)))
          ((write) (room-write-flush! (shell-room-state s 'write)))) ; if this fails, it tries again on the next visit
        (set-room! s name)
        (when (eq? name 'play) (room-play-open! (shell-room-state s 'play)))
        (when (and (eq? name 'blocks) (not (equal? (blocks-seq s) (programs-run)))) (rerun-blocks! s))))

    ;; Blocks shows what the sandbox did last. If that was another program, press R to run the blocks again.
    (define (rerun-blocks! s)
      (room-blocks-close-field! (shell-room-state s 'blocks))
      (room-blocks-run! (shell-room-state s 'blocks))
      (room-blocks-update! (shell-room-state s 'blocks) 0 (sticky s) '() 0 #f))

    ;; When the kid asks for it, opens the program in Blocks in Code, or the other way around.
    (define (carry-program! s)
      (let ((blocks (shell-room-state s 'blocks)) (scheme (shell-room-state s 'scheme)))
        (case (room s)
          ((blocks)
           (let ((program (room-blocks-take-program! blocks)))
             (when program
               (room-scheme-load-code! scheme (or (car program) "From Blocks") (cadr program) (list-ref program 2))
               (set-release! s 101) ; e
               (enter! s 'scheme))))
          ((scheme)
           (let ((program (room-scheme-take-program! scheme)))
             (when program
               (apply room-blocks-open! blocks program)
               (set-release! s key-f4)
               (enter! s 'blocks)))))))

    ;; If the Parent Menu has No-Screen Music on, this turns the screen dark and shows the message from its start.
    (define (keep-music-dark! s)
      (when (profiles-no-screen? (profiles s))
        (room-music-set-no-screen! (shell-room-state s 'music) #t)))

    (define (music-dark? s)
      (and (eq? (room s) 'music)
           (cdr (assq 'no-screen? (room-music-state-summary (shell-room-state s 'music))))))

    ;;; The room switcher

    (define columns 4)
    (define (room-count s) (if (profiles-write-enabled? (profiles s)) 7 6))
    (define (tile-count s) (+ (room-count s) 1)) ; the last one is the guide
    (define (tile s i) (if (< i (room-count s)) (list-ref rooms i) guide-tile))
    (define (tile-key s i) (if (< i (room-count s)) (number->string (+ i 1)) "F1"))

    (define (open-switcher! s)
      (let ((here (room-index (room s)))) (set-selected! s (if (< here (room-count s)) here 0))))

    (define (choose! s i)
      (set-selected! s #f)
      (if (< i (room-count s)) (enter! s (room-name (tile s i))) (open-guide! s)))

    (define (tile-side) (min 200 (/ (- (km/width) 32) (+ columns 0.5)) (/ (- (km/height) 32) 3)))

    ;; Returns (x y side) for a tile.
    (define (tile-place i)
      (let* ((side (tile-side)) (step (* 1.1 side)))
        (list (+ (/ (- (km/width) (- (* columns step) (* 0.1 side))) 2) (* step (modulo i columns)))
              (+ (/ (km/height) 2) (* -0.8 side) (* step (quotient i columns)))
              side)))

    (define (clicked-tile s)
      (and (km/mouse-pressed? 0)
           (let loop ((i 0))
             (and (< i (tile-count s))
                  (let ((x (- (km/mouse-x) (car (tile-place i))))
                        (y (- (km/mouse-y) (cadr (tile-place i)))))
                    (if (and (<= 0 x (tile-side)) (<= 0 y (tile-side))) i (loop (+ i 1))))))))

    (define (pressed-number s)
      (let loop ((i 0))
        (and (< i (room-count s)) (if (km/key-pressed? (+ 49 i)) i (loop (+ i 1))))))

    ;; Returns the tile that was chosen in this frame, or #f.
    (define (chosen-tile! s)
      (define (move! step)
        (let ((to (+ (selected s) step)))
          (when (< -1 to (tile-count s)) (set-selected! s to))))
      (when (km/key-pressed? key-left) (move! -1))
      (when (km/key-pressed? key-right) (move! 1))
      (when (km/key-pressed? key-up) (move! (- columns)))
      (when (km/key-pressed? key-down) (move! columns))
      (let ((number (pressed-number s)) (tile (clicked-tile s)))
        (cond (number (set-release! s (+ 49 number)) number)
              (tile tile)
              ((km/key-pressed? key-enter) (set-release! s key-enter) (selected s))
              (else #f))))

    (define (use-switcher! s)
      (let ((i (chosen-tile! s))) (when i (choose! s i))))

    (define (switcher-tips s)
      (let loop ((i 0))
        (if (= i (tile-count s))
            '()
            (let ((r (tile s i)) (place (tile-place i)))
              (cons (make-tip (list (car place) (cadr place) (tile-side) (tile-side))
                              (room-title r) (room-about r) (tile-key s i))
                    (loop (+ i 1)))))))

    ;;; USB packs

    (define (word? value) (or (symbol? value) (and (string? value) (not (string=? value "")))))
    (define max-words 500)

    ;; The family words in a pack, as the (word picture) entries that Play takes, or #f if it cannot be read. A pack is
    ;; a list of entries, or a list with one section (words entry ...). An entry is (word picture) or a bare word.
    (define (shell-pack-words text)
      (let ((pack (guard (e (#t #f)) (read (open-input-string text)))))
        (and (list? pack)
             (let* ((section (let find ((rest pack))
                               (cond ((null? rest) #f)
                                     ((and (pair? (car rest)) (eq? (caar rest) 'words)) (cdar rest))
                                     (else (find (cdr rest))))))
                    (entries (or section pack)))
               (let loop ((rest entries) (kept '()) (n 0))
                 (if (or (not (pair? rest)) (= n max-words))
                     (reverse kept)
                     (let ((entry (car rest)))
                       (if (word? (if (pair? entry) (car entry) entry))
                           (loop (cdr rest) (cons entry kept) (+ n 1))
                           (loop (cdr rest) kept n)))))))))

    ;; Returns what to tell the grown-up.
    (define (load-pack! s)
      (let* ((text (qb/load-usb-pack)) (words (and text (shell-pack-words text))))
        (cond ((not text) "No USB pack found")
              ((not words) "Could not read the USB pack")
              (else
               (room-play-merge-custom-words! (shell-room-state s 'play) words)
               (let ((n (length words)))
                 (string-append "Added " (number->string n) (if (= n 1) " family word" " family words")))))))

    ;;; The Parent Menu

    (define max-name 24)

    (define (set-menu! s open?)
      (set-selected! s #f)
      (set-new-name! s "")
      (set-message! s "")
      (unless open? (keep-music-dark! s)) ; the menu covered the message
      (profiles-set-parent-menu-open! (profiles s) open?))

    (define (save-settings! s)
      (unless (profiles-save! (profiles s)) (set-message! s "Could not save the settings")))

    (define (switch-kid! s slug)
      (if (room-write-set-profile! (shell-room-state s 'write) slug)
          (let ((desk (or (assoc slug (desks s))
                          (cons slug (new-desk slug)))))
            (unless (memq desk (desks s)) (set-desks! s (cons desk (desks s))))
            (room-blocks-leave! (shell-room-state s 'blocks))
            (room-scheme-leave! (shell-room-state s 'scheme))
            (room-logic-set-profile! (shell-room-state s 'logic) slug)
            (set-state! s 'art (cadr desk))
            (set-state! s 'scheme (list-ref desk 2))
            (set-state! s 'blocks (list-ref desk 3))
            (set-blocks-seq! s #f)
            (when (eq? (room s) 'blocks) (rerun-blocks! s))
            (profiles-switch! (profiles s) slug)
            (set-message! s (string-append "Hello, " (profiles-active-name (profiles s))))
            (save-settings! s))
          (set-message! s "Could not save the story, so nothing changed")))

    (define (add-kid! s)
      (let ((slug (profiles-add! (profiles s) (new-name s))))
        (if slug
            (begin (set-new-name! s "") (switch-kid! s slug))
            (set-message! s "Type a name first"))))

    (define unsaved-story "Could not save the story. Quit again to leave without it.")

    (define (quit! s)
      (if (or (room-write-flush! (shell-room-state s 'write)) (equal? (message s) unsaved-story))
          (qb/request-quit! #t)
          (set-message! s unsaved-story)))

    ;; The layout, which the tips share. Each row has a height and a number of columns.
    (define menu-padding 20)
    (define menu-spacing 10)
    (define menu-header 40)
    (define menu-rows
      '((who 20 1) (kids 100 1) (new-kid 32 3) (littles 32 2) (no-screen 32 1) (extras 36 2) (message 24 1) (close 40 3)))
    (define kid-columns 3)
    (define kid-height 32)

    ;; Returns (x y w h).
    (define (menu-panel)
      (let ((w (min 760 (- (km/width) 16)))
            (h (min 470 (- (km/height) 16))))
        (list (/ (- (km/width) w) 2) (/ (- (km/height) h) 2) w h)))

    (define (menu-row! name) (apply km/ui-row (cdr (assq name menu-rows))))

    ;; A place in a row of `columns` that starts at x and is w wide.
    (define (cell x y w h columns i)
      (let ((cell-w (/ (- w (* menu-spacing (- columns 1))) columns)))
        (list (+ x (* i (+ cell-w menu-spacing))) y cell-w h)))

    (define (menu-cell name i)
      (let ((panel (menu-panel)))
        (let loop ((rows menu-rows) (y (+ (cadr panel) menu-header menu-padding)))
          (let ((h (cadar rows)))
            (if (eq? (caar rows) name)
                (cell (+ (car panel) menu-padding) y (- (list-ref panel 2) (* 2 menu-padding)) h (list-ref (car rows) 2) i)
                (loop (cdr rows) (+ y h menu-spacing)))))))

    ;; The part of a tip that is between `top` and `bottom`, in a list, or an empty list.
    (define (clip-tip tip top bottom)
      (let* ((rect (tip-rect tip))
             (from (max top (cadr rect)))
             (to (min bottom (+ (cadr rect) (list-ref rect 3)))))
        (if (< from to)
            (list (make-tip (list (car rect) from (list-ref rect 2) (- to from))
                            (tip-title tip) (tip-text tip) (tip-key tip)))
            '())))

    (define (clip-tips tips top bottom) (apply append (map (lambda (tip) (clip-tip tip top bottom)) tips)))

    ;; The list of kids scrolls. Komodo keeps 4 pixels around what is in it, and 8 on the right for the scroll bar.
    (define (kid-tips s)
      (let* ((box (menu-cell 'kids 0))
             (x (car box)) (y (cadr box)) (w (list-ref box 2)) (h (list-ref box 3))
             (kids (profiles-list (profiles s)))
             (step (+ kid-height menu-spacing))
             (rows (quotient (+ (length kids) kid-columns -1) kid-columns)))
        (append
         (clip-tips
          (let loop ((kids kids) (i 0))
            (if (null? kids)
                '()
                (cons (make-tip (cell (+ x 4) (+ y 4 (- (scroll s)) (* step (quotient i kid-columns))) (- w 16)
                                      kid-height kid-columns (modulo i kid-columns))
                                (cdar kids)
                                (if (string=? (caar kids) (profiles-active-slug (profiles s)))
                                    "This kid is playing now."
                                    "Let this kid play.")
                                #f)
                      (loop (cdr kids) (+ i 1)))))
          y (+ y h))
         (if (> (- (* rows step) menu-spacing) (- h 8))
             (list (make-tip (list (+ x w -9) (+ y 2) 8 (- h 4)) "More" "Slide to see more kids." #f))
             '()))))

    (define (menu-tips s)
      (let* ((p (profiles s)) (panel (menu-panel)) (tabs (menu-cell 'littles 1)) (tab-w (/ (- (list-ref tabs 2) 2) 2)))
        (clip-tips
         (append
          (kid-tips s)
          (list
           (make-tip (menu-cell 'new-kid 1) "Name" "Type the name of a new kid." #f)
           (make-tip (menu-cell 'new-kid 2) "Add" "Make a place for the new kid." (and (not (string=? (new-name s) "")) "Enter"))
           (make-tip (menu-cell 'littles 0) "Littles"
                     (if (profiles-littles? p) "Open all the rooms again." "Keep little kids in one room.") #f)
           (make-tip (list (car tabs) (cadr tabs) tab-w (list-ref tabs 3)) "Art" "Little kids stay in Art." #f)
           (make-tip (list (+ (car tabs) tab-w 2) (cadr tabs) tab-w (list-ref tabs 3)) "Music"
                     "Little kids stay in Music." #f)
           (make-tip (menu-cell 'no-screen 0) "No screen"
                     (if (profiles-no-screen? p)
                         "Light up the screen in Music again."
                         "Music makes the screen dark, and the keys still play.")
                     #f)
           (make-tip (menu-cell 'extras 0) "Write"
                     (if (profiles-write-enabled? p) "Put away the room for stories." "Open a room for writing stories.") #f)
           (make-tip (menu-cell 'extras 1) "Words" "Get your family's words from a USB stick." #f)
           (make-tip (menu-cell 'close 0) "Close" "Go back to the room." "Esc")
           (make-tip (menu-cell 'close 1) "Guide" "See how everything works." "F1")
           (make-tip (menu-cell 'close 2) "Quit" "Save your work and leave QuietBook." #f)))
         (+ (cadr panel) menu-header) (+ (cadr panel) (list-ref panel 3)))))

    ;; A checkbox that calls `set!` and saves when it changes.
    (define (setting s id label value set!)
      (let ((now (km/ui-checkbox id label value)))
        (unless (eq? now value)
          (set! now)
          (save-settings! s))))

    (define (draw-kids s)
      (menu-row! 'kids)
      (km/ui-begin-scroll "kids" (cadr (assq 'kids menu-rows)) (scroll s))
      (km/ui-row kid-height kid-columns)
      (for-each
       (lambda (kid)
         (if (string=? (car kid) (profiles-active-slug (profiles s)))
             (let ((c (qb-palette-color 'accent-sage)))
               (km/ui-swatch (string-append "kid-" (car kid)) (cdr kid) (car c) (cadr c) (caddr c) #t))
             (when (km/ui-button (string-append "kid-" (car kid)) (cdr kid)) (switch-kid! s (car kid)))))
       (profiles-list (profiles s)))
      (set-scroll! s (km/ui-end-scroll)))

    (define (draw-menu s)
      (let ((p (profiles s)))
        (km/ui-push-theme! `((font-scale . 2) (padding . ,menu-padding) (spacing . ,menu-spacing)
                             (header-height . ,menu-header)))
        (apply km/ui-begin-panel "Parent Menu" (menu-panel))
        (menu-row! 'who)
        (km/ui-label "Who is using QuietBook?")
        (draw-kids s)
        (menu-row! 'new-kid)
        (km/ui-label "New name:")
        (let ((typed (km/ui-text-input "new-name" (new-name s))))
          (set-new-name! s (string-copy typed 0 (min max-name (string-length typed)))))
        (when (or (km/ui-button "add-kid" "Add")
                  (and (km/key-pressed? key-enter) (not (string=? (new-name s) ""))))
          (add-kid! s))
        (menu-row! 'littles)
        (setting s "littles" "Littles Mode, locked to" (profiles-littles? p)
                 (lambda (on?)
                   (profiles-set-littles! p on?)
                   (when on? (enter! s (profiles-littles-room p)))))
        (let* ((names '(art music))
               (old (if (eq? (profiles-littles-room p) 'art) 0 1))
               (now (km/ui-tabs "littles-room" '("Art" "Music") old)))
          (unless (= now old)
            (profiles-set-littles-room! p (list-ref names now))
            (when (littles? s) (enter! s (list-ref names now)))
            (save-settings! s)))
        (menu-row! 'no-screen)
        (setting s "no-screen" "No-Screen Music (screen goes dark, keys still play)" (profiles-no-screen? p)
                 (lambda (on?)
                   (profiles-set-no-screen! p on?)
                   (room-music-set-no-screen! (shell-room-state s 'music) on?)))
        (menu-row! 'extras)
        (setting s "write-room" "Write Room" (profiles-write-enabled? p)
                 (lambda (on?)
                   (profiles-set-write-enabled! p on?)
                   (when (and (not on?) (eq? (room s) 'write)) (enter! s 'art))))
        (when (km/ui-button "reload-pack" "Reload USB Pack") (set-message! s (load-pack! s)))
        (menu-row! 'message)
        (km/ui-label (message s))
        (menu-row! 'close)
        (when (km/ui-button "close-menu" "Close Menu") (set-menu! s #f))
        (when (km/ui-button "open-guide" "Guide") (open-guide! s))
        (when (km/ui-button "quit" "Quit QuietBook") (quit! s))
        (km/ui-end-panel)
        (km/ui-pop-theme!)))

    ;;; The guide

    ;; The rooms that a kid can go to now.
    (define (open-rooms s)
      (if (littles? s)
          (list (room s))
          (let loop ((i (- (room-count s) 1)) (names '()))
            (if (< i 0) names (loop (- i 1) (cons (room-name (list-ref rooms i)) names))))))

    ;; Opens at the room, or from the Parent Menu at the pages for parents. The menu is still there afterwards.
    ;; Or opens at `page`, if there is one.
    ;; ponytail: a story that is not saved yet stays so until the guide closes.
    (define (open-guide! s . page)
      (set-selected! s #f)
      (let ((plays? (lambda (key alist) (cdr (assq key alist)))))
        (when (or (plays? 'playing? (qb/sandbox-playback)) (plays? 'pending? (qb/sandbox-result)))
          (qb/sandbox-playback-set! 'pause)
          (set-paused! s #t)))
      (qb/hush!)
      (guide-open! (shell-guide s)
                   (cond ((and (pair? page) (car page)))
                         ((and (menu-open? s) (not (littles? s))) 'parents)
                         (else (room s)))
                   (and (littles? s) (list (room s))) (open-rooms s)))

    ;; The page about the error that shows in the room, or #f.
    (define (page-about-error s)
      (case (room s)
        ((blocks) (room-blocks-help (shell-room-state s 'blocks)))
        ((scheme) (room-scheme-help (shell-room-state s 'scheme)))
        (else #f)))

    ;; Whether the kid clicked an error in this frame, once.
    (define (error-clicked! s)
      (case (room s)
        ((blocks) (room-blocks-take-help! (shell-room-state s 'blocks)))
        ((scheme) (room-scheme-take-help! (shell-room-state s 'scheme)))
        (else #f)))

    (define (close-guide! s)
      (guide-close! (shell-guide s))
      (room-logic-refresh! (shell-room-state s 'logic))
      (qb/hush!)
      (when (paused? s)
        (set-paused! s #f)
        (qb/sandbox-playback-set! 'resume)))

    (define (use-guide! s dt)
      (let ((menu-key? (and (not (menu-held? s)) (menu-keys? km/key-pressed?)))
            (action (guide-update! (shell-guide s) dt)))
        (set-menu-held! s (or (km/key-down? key-f10) (km/key-down? 112)))
        (set-switcher-held! s (switcher-key-down?))
        (cond (menu-key?
               (close-guide! s)
               (set-release! s 112)
               (unless (menu-open? s) (set-menu! s #t)))
              ((eq? action 'close)
               (close-guide! s)
               (set-release! s key-escape))
              (action ; (go room)
               (close-guide! s)
               (when (menu-open? s) (set-menu! s #f))
               (set-release! s key-f6)
               (enter! s (cadr action)))
              ((tooltip-tapped? (tooltip s)) (close-guide! s)))))

    (define (help-clicked?)
      (and (km/mouse-pressed? 0) (tip-at (list (guide-help-tip)) (km/mouse-x) (km/mouse-y)) #t))

    ;; The guide's pictures of the switcher and the Parent Menu, with a shell that has no rooms and nobody's settings.
    (define (empty-shell p)
      (make-shell p (make-sticky-input) '() '() 'art 0 #f #f #f 0 "" "" 0 (make-tooltip) #f #f))

    ;; The state of the first one is (name-of-the-tile-chosen . shell).
    (define (scenes p)
      (list
       (make-scene 'rooms 1024 640
                   (lambda () (cons #f (empty-shell p)))
                   (lambda (state dt sticky)
                     (let ((s (cdr state)))
                       (if (selected s)
                           (let ((i (chosen-tile! s)))
                             (when i
                               (set-car! state (room-name (tile s i)))
                               (set-room! s (tile s i))
                               (set-selected! s #f)))
                           (when (switcher-key-pressed?) (set-selected! s 0)))))
                   (lambda (state)
                     (apply km/clear (qb-palette-color 'canvas-bg))
                     (if (selected (cdr state)) (draw-switcher (cdr state)) (draw-arrival (room (cdr state)))))
                   (lambda (state) (switcher-tips (cdr state)))
                   (lambda (state) #f))
       (make-scene 'parents 1024 640
                   (lambda ()
                     (let ((s (empty-shell (profiles-new)))) (set-selected! s #f) s))
                   (lambda (s dt sticky) #f)
                   (lambda (s) (apply km/clear (qb-palette-color 'canvas-bg)) (draw-menu s))
                   menu-tips
                   (lambda (s) #f))))

    ;; What the small switcher shows after a tile is chosen.
    (define (draw-arrival r)
      (let ((middle (/ (km/width) 2)))
        (qb-draw-room-header (room-title r) "" "~: rooms")
        (qb-draw-centered (room-title r) middle (* 0.4 (km/height)) 10 (qb-palette-color (room-color r)))
        (qb-draw-centered (room-about r) middle (* 0.6 (km/height)) 3 (qb-palette-color 'ink))))

    ;;; One frame

    (define (menu-keys? pressed?)
      (or (pressed? key-f10)
          (and (= (km/mods) (+ mod-ctrl mod-shift)) (pressed? 112)))) ; p

    (define (switcher-key-down?) (or (km/key-down? key-escape) (km/key-down? 96) (km/key-down? 126)))

    ;; Opens, uses, and closes the menus. Komodo reports a key held with Ctrl or Alt as pressed again and again, so a key
    ;; that was already down last time does not count.
    (define (use-menus! s)
      (let ((menu-key? (and (not (menu-held? s)) (menu-keys? km/key-pressed?)))
            (switcher-key? (and (not (switcher-held? s)) (switcher-key-pressed?))))
        (set-menu-held! s (or (km/key-down? key-f10) (km/key-down? 112)))
        (set-switcher-held! s (switcher-key-down?))
        (cond (menu-key?
               (set-release! s 112)
               (set-menu! s (not (menu-open? s))))
              ;; ` can be part of a name, so only Esc closes this one.
              ((menu-open? s) (when (and switcher-key? (km/key-pressed? key-escape)) (set-menu! s #f)))
              ((littles? s) #f)
              ((selected s) (if switcher-key? (set-selected! s #f) (use-switcher! s)))
              ;; Esc closes the suggestions or the Functions panel first.
              ((and switcher-key? (eq? (room s) 'scheme)
                    (let ((st (shell-room-state s 'scheme)))
                      (or (room-scheme-close-suggestions! st) (room-scheme-close-functions! st))))
               #t)
              ;; Esc closes the instrument picker first.
              ((and switcher-key? (eq? (room s) 'music) (room-music-close-picker! (shell-room-state s 'music))) #t)
              ;; Esc closes an open slot first. A ` can be part of what is typed there.
              ((and switcher-key? (eq? (room s) 'blocks) (room-blocks-editing? (shell-room-state s 'blocks)))
               (when (km/key-pressed? key-escape) (room-blocks-close-field! (shell-room-state s 'blocks))))
              ;; Logic closes its name field and its Program panel on Esc by itself. A ` can be part of a name.
              ((and switcher-key? (eq? (room s) 'logic) (room-logic-editing? (shell-room-state s 'logic))) #t)
              (switcher-key? (open-switcher! s)))))

    (define (summary-text summary)
      (if (string? summary)
          summary
          (let ((out (open-output-string)))
            (write summary out)
            (get-output-string out))))

    (define (publish! s)
      (let ((r (list-ref rooms (room-index (room s)))) (p (profiles s)))
        (km/set-state! "room" (symbol->string (room s)))
        (km/set-state! "profile" (profiles-active-slug p))
        (km/set-state! "littles" (profiles-littles? p))
        (km/set-state! "write-enabled" (profiles-write-enabled? p))
        (let ((page (guide-page-id (shell-guide s)))) (km/set-state! "guide" (and page (symbol->string page))))
        (km/set-state! "frame" (km/frame))
        (km/set-state! "room-summary" (summary-text ((room-summary r) (shell-room-state s (room s)))))))

    ;; The tips for what is on screen now. An open menu covers those of the room.
    (define (shell-tips s)
      (cond ((guide-open? (shell-guide s)) (guide-tips (shell-guide s)))
            ((menu-open? s) (menu-tips s))
            ((selected s) (switcher-tips s))
            ((music-dark? s) '())
            (else (append ((room-tips (list-ref rooms (room-index (room s)))) (shell-room-state s (room s)))
                          (list (guide-help-tip))))))

    (define (shell-update! s dt)
      (if (guide-open? (shell-guide s)) (use-guide! s dt) (use-room! s dt))
      (tooltip-update! (tooltip s) dt (shell-tips s))
      (publish! s))

    (define (use-room! s dt)
      (sticky-input-update! (sticky s))
      (let* ((covered? (or (menu-open? s) (selected s)))
             ;; A dark screen stays dark, because a grown-up wants it so. The Parent Menu still opens the guide there.
             (help? (and (or covered? (not (music-dark? s)))
                         (or (tooltip-tapped? (tooltip s)) (and (not covered?) (help-clicked?))))))
        (unless help? (use-menus! s))
        (when (and (release s) (not (km/key-down? (release s)))
                   (not (km/key-pressed? (release s))))
          (set-release! s #f))
        (if help?
            (open-guide! s (and (not covered?) (page-about-error s)))
            (let* ((r (list-ref rooms (room-index (room s))))
                   (quiet? (or covered? (menu-open? s) (selected s) (release s))))
              (unless (guide-open? (shell-guide s)) ; its tile was chosen
                (apply (room-update! r) (shell-room-state s (room s)) dt (sticky s) (if quiet? (room-quiet r) '()))))))
      (carry-program! s)
      (let ((page (error-clicked! s))) (when page (open-guide! s page))))

    ;;; Drawing

    (define (dim-room) (apply km/rect 0 0 (km/width) (km/height) '(246 241 231 215)))

    (define (draw-tile s i)
      (let* ((r (tile s i))
             (place (tile-place i))
             (x (car place))
             (y (cadr place))
             (side (list-ref place 2))
             (middle (+ x (/ side 2)))
             (chosen? (= i (selected s))))
        (apply km/rect x y side side (qb-palette-color 'panel-bg))
        (apply km/rect x y side (* 0.08 side) (qb-palette-color (room-color r)))
        (apply km/rect-lines x y side side (if chosen? 4 1) (qb-palette-color (if chosen? 'ink 'panel-border)))
        (qb-draw-centered (tile-key s i) middle (+ y (* 0.24 side)) (/ side 22) (qb-palette-color (room-color r)))
        (qb-draw-centered (room-title r) middle (+ y (* 0.72 side)) (/ side 60) (qb-palette-color 'ink))))

    (define (draw-switcher s)
      (dim-room)
      (qb-draw-centered "Where to?" (/ (km/width) 2) (- (cadr (tile-place 0)) (* 0.4 (tile-side))) (/ (tile-side) 45)
                        (qb-palette-color 'ink))
      (let loop ((i 0))
        (when (< i (tile-count s))
          (draw-tile s i)
          (loop (+ i 1)))))

    (define (shell-draw s)
      (if (guide-open? (shell-guide s)) (guide-draw (shell-guide s)) (draw-room s))
      (tooltip-draw (tooltip s)))

    (define (draw-room s)
      (if (eq? (room s) 'art) ; it hides the preview of the next mark under a menu
          (room-art-draw (shell-room-state s 'art) (or (menu-open? s) (selected s)))
          ((room-draw (list-ref rooms (room-index (room s)))) (shell-room-state s (room s))))
      (when (and (sticky-shift-armed? (sticky s)) (not (music-dark? s)))
        (qb-draw-pill (- (km/width) 100) 100 84 28 "SHIFT" (qb-palette-color 'accent-teal) (qb-palette-color 'canvas-bg)))
      (cond ((menu-open? s) (dim-room) (draw-menu s))
            ((selected s) (draw-switcher s))))))
