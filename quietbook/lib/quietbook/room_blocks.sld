;;; (quietbook room-blocks) — snap blocks together, watch the Scheme they make, and run it.
;;;
;;; Everything that can be clicked is a target, (x y width height action argument ...), with one of these actions:
;;;   (palette type) (block row) (else row body) (slot row slot-path) (nudge direction)
;;;   (run) (pause) (next) (speed name) (starter) (view) (graduate) (code-line n)
;;;   (field) (choose n), while a slot is open for editing
;;;   (help), on the note about an error
;;; Clicks and drawing both use the list of targets, so they always agree.
;;;
;;; A condition slot has points at its ends and holds a question. A value slot is round and holds a number. Text and
;;; choice slots are round too, and no block from the palette goes in them.
(define-library (quietbook room-blocks)
  (export room-blocks-init room-blocks-update! room-blocks-draw room-blocks-state-summary room-blocks-tips
          room-blocks-take-program! room-blocks-open! room-blocks-blocks room-blocks-code room-blocks-targets
          room-blocks-history-cursor room-blocks-history-count
          room-blocks-player room-blocks-highlight room-blocks-run! room-blocks-leave!
          room-blocks-help room-blocks-take-help!
          room-blocks-dragging? room-blocks-drop-target room-blocks-editing? room-blocks-close-field!)
  (import (scheme base)
          (quietbook host) (quietbook komodo) (quietbook theme) (quietbook input) (quietbook history)
          (quietbook blocks-compiler) (quietbook scheme-syntax) (quietbook function-catalog) (quietbook playback)
          (quietbook tooltip))
  (begin
    (define max-steps 200)
    ;; The compiler, the evaluator, and the drawing all recurse, so a kid leaning on Enter must not nest without end.
    (define max-blocks 120)
    (define max-depth 8)
    (define max-slot-depth 4) ; expressions in one slot
    (define drag-threshold-sq 36) ; 6 px squared
    (define max-text 60) ; characters that can be typed in a slot
    (define max-digits 12) ; the same for a number
    (define message-seconds 3)

    ;; A program as it came from the Code room. While a program still has these blocks, this is its text. Never changed
    ;; after it is made.
    (define-record-type <source>
      (make-source title blocks text row index)
      source?
      (title source-title)
      (blocks source-blocks)
      (text source-text)
      (row source-row) ; the block that was selected for the cursor, which was at character `index`
      (index source-index))

    ;; One step of history. Never changed after it is made.
    (define-record-type <program>
      (make-program starter blocks selected source)
      program?
      (starter program-starter) ; its place in (block-starters)
      (blocks program-blocks)
      (selected program-selected) ; a row of (block-flatten blocks), or 0 when there are none
      (source program-source)) ; or #f

    (define (untouched? program)
      (let ((source (program-source program))) (and source (equal? (source-blocks source) (program-blocks program)))))

    ;; Returns two values: the program's code, and which part of it each block is; see compile-blocks.
    (define (program-code program)
      (let ((blocks (program-blocks program)))
        (if (untouched? program)
            (let ((text (source-text (program-source program)))) (values text (text-spans text blocks)))
            (compile-blocks blocks))))

    ;; What is being typed or picked for the selected slot. Never changed after it is made.
    (define-record-type <field>
      (make-field kind text at all? choices)
      field?
      (kind field-kind) ; number, text, or choice
      (text field-text)
      (at field-at) ; the character that the caret is before, or the place of the highlighted choice
      (all? field-all?) ; whether all of the text is selected
      (choices field-choices))

    ;; `rows`, `lines`, `categories`, `code`, `code-lines`, `code-tokens`, and `spans` are cached in show!
    ;; so idle frames never re-flatten, re-compile, or re-tokenize.
    (define-record-type <room>
      (make-room history starter rows lines categories code code-lines code-tokens spans
                 selected slot field message message-time scroll focus palette view player lit run? handoff shared help?
                 drag-kind drag-payload drag-click drag-start-x drag-start-y drag-x drag-y drag-active? drag-drop)
      room?
      (history history)
      (starter starter set-starter!)
      (rows rows set-rows!)
      (lines lines set-lines!) ; see make-lines
      (categories categories set-categories!) ; the palette, as in block-palette-categories
      (code room-blocks-code set-code!)
      (code-lines code-lines set-code-lines!)
      (code-tokens code-tokens set-code-tokens!)
      (spans spans set-spans!) ; which part of the code each block is; see text-spans
      (selected selected set-selected!)
      (slot slot set-slot!) ; the slot path of the selected slot of the selected block, or #f
      (field room-blocks-editing? set-field!) ; a field for the selected slot while it is open, or #f
      (message message set-message!) ; a short tip, or #f
      (message-time message-time set-message-time!)
      (scroll scroll set-scroll!) ; the first line that shows
      (focus focus set-focus!)
      (palette palette set-palette!) ; the highlighted place in (palette-types room)
      (view view set-view!)
      (player room-blocks-player)
      (lit room-blocks-highlight set-lit!) ; the path of the block that is running, or that failed, or #f
      (run? run? set-run!) ; whether to run at the end of this frame, or `paused` to start paused at the first step
      (handoff handoff set-handoff!)
      (shared shared set-shared!) ; the last text that went to or came from the Code room, or #f
      (help? help? set-help!) ; whether the kid clicked the note about an error
      ;; none, palette with a type, stack with a block's path, or slot with (path slot-path kind contents)
      (drag-kind drag-kind set-drag-kind!)
      (drag-payload drag-payload set-drag-payload!)
      (drag-click drag-click set-drag-click!) ; the action to take if this turns out to be a click
      (drag-start-x drag-start-x set-drag-start-x!)
      (drag-start-y drag-start-y set-drag-start-y!)
      (drag-x drag-x set-drag-x!)
      (drag-y drag-y set-drag-y!)
      (drag-active? drag-active? set-drag-active?!)
      (drag-drop drag-drop set-drag-drop!))

    (define (starter-program n) (make-program n (list-ref (list-ref (block-starters) n) 2) 0 #f))

    ;; The first program runs on the first update, so that there is something to look at. It is the first starter, or
    ;; the blocks in the argument.
    (define (room-blocks-init . blocks)
      (let* ((program (if (pair? blocks) (make-program 0 (car blocks) 0 #f) (starter-program 0)))
             (room (make-room (history-new program max-steps) 0 '() '() '() "" '() '() '()
                              0 #f #f #f 0 0 'stack 0 'split (make-player 'medium) #f #t #f #f #f
                              'none #f #f 0 0 0 0 #f #f)))
        (show! room program)
        room))

    (define (room-blocks-blocks room) (program-blocks (history-current (history room))))
    (define (room-blocks-history-cursor room) (history-cursor (history room)))
    (define (room-blocks-history-count room) (history-count (history room)))
    (define (room-blocks-dragging? room) (drag-active? room))
    (define (room-blocks-drop-target room) (drag-drop room))
    (define (starter-name room)
      (let ((source (program-source (history-current (history room)))))
        (or (and source (source-title source)) (car (list-ref (block-starters) (starter room))))))
    (define (clamp n low high) (max low (min high n)))

    (define (cancel-drag! room)
      (set-drag-kind! room 'none)
      (set-drag-payload! room #f)
      (set-drag-click! room #f)
      (set-drag-start-x! room 0)
      (set-drag-start-y! room 0)
      (set-drag-x! room 0)
      (set-drag-y! room 0)
      (set-drag-active?! room #f)
      (set-drag-drop! room #f))

    (define (split-lines text)
      (let loop ((chars (string->list text)) (line '()) (lines '()))
        (cond ((null? chars) (reverse (if (null? line) lines (cons (list->string (reverse line)) lines))))
              ((char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) lines)))
              (else (loop (cdr chars) (cons (car chars) line) lines)))))

    ;;; What blocks say

    ;; Places the parts of a node, from block-parts, on one line. Returns a list of
    ;;   (text x width level string)
    ;;   (slot x width level slot-path kind contents)
    ;; where what is in a slot comes after it, one level deeper. x and width are in units of the text's scale, and a
    ;; character takes 6.
    (define slot-end 7)
    (define (lay-out parts node)
      (define items '()) ; last one first
      (define (place! parts node path x level) ; returns where they end
        (let loop ((parts parts) (x x))
          (if (null? parts)
              (- x 5)
              (let ((part (car parts)))
                (if (string? part)
                    (let ((width (* 6 (string-length part))))
                      (set! items (cons (list 'text x width level part) items))
                      (loop (cdr parts) (+ x width 5)))
                    (let* ((contents (list-ref node (car part)))
                           (slot-path (append path (list (car part))))
                           (before items))
                      (set! items '())
                      (let ((end (+ (place! (slot-parts contents) contents slot-path (+ x slot-end) (+ level 1))
                                    slot-end)))
                        (set! items
                              (append items
                                      (list (list 'slot x (- end x) level slot-path (cadr part) contents))
                                      before))
                        (loop (cdr parts) (+ end 5)))))))))
      (place! parts node '() 0 0)
      (reverse items))

    (define (items-width items) (apply max 1 (map (lambda (item) (+ (cadr item) (list-ref item 2))) items)))

    (define (parts-of node path gate-table)
      (if (memq (car node) '(gate-add gate-wire gate-set if-gate))
          (list (block-display-label node path gate-table))
          (block-parts node)))

    ;; What the stack shows from top to bottom, as (row path depth node body items). body is 0 for a block itself.
    ;; Before each body but a block's first there is a line for the gap that it goes in, and body is its number.
    (define (make-lines blocks)
      (define gate-table (blocks-gate-table blocks))
      (define lines '()) ; last one first
      (define row -1)
      (define (line! . line) (set! lines (cons line lines)))
      (let walk ((blocks blocks) (prefix '()) (depth 0))
        (let loop ((rest blocks) (position 0))
          (when (pair? rest)
            (let ((node (car rest)) (path (append prefix (list position))))
              (set! row (+ row 1))
              (line! row path depth node 0 (lay-out (parts-of node path gate-table) node))
              (let body-loop ((bodies (block-bodies node)) (body 0) (row row))
                (when (pair? bodies)
                  (when (> body 0)
                    (line! row path depth node body
                           (lay-out (if (eq? (car node) 'cond) (slot-parts (list-ref node (+ 1 (* 2 body)))) '("else"))
                                    (list-ref node 1))))
                  (walk (car bodies) (append path (list body)) (+ depth 1))
                  (body-loop (cdr bodies) (+ body 1) row)))
              (loop (cdr rest) (+ position 1))))))
      (reverse lines))

    ;; The line of a block.
    (define (row->line room row)
      (let loop ((lines (lines room)) (n 0))
        (cond ((null? lines) 0)
              ((= (car (car lines)) row) n)
              (else (loop (cdr lines) (+ n 1))))))

    ;; The slots of the selected block as (slot-path kind contents), from left to right, each before those inside it.
    (define (selected-slots room)
      (if (null? (rows room))
          '()
          (let loop ((items (list-ref (list-ref (lines room) (row->line room (selected room))) 5)))
            (cond ((null? items) '())
                  ((eq? (car (car items)) 'slot) (cons (list-tail (car items) 4) (loop (cdr items))))
                  (else (loop (cdr items)))))))

    (define (selected-contents room)
      (blocks-slot-ref (room-blocks-blocks room) (selected room) (slot room)))

    ;; How many expressions are inside each other, counting this one.
    (define (nesting contents)
      (if (pair? contents) (+ 1 (apply max 0 (map nesting (cdr contents)))) 0))

    (define (fits-in-slot? contents slot-path)
      (or (not (pair? contents))
          (<= (+ (- (length slot-path) 1) (nesting contents)) max-slot-depth)))

    ;;; Editing

    (define (show! room program)
      (call-with-values
       (lambda () (program-code program))
       (lambda (code spans) (show-code! room program code spans))))

    (define (show-code! room program code spans)
      (let ((blocks (program-blocks program)) (lines (split-lines code)))
        (unless (string=? code (room-blocks-code room)) ; the steps are of a program that is gone
          (player-halt! (room-blocks-player room))
          (set-lit! room #f))
        (set-starter! room (program-starter program))
        (set-rows! room (block-flatten blocks))
        (set-lines! room (make-lines blocks))
        (set-categories! room (palette-for blocks))
        (set-palette! room (min (palette room) (- (length (palette-types room)) 1)))
        (set-code! room code)
        (set-code-lines! room lines)
        (set-code-tokens! room (scheme-tokenize-lines lines))
        (set-spans! room spans)
        (cancel-drag! room)
        (select! room (program-selected program))))

    ;; Where a block starts in the code.
    (define (row-start room row)
      (let ((spans (spans room))) (if (< row (length spans)) (cadr (list-ref spans row)) 0)))

    (define (select! room row)
      (let* ((row (clamp row 0 (max 0 (- (length (rows room)) 1)))) (line (row->line room row)))
        (set-selected! room row)
        (set-slot! room #f)
        (set-field! room #f)
        (set-scroll! room (clamp (scroll room) (- line (- (visible-lines) 1)) line))))

    ;; The slot after the selected one, and after the last one, none.
    (define (next-slot! room)
      (let* ((paths (map car (selected-slots room))) (rest (if (slot room) (member (slot room) paths) (cons #f paths))))
        (set-focus! room 'stack)
        (set-slot! room (and rest (pair? (cdr rest)) (cadr rest)))))

    (define (commit! room program)
      (history-push! (history room) program)
      (show! room program))

    ;; The path of the selected block, or #f when there are none.
    (define (selected-path room)
      (and (pair? (rows room)) (car (list-ref (rows room) (selected room)))))

    (define (path->row blocks path)
      (let loop ((rows (block-flatten blocks)) (row 0))
        (cond ((null? rows) 0)
              ((equal? (car (car rows)) path) row)
              (else (loop (cdr rows) (+ row 1))))))

    ;; A path with its last number changed by n.
    (define (path+ path n)
      (if (null? (cdr path)) (list (+ (car path) n)) (cons (car path) (path+ (cdr path) n))))

    ;; Does nothing when `blocks` is what is already there, so that no step of Time Travel looks like nothing happened.
    (define (edit! room blocks row)
      (unless (equal? blocks (room-blocks-blocks room))
        (commit! room (make-program (starter room) blocks row (program-source (history-current (history room)))))))

    ;; An edit inside a block, which leaves this slot selected.
    (define (edit-slot! room blocks row slot-path)
      (edit! room blocks row)
      (select! room row)
      (set-slot! room slot-path))

    (define (tweak! room direction)
      (let ((blocks (room-blocks-blocks room)) (row (selected room)) (slot (slot room)))
        (if slot
            (edit-slot! room (blocks-tweak-slot blocks row slot direction) row slot)
            (edit! room (blocks-tweak-param blocks row direction) row))))

    ;; Empties the selected slot, or removes the selected block.
    (define (delete! room)
      (let ((blocks (room-blocks-blocks room)) (row (selected room)) (slot (slot room)))
        (if slot
            (edit-slot! room (blocks-clear-slot blocks row slot) row slot)
            (edit! room (blocks-delete blocks row) row))))

    ;; Puts a question or number in the selected slot. If it is not for that slot, or none is selected, it goes in the
    ;; first one that takes it and holds nothing that a kid put there.
    (define (fill-slot! room type)
      (let* ((kind (block-slot-kind type))
             (contents (block-default-node type))
             (slots (selected-slots room))
             (current (assoc (slot room) slots)))
        (define (free? entry)
          (and (eq? (cadr entry) kind)
               (not (pair? (list-ref entry 2)))
               (not (symbol? (list-ref entry 2)))))
        (let ((entry (if (and current (eq? (cadr current) kind))
                         current
                         (let loop ((slots slots))
                           (and (pair? slots) (if (free? (car slots)) (car slots) (loop (cdr slots))))))))
          (when (and entry (fits-in-slot? contents (car entry)))
            (edit-slot! room
                        (blocks-set-slot (room-blocks-blocks room) (selected room) (car entry) contents)
                        (selected room)
                        (car entry))))))

    (define (move! room mover direction)
      (let ((path (selected-path room)))
        (when path
          (let ((blocks (mover (room-blocks-blocks room) path)))
            (edit! room blocks (path->row blocks (path+ path direction)))))))

    ;; The path into the first empty body of a block, or #f.
    (define (empty-body row)
      (let ((path (car row)) (node (list-ref row 2)))
        (and (< (cadr row) max-depth)
             (let loop ((bodies (block-bodies node)) (body 0))
               (cond ((null? bodies) #f)
                     ((null? (car bodies)) (append path (list body 0)))
                     (else (loop (cdr bodies) (+ body 1))))))))

    (define (holder-of path) (reverse (cdr (reverse path))))

    ;; The path just after the last block in the same body as the one at `path`.
    (define (end-of-body room path)
      (let loop ((rows (rows room)) (end path))
        (cond ((null? rows) (path+ end 1))
              ((equal? (holder-of (car (car rows))) (holder-of path)) (loop (cdr rows) (car (car rows))))
              (else (loop (cdr rows) end)))))

    ;; Adds a block and selects it. It goes into the selected block if that has an empty body. Otherwise it goes beside
    ;; the selected block: right after it, or with at-end? after all of its neighbors. A question or number fills a slot.
    (define (add! room type at-end?)
      (when (block-slot-kind type) (fill-slot! room type))
      (when (and (not (block-slot-kind type)) (< (length (rows room)) max-blocks))
        (let* ((path (selected-path room))
               (place (cond ((not path) '(0))
                            ((eq? type 'draw) (list (+ (car path) 1))) ; it only works at the top
                            ((empty-body (list-ref (rows room) (selected room))))
                            (at-end? (end-of-body room path))
                            (else (path+ path 1))))
               (blocks (blocks-insert (room-blocks-blocks room) place (block-default-node type))))
          (edit! room blocks (path->row blocks place)))))

    ;;; Typing in a slot

    ;; Whether a kid could be on the way to typing a number: a minus, digits, and one point, all of them optional.
    (define (number-so-far? text)
      (let loop ((chars (string->list text)) (first? #t) (point? #f))
        (cond ((null? chars) #t)
              ((char<=? #\0 (car chars) #\9) (loop (cdr chars) #f point?))
              ((char=? (car chars) #\.) (and (not point?) (loop (cdr chars) #f #t)))
              (else (and first? (char=? (car chars) #\-) (loop (cdr chars) #f #f))))))

    ;; The number that was typed, or #f if it is not finished.
    (define (typed-number text)
      (let ((size (string-length text)))
        (and (> size 0)
             (number-so-far? text)
             (char<=? #\0 (string-ref text (- size 1)) #\9)
             (let ((n (string->number text))) (if (integer? n) (exact n) n)))))

    (define (typing-field kind text) (make-field kind text (string-length text) #t '()))

    ;; Highlights what the slot holds now, which comes first if it is not one of the usual choices.
    (define (choice-field choices contents)
      (let ((found (member contents choices)))
        (if found
            (make-field 'choice "" (- (length choices) (length found)) #f choices)
            (make-field 'choice "" 0 #f (cons contents choices)))))

    (define (choice-label value) (car (slot-parts value)))

    ;; The field for an entry of selected-slots, or #f if it holds an expression or a name.
    (define (field-for room entry)
      (let ((contents (list-ref entry 2)))
        (cond ((or (pair? contents) (symbol? contents)) #f)
              ((boolean? contents) (choice-field '(#t #f) contents))
              ((eq? (cadr entry) 'choice) (choice-field (cdr (slot-spec room (car entry))) contents))
              ((number? contents) (typing-field 'number (number->string contents)))
              ((string? contents) (typing-field 'text contents))
              (else #f))))

    (define (selected-node room) (list-ref (list-ref (rows room) (selected room)) 2))
    (define (slot-spec room slot-path) (block-slot-spec (selected-node room) slot-path))

    ;; Opens the selected slot, or with next? the one after it. One that cannot be typed in is skipped, and the first
    ;; slot comes after the last.
    (define (open-field! room next?)
      (let* ((entries (selected-slots room))
             (here (let loop ((rest entries))
                     (cond ((null? rest) entries)
                           ((equal? (car (car rest)) (slot room)) (if next? (cdr rest) rest))
                           (else (loop (cdr rest)))))))
        (let loop ((rest (append here entries)))
          (when (pair? rest)
            (let ((field (field-for room (car rest))))
              (cond (field
                     (set-focus! room 'stack)
                     (set-slot! room (car (car rest)))
                     (set-field! room field))
                    (else (loop (cdr rest)))))))))

    ;; Returns whether a slot was open, and leaves it as it was. The shell calls this for Esc.
    (define (room-blocks-close-field! room)
      (and (room-blocks-editing? room) (begin (set-field! room #f) #t)))

    (define (say! room text . seconds)
      (set-message! room text)
      (set-message-time! room (if (pair? seconds) (car seconds) message-seconds)))

    ;; A number moved to the nearest limit of the selected slot, with a message if that changed it.
    (define (within-limits! room n)
      (let* ((spec (slot-spec room (slot room)))
             (limited (if (and spec (eq? (car spec) 'range)) (clamp n (list-ref spec 2) (list-ref spec 3)) n)))
        (unless (= n limited)
          (say! room (string-append (number->string limited)
                                    (if (< n limited) " is the smallest it can be" " is the biggest it can be"))))
        limited))

    (define (save-field! room)
      (let* ((field (room-blocks-editing? room)) (text (field-text field)) (old (selected-contents room))
             (value (case (field-kind field)
                      ((choice) (list-ref (field-choices field) (field-at field)))
                      ((text) text)
                      (else
                       (let ((n (and (not (string=? text (number->string old))) (typed-number text))))
                         (if n (within-limits! room n) old))))))
        (set-field! room #f)
        (edit-slot! room
                    (blocks-set-slot (room-blocks-blocks room) (selected room) (slot room) value)
                    (selected room)
                    (slot room))))

    ;; Moves the caret or the highlighted choice.
    (define (move-in-field! room at)
      (let* ((field (room-blocks-editing? room)) (choices (field-choices field)))
        (set-field! room
                    (make-field (field-kind field) (field-text field)
                                (clamp at 0 (if (null? choices) (string-length (field-text field)) (- (length choices) 1)))
                                #f choices))))

    ;; One frame of the keyboard while a slot is open. Nothing else in the room gets these keys.
    (define (use-field! room pressed? text sticky)
      (define choice? (eq? (field-kind (room-blocks-editing? room)) 'choice))
      (define (at) (field-at (room-blocks-editing? room)))
      (define (fits? text)
        (if (eq? (field-kind (room-blocks-editing? room)) 'number)
            (and (<= (string-length text) max-digits) (number-so-far? text))
            (<= (string-length text) max-text)))
      (cond (choice?
             (when (or (pressed? key-up) (pressed? key-left)) (move-in-field! room (- (at) 1)))
             (when (or (pressed? key-down) (pressed? key-right)) (move-in-field! room (+ (at) 1))))
            (else
             (let ((field (room-blocks-editing? room)))
               (call-with-values
                (lambda ()
                  (edit-text (field-text field) (field-at field) (field-all? field) pressed? text sticky fits?))
                (lambda (text at all?) (set-field! room (make-field (field-kind field) text at all? '())))))))
      (cond ((pressed? key-escape) (room-blocks-close-field! room))
            ((pressed? key-enter) (save-field! room))
            ((pressed? key-tab) (save-field! room) (open-field! room #t))))

    ;;; Actions

    (define (next-starter! room)
      (commit! room (starter-program (modulo (+ (starter room) 1) (length (block-starters)))))
      (set-run! room #t))

    (define (next-view! room) (set-view! room (if (eq? (view room) 'split) 'canvas 'split)))

    ;; Hands the program over with this place in its text, a character counted from 0.
    (define (hand-over! room index)
      (let ((source (program-source (history-current (history room)))) (text (room-blocks-code room)))
        (set-shared! room text)
        (set-handoff! room (list (and source (source-title source)) text index))))

    ;; Goes to the selected block, or if that and the program are as they came from Code, to where the cursor was.
    (define (graduate! room)
      (let* ((program (history-current (history room))) (source (program-source program)))
        (hand-over! room
                    (if (and source (untouched? program) (= (selected room) (source-row source)))
                        (source-index source)
                        (row-start room (selected room))))))

    (define (graduate-at-line! room line)
      (let loop ((lines (code-lines room)) (n line) (index 0))
        (cond ((null? lines) (hand-over! room index))
              ((= n 0) (hand-over! room (+ index (indentation (car lines)))))
              (else (loop (cdr lines) (- n 1) (+ index 1 (string-length (car lines))))))))

    (define (indentation line)
      (let loop ((i 0))
        (if (and (< i (string-length line)) (char=? (string-ref line i) #\space)) (loop (+ i 1)) i)))

    ;; The program to open in the Code room as (title text index), once after each time the kid asks. Otherwise #f. The
    ;; title is #f for a program that did not come from there.
    (define (room-blocks-take-program! room)
      (let ((program (handoff room)))
        (set-handoff! room #f)
        program))

    ;; The page of the guide about the error that shows, or #f.
    (define (room-blocks-help room) (and (player-failed? (room-blocks-player room)) (error-page (result 'error))))

    ;; The same, once after each time the kid clicks the note about it. Otherwise #f.
    (define (room-blocks-take-help! room)
      (and (help? room) (begin (set-help! room #f) (room-blocks-help room))))

    ;; Shows a program from the Code room, and selects the block at `index` in its text. What was here is one step back.
    (define (room-blocks-open! room title text blocks index)
      (let ((old (history-current (history room))))
        (room-blocks-close-field! room)
        (cond ((string=? text (room-blocks-code room))
               (select! room (spans-row-at (spans room) index)))
              (else
               (let ((work? (not (or (null? (program-blocks old))
                                     (equal? (shared room) (room-blocks-code room))
                                     (equal? (program-blocks old) (program-blocks (starter-program (starter room)))))))
                     (row (spans-row-at (text-spans text blocks) index)))
                 (commit! room (make-program (starter room) blocks row (make-source title blocks text row index)))
                 (set-run! room #t)
                 (when work? (say! room "Press [ to see your other blocks" 8)))))
        (set-shared! room text)))

    ;; Asks for the program to run at the end of the next frame, from its start.
    (define (room-blocks-run! room) (set-run! room #t))

    ;; Call when the kid leaves the room.
    (define (room-blocks-leave! room) (player-leave! (room-blocks-player room)))

    ;; Does what a button for playback is for.
    (define (play! room . action)
      (player-act! (room-blocks-player room) action (lambda (paused?) (set-run! room (if paused? 'paused #t)))))

    ;; Finds the block that is running, and scrolls to it unless the kid is busy there.
    (define (follow-step! room)
      (let* ((p (room-blocks-player room)) (span (player-span p)))
        (define (index line column) ; both from 1
          (let loop ((lines (code-lines room)) (n line) (start 0))
            (if (or (= n 1) (null? lines))
                (+ start column -1)
                (loop (cdr lines) (- n 1) (+ start 1 (string-length (car lines)))))))
        (set-lit! room (and span
                            (spans-path-at (spans room) (index (car span) (cadr span))
                                           (index (list-ref span 2) (list-ref span 3)))))
        (when (and (room-blocks-highlight room)
                   (not (room-blocks-editing? room))
                   (eq? (drag-kind room) 'none)
                   (player-take-follow! p))
          (let ((line (row->line room (path->row (room-blocks-blocks room) (room-blocks-highlight room)))))
            (set-scroll! room (clamp (scroll room) (- line (- (visible-lines) 1)) line))))))

    ;; Highlights a type in the palette.
    (define (point-at! room type)
      (let ((types (palette-types room)))
        (set-focus! room 'palette)
        (set-palette! room (- (length types) (length (member type types))))))

    ;; Goes to the palette, and with a slot selected, to the first type that fits it if there is one.
    (define (open-palette! room)
      (let* ((types (palette-types room))
             (current (and (slot room) (assoc (slot room) (selected-slots room))))
             (kind (and current (cadr current))))
        (set-focus! room 'palette)
        (when (and (memq kind '(condition value)) (not (eq? kind (block-slot-kind (list-ref types (palette room))))))
          (let loop ((types types))
            (if (eq? kind (block-slot-kind (car types))) (point-at! room (car types)) (loop (cdr types)))))))

    (define (act! room action)
      (case (car action)
        ((palette)
         (point-at! room (cadr action))
         (add! room (cadr action) #t))
        ((block else slot)
         (set-focus! room 'stack)
         (select! room (cadr action))
         (when (eq? (car action) 'slot)
           (set-slot! room (list-ref action 2))
           (when (field-for room (assoc (slot room) (selected-slots room))) (open-field! room #f))))
        ((nudge) (tweak! room (cadr action)))
        ((run pause next speed) (apply play! room action))
        ((starter) (next-starter! room))
        ((view) (next-view! room))
        ((help) (set-help! room #t))
        ((code-line) (graduate-at-line! room (cadr action)))
        (else (graduate! room))))

    ;;; Layout, in pixels

    (define gap 12)
    (define top (+ 48 gap))
    (define row-height 36)
    (define button-height 36)
    (define indent 28)
    (define nudge-size 28)

    (define (pane-height) (- (km/height) top gap))
    (define (palette-width) (* 0.2 (km/width)))
    (define (stack-left) (+ gap (palette-width) gap))
    (define (stack-width) (* 0.34 (km/width)))
    (define (right-left) (+ (stack-left) (stack-width) gap))
    (define (right-width) (- (km/width) (right-left) gap))
    (define (right-height) (- (pane-height) (* 2 button-height) (* 2 gap)))
    (define (visible-lines) (max 1 (exact (floor (/ (- (pane-height) (* 2 gap)) row-height)))))

    (define (in-rect? x y rx ry rw rh)
      (and (<= rx x) (< x (+ rx rw)) (<= ry y) (< y (+ ry rh))))

    ;; More would leave no room for the rest of the palette.
    ;; ponytail: later variables can only come from code; scroll the palette when Blocks lets kids name their own.
    (define max-variables 8)

    ;; The palette for a program: the blocks there are, with the program's variables after the numbers.
    (define (palette-for blocks)
      (map (lambda (category)
             (if (eq? (car category) 'numbers)
                 (let loop ((names (blocks-variables blocks)) (count 0) (types '()))
                   (if (or (null? names) (= count max-variables))
                       (list (car category) (cadr category) (list-ref category 2)
                             (append (list-ref category 3) (reverse types)))
                       (loop (cdr names) (+ count 1) (cons (list 'variable (car names)) types))))
                 category))
           (block-palette-categories)))

    (define (palette-types room) (apply append (map (lambda (category) (list-ref category 3)) (categories room))))
    (define category-colors
      (map (lambda (entry) (cons (car entry) (qb-hex->color (cdr entry)))) (block-category-colors)))
    (define (type-color type) (cdr (assq (block-category type) category-colors)))

    ;; Blocks for slots are short, so they go side by side.
    (define (category-columns category) (if (memq (car category) '(questions numbers)) 2 1))

    ;; Each category takes one line for its name, and then its blocks. The lines shrink to fit a short screen.
    (define (category-lines category)
      (+ 1 (exact (ceiling (/ (length (list-ref category 3)) (category-columns category))))))
    (define (palette-line-height room)
      (min 34 (/ (- (pane-height) gap) (apply + (map category-lines (categories room))))))

    ;; Calls (visit category y) with the top of each category, and returns the list of results.
    (define (map-categories room visit)
      (define line (palette-line-height room))
      (let loop ((rest (categories room)) (y (+ top (/ gap 2))))
        (if (null? rest)
            '()
            (cons (visit (car rest) y)
                  (loop (cdr rest) (+ y (* line (category-lines (car rest)))))))))

    (define (palette-targets room)
      (let ((line (palette-line-height room)))
        (apply append
               (map-categories
                room
                (lambda (category y)
                  (let* ((columns (category-columns category))
                         (width (/ (- (palette-width) (* 2 gap)) columns)))
                    (let loop ((types (list-ref category 3)) (n 0))
                      (if (null? types)
                          '()
                          (cons (list (+ (* 2 gap) (* width (modulo n columns)))
                                      (+ y (* line (+ 1 (quotient n columns))))
                                      (- width (if (= columns 1) 0 4)) (- line 3) 'palette (car types))
                                (loop (cdr types) (+ n 1)))))))))))

    ;; Whether the nudge buttons change anything.
    (define (tweakable-now? room node)
      (let ((blocks (list node)))
        (define (changes? direction)
          (not (equal? blocks (if (slot room)
                                  (blocks-tweak-slot blocks 0 (slot room) direction)
                                  (blocks-tweak-param blocks 0 direction)))))
        (or (changes? 1) (changes? -1))))

    (define (nudge-left) (- (+ (stack-left) (stack-width)) (* 2 (+ nudge-size 4)) 4))
    (define (line-width line) (max 24 (- (nudge-left) (indent-x (list-ref line 2)) 6)))
    (define line-height (- row-height 3))

    ;; Items from lay-out start this far into a block, at a scale that makes them fit if it can.
    (define text-inset 10)
    (define (items-scale items width) (clamp (/ (- width (* 2 text-inset)) (items-width items)) 1 2))

    ;; Where a slot is, as (x y width height), or #f when it is past the end of its block. A slot in a slot is a little
    ;; lower than the one around it.
    (define (slot-rect item x y width scale)
      (let ((left (+ x text-inset (* scale (cadr item))))
            (inset (min 9 (+ 3 (* 3 (list-ref item 3)))))
            (end (+ x width -4)))
        (and (< (+ left 8) end)
             (list left (+ y inset) (min (* scale (list-ref item 2)) (- end left)) (- line-height (* 2 inset))))))

    ;; Calls (visit line y) for each line that shows, and returns the list of results.
    (define (map-lines room visit)
      (define end (visible-lines))
      (let loop ((lines (list-tail (lines room) (min (scroll room) (length (lines room))))) (n 0))
        (if (or (null? lines) (= n end))
            '()
            (cons (visit (car lines) (+ top gap (* n row-height))) (loop (cdr lines) (+ n 1))))))

    ;; The slots of a line as ((x y width height slot row slot-path) kind contents), innermost first.
    (define (line-slots line y)
      (let* ((items (list-ref line 5)) (x (indent-x (list-ref line 2))) (width (line-width line))
             (scale (items-scale items width)))
        (let loop ((items items) (slots '()))
          (if (null? items)
              slots
              (let* ((item (car items)) (rect (and (eq? (car item) 'slot) (slot-rect item x y width scale))))
                (loop (cdr items)
                      (if rect
                          (cons (cons (append rect (list 'slot (car line) (list-ref item 4))) (list-tail item 5)) slots)
                          slots)))))))

    (define (stack-slots room) (apply append (map-lines room line-slots)))

    ;; The buttons beside the selected block, when its line shows and there is something to change.
    (define (nudge-targets room)
      (let ((n (- (row->line room (selected room)) (scroll room))) (y (+ top gap 3)))
        (if (and (pair? (rows room))
                 (< -1 n (visible-lines))
                 (tweakable-now? room (selected-node room)))
            (let ((y (+ y (* n row-height))))
              (list (list (nudge-left) y nudge-size nudge-size 'nudge -1)
                    (list (+ (nudge-left) nudge-size 4) y nudge-size nudge-size 'nudge 1)))
            '())))

    (define (stack-targets room)
      (apply append
             (nudge-targets room)
             (map-lines
              room
              (lambda (line y)
                (let ((rect (list (indent-x (list-ref line 2)) y (line-width line) line-height))
                      (body (list-ref line 4)))
                  (if (> body 0)
                      (list (append rect (list 'else (car line) body)))
                      (append (map car (line-slots line y)) (list (append rect (list 'block (car line)))))))))))

    (define (button-targets)
      (let* ((width (/ (- (right-width) (* 2 gap)) 3))
             (left (right-left))
             (lower (- (km/height) gap button-height)))
        (append (player-targets left (- lower gap button-height) (right-width) button-height)
                (list (list left lower width button-height 'starter)
                      (list (+ left width gap) lower width button-height 'view)
                      (list (+ left (* 2 (+ width gap))) lower width button-height 'graduate)))))

    ;; The code is under the canvas in the split view, with a note below it.
    (define note-height 24)
    (define (split-height) (/ (- (right-height) gap) 2))
    (define (code-top) (+ top (split-height) gap))

    ;; The scale of the code, the first line that shows, and how many do. All of them show if they can be read then, and
    ;; if not, those around the running step, or else the selected block.
    (define (code-layout room)
      (let* ((lines (code-lines room))
             (count (max 1 (length lines)))
             (longest (apply max 1 (map string-length lines)))
             (height (- (split-height) note-height gap))
             (scale (clamp (min (/ (- (right-width) (* 2 gap)) (* 6 longest)) (/ height (* 10 count))) 1 2))
             (shown (min count (max 1 (exact (floor (/ height (* 10 scale)))))))
             (span (player-span (room-blocks-player room))))
        (list scale
              (if (= shown count)
                  0
                  (clamp (- (if span (- (car span) 1) (index->line lines (row-start room (selected room))))
                            (quotient shown 2)) 0 (- count shown)))
              shown)))

    (define (index->line lines index)
      (let loop ((lines lines) (index index) (line 0))
        (if (or (null? lines) (<= index (string-length (car lines))))
            line
            (loop (cdr lines) (- index (string-length (car lines)) 1) (+ line 1)))))

    (define (code-targets room)
      (if (or (not (eq? (view room) 'split)) (null? (code-lines room)))
          '()
          (let* ((layout (code-layout room)) (height (* 10 (car layout))) (first (cadr layout)))
            (let loop ((n (- (list-ref layout 2) 1)) (targets '()))
              (if (< n 0)
                  targets
                  (loop (- n 1)
                        (cons (list (right-left) (+ (code-top) gap (* n height)) (right-width) height
                                    'code-line (+ first n))
                              targets)))))))

    ;; The field covers its slot and grows with its text, inside the panel. A list opens below its slot, or above it when
    ;; there is no room below.
    (define choice-height 26)

    ;; Where the field is, as (x y width height), or #f when no field is open or its line does not show.
    (define (field-rect room)
      (let ((field (room-blocks-editing? room)) (n (- (row->line room (selected room)) (scroll room))))
        (and field
             (< -1 n (visible-lines))
             (let* ((y (+ top gap (* n row-height)))
                    (line (list-ref (lines room) (+ n (scroll room))))
                    (end (+ (stack-left) (stack-width) -4))
                    (place (let loop ((slots (line-slots line y)))
                             (cond ((null? slots) (list end y 0 0)) ; past the end of its block
                                   ((equal? (list-ref (car (car slots)) 6) (slot room)) (car (car slots)))
                                   (else (loop (cdr slots))))))
                    (letters (apply max (+ (string-length (field-text field)) 1)
                                    (map (lambda (c) (string-length (choice-label c))) (field-choices field))))
                    (width (min (- (stack-width) 8)
                                (max 60 (list-ref place 2) (qb-text-field-width letters)))))
               (list (max (+ (stack-left) 4) (min (car place) (- end width))) y width line-height)))))

    (define (field-columns rect) (qb-text-field-columns (list-ref rect 2)))

    ;; How many characters are off to the left, so that the caret shows.
    (define (field-skip field rect) (max 0 (- (field-at field) (field-columns rect))))

    (define (field-targets room)
      (let ((field (room-blocks-editing? room)) (rect (field-rect room)))
        (if (not rect)
            '()
            (let* ((count (length (field-choices field)))
                   (height (min choice-height (/ (- (pane-height) line-height) (max 1 count))))
                   (below (+ (cadr rect) line-height))
                   (first (if (<= (+ below (* height count)) (+ top (pane-height)))
                              below
                              (max top (- (cadr rect) (* height count))))))
              (let loop ((n (- count 1)) (targets (list (append rect '(field)))))
                (if (< n 0)
                    targets
                    (loop (- n 1)
                          (cons (list (car rect) (+ first (* n height)) (list-ref rect 2) height 'choose n)
                                targets))))))))

    ;; Takes a press at mx while a slot is open, and returns whether that was all it was for. A press anywhere but in the
    ;; field saves, and then does what it does.
    (define (press-in-field! room target mx)
      (let ((field (room-blocks-editing? room)) (action (and target (list-ref target 4))))
        (cond ((not field) #f)
              ((and (eq? action 'field) (null? (field-choices field)))
               (move-in-field! room
                               (+ (field-skip field (field-rect room))
                                  (qb-text-field-column (car target) mx)))
               #t)
              (else
               (when (eq? action 'choose) (move-in-field! room (list-ref target 5)))
               (save-field! room)
               (memq action '(field choose))))))

    ;; The arguments of draw-bubble for the friendly error, which is beside the block that failed, or #f.
    (define (failure-note room)
      (and (player-failed? (room-blocks-player room))
           (room-blocks-highlight room)
           (let loop ((notes (map-lines room
                                        (lambda (line y)
                                          (and (= (list-ref line 4) 0)
                                               (equal? (cadr line) (room-blocks-highlight room))
                                               (list (friendly-error (result 'error)) (+ (stack-left) 8) y (+ y line-height)
                                                     (- (stack-width) 16) (+ top (pane-height))))))))
             (and (pair? notes) (or (car notes) (loop (cdr notes)))))))
    (define (help-targets room)
      (let ((note (failure-note room))) (if note (list (append (apply bubble-rect note) '(help))) '())))

    (define (room-blocks-targets room)
      (append (field-targets room) (help-targets room) (palette-targets room) (stack-targets room) (button-targets) (code-targets room)))

    (define (target-at targets x y)
      (cond ((null? targets) #f)
            ((let ((t (car targets)))
               (in-rect? x y (car t) (cadr t) (list-ref t 2) (list-ref t 3)))
             (car targets))
            (else (target-at (cdr targets) x y))))

    ;;; Drag-and-drop drop-target geometry

    (define (indent-x depth) (+ (stack-left) gap (* indent depth)))
    (define (line-w-for depth) (max 24 (- (+ (stack-left) (stack-width)) (indent-x depth) gap)))
    (define (depth-from-mx mx min-d max-d)
      (clamp (exact (floor (/ (- mx (+ (stack-left) gap)) indent))) min-d max-d))

    (define (climb-path path depth target-depth)
      (let loop ((p path) (d depth))
        (if (<= d target-depth)
            p
            (loop (path+ (holder-of (holder-of p)) 1) (- d 1)))))

    ;; The place for a block between two lines, as (path x y width depth). The blocks there may belong to several bodies
    ;; that end at the same height, and how far right the pointer is picks one.
    (define (stack-drop-candidate room mx my)
      (let* ((all (lines room))
             (start (min (scroll room) (length all)))
             (end (min (length all) (+ start (visible-lines))))
             (at (clamp (+ start (exact (floor (+ 1/2 (/ (- my top gap) row-height))))) start end))
             (above (and (> at 0) (list-ref all (- at 1))))
             (below (and (< at (length all)) (list-ref all at)))
             (opens? (and above (pair? (block-bodies (list-ref above 3)))))
             (deepest (cond ((not above) 0) (opens? (+ (list-ref above 2) 1)) (else (list-ref above 2))))
             ;; The line for a gap comes after what is in the body before it.
             (shallowest (cond ((not below) 0)
                               ((> (list-ref below 4) 0) (+ (list-ref below 2) 1))
                               (else (list-ref below 2))))
             (depth (depth-from-mx mx shallowest (min deepest max-depth)))
             (path (cond ((not above) '(0))
                         (opens? (append (cadr above) (list (list-ref above 4) 0)))
                         (else (path+ (cadr above) 1)))))
        (list (climb-path path deepest depth)
              (indent-x depth) (+ top gap (* row-height (- at start))) (line-w-for depth) depth)))

    ;; What is being dragged as (kind contents), if it goes in a slot, or #f.
    (define (dragged-contents room)
      (let ((payload (drag-payload room)))
        (case (drag-kind room)
          ((palette) (and (block-slot-kind payload) (list (block-slot-kind payload) (block-default-node payload))))
          ((slot) (list-tail payload 2))
          (else #f))))

    ;; Whether the slot in an entry of line-slots can take what is being dragged.
    (define (accepts? room entry)
      (let ((piece (dragged-contents room)) (target (list-tail (car entry) 5)))
        (and piece
             (eq? (car piece) (cadr entry))
             (fits-in-slot? (cadr piece) (cadr target))
             (not (and (eq? (drag-kind room) 'slot)
                       (equal? (car (drag-payload room)) (car (list-ref (rows room) (car target))))
                       (path-prefix? (cadr (drag-payload room)) (cadr target)))))))

    ;; The innermost slot here that takes what is being dragged, as (slot row slot-path x y width height), or #f.
    (define (slot-drop-candidate room mx my)
      (let loop ((slots (stack-slots room)))
        (and (pair? slots)
             (let* ((target (car (car slots))) (x (car target)) (y (cadr target)) (w (list-ref target 2))
                    (h (list-ref target 3)))
               (if (and (in-rect? mx my x y w h) (accepts? room (car slots)))
                   (append (list-tail target 4) (list x y w h))
                   (loop (cdr slots)))))))

    (define (compute-drop-target room mx my)
      (cond
       ((in-rect? mx my gap top (palette-width) (pane-height))
        (and (memq (drag-kind room) '(stack slot)) 'delete))
       ((dragged-contents room) (slot-drop-candidate room mx my))
       ((in-rect? mx my (stack-left) top (stack-width) (pane-height))
        (let ((cand (stack-drop-candidate room mx my)))
          (and cand
               (let ((to-path (car cand))
                     (depth (list-ref cand 4)))
                 (define (allowed? type) (or (= depth 0) (not (eq? type 'draw)))) ; it only works at the top
                 (if (eq? (drag-kind room) 'stack)
                     (let* ((from-path (drag-payload room))
                            (dragged (block-at-path (room-blocks-blocks room) from-path)))
                       (and dragged
                            (allowed? (car dragged))
                            (not (path-prefix? from-path to-path))
                            (<= (+ depth (block-height dragged)) max-depth)
                            cand))
                     (and (<= depth max-depth) (allowed? (drag-payload room)) cand))))))
       (else #f)))

    (define (moved-enough? dx dy)
      (>= (+ (* dx dx) (* dy dy)) drag-threshold-sq))

    (define (finish-drag! room kind payload drop)
      (let ((blocks (room-blocks-blocks room)) (slot-drop? (and (pair? drop) (eq? (car drop) 'slot))))
        (when (eq? kind 'palette) (point-at! room payload))
        (when drop (set-focus! room 'stack))
        (cond
         ((eq? kind 'slot)
          (let* ((from (car payload)) (from-slot (cadr payload)) (without (blocks-clear-slot blocks from from-slot)))
            (cond (slot-drop?
                   (edit-slot! room
                               (blocks-set-slot without (cadr drop) (list-ref drop 2) (list-ref payload 3))
                               (cadr drop)
                               (list-ref drop 2)))
                  ((eq? drop 'delete) (edit-slot! room without (path->row blocks from) from-slot)))))
         (slot-drop?
          (edit-slot! room
                      (blocks-set-slot blocks (cadr drop) (list-ref drop 2) (block-default-node payload))
                      (cadr drop)
                      (list-ref drop 2)))
         ((eq? drop 'delete) (edit! room (blocks-delete blocks payload) (selected room)))
         ((not (pair? drop)) #f)
         ((eq? kind 'stack)
          (let ((new-blocks (blocks-move-to blocks payload (car drop))))
            (edit! room new-blocks (path->row new-blocks (adjust-path-after-remove payload (car drop))))))
         ((< (length (rows room)) max-blocks)
          (let ((new-blocks (blocks-insert blocks (car drop) (block-default-node payload))))
            (edit! room new-blocks (path->row new-blocks (car drop))))))))

    ;; What pressing on a target picks up, as (drag-kind payload). A number, or a true or false, stays in its block.
    (define (pick-up room action)
      (if (eq? (car action) 'palette)
          (list 'palette (cadr action))
          (let ((path (car (list-ref (rows room) (cadr action)))))
            (let ((contents (and (eq? (car action) 'slot)
                                 (blocks-slot-ref (room-blocks-blocks room) path (list-ref action 2)))))
              (if (or (pair? contents) (symbol? contents))
                  (let loop ((slots (stack-slots room)))
                    (if (equal? (list-tail (car (car slots)) 4) action)
                        (list 'slot (list path (list-ref action 2) (cadr (car slots)) contents))
                        (loop (cdr slots))))
                  (list 'stack path))))))

    (define (handle-pointer! room mx my left-pressed? left-down? left-released?)
      (cond
       (left-pressed?
        (cancel-drag! room)
        (let ((target (target-at (room-blocks-targets room) mx my)))
          (when (and (not (press-in-field! room target mx)) target)
            (let ((action (list-tail target 4)))
              (if (and left-down? (not left-released?) (memq (car action) '(palette block else slot)))
                  (let ((picked (pick-up room action)))
                    (set-drag-kind! room (car picked))
                    (set-drag-payload! room (cadr picked))
                    (set-drag-click! room action)
                    (set-drag-start-x! room mx)
                    (set-drag-start-y! room my)
                    (set-drag-x! room mx)
                    (set-drag-y! room my)
                    (set-drag-active?! room #f)
                    (set-drag-drop! room #f))
                  (act! room action))))))
       ((not (eq? (drag-kind room) 'none))
        (let ((active? (or (drag-active? room)
                           (moved-enough? (- mx (drag-start-x room)) (- my (drag-start-y room))))))
          (set-drag-x! room mx)
          (set-drag-y! room my)
          (set-drag-active?! room active?)
          (if left-down?
              (when active?
                (set-drag-drop! room (compute-drop-target room mx my)))
              (let ((kind (drag-kind room))
                    (payload (drag-payload room))
                    (click (drag-click room))
                    (drop (and active? (compute-drop-target room mx my))))
                (cancel-drag! room)
                (when left-released?
                  (if active? (finish-drag! room kind payload drop) (act! room click)))))))))

    ;;; One frame

    ;; The wheel scrolls the stack without changing the selected block.
    (define (scroll-stack! room amount)
      (unless (or (= amount 0) (room-blocks-editing? room))
        (set-scroll! room (clamp (- (scroll room) (if (> amount 0) 1 -1))
                                 0 (max 0 (- (length (lines room)) (visible-lines)))))))

    ;; `sticky` must already be updated for this frame. Tests can pass (pressed mods click-or-mouse):
    ;;   - click-or-mouse as #f
    ;;   - legacy click pair (x . y)
    ;;   - 6-element mouse list (mx my left-pressed? left-down? left-released? scroll-y)
    ;; and after it, optionally, the typed text.
    (define (room-blocks-update! room dt sticky . input)
      (let* ((test? (pair? input))
             (pressed? (if test? (lambda (code) (memv code (car input))) km/key-pressed?))
             (mods (if test? (cadr input) (km/mods)))
             (mouse-arg (if test? (list-ref input 2) #f))
             (text (cond ((not test?) (qb/text-input)) ((pair? (list-tail input 3)) (list-ref input 3)) (else "")))
             (in-palette? (eq? (focus room) 'palette))
             (player (room-blocks-player room))
             (old-scroll (scroll room)))
        (define (key? ch) (pressed? (char->integer ch)))
        (define (vertical! mover direction)
          (cond ((or (odd? mods) (sticky-shift-consume! sticky)) (move! room mover direction))
                (in-palette?
                 (set-palette! room (clamp (+ (palette room) direction) 0 (- (length (palette-types room)) 1))))
                (else (select! room (+ (selected room) direction)))))
        (player-update! player dt)
        (unless test?
          (scroll-stack! room (km/scroll-y)))
        (when (message room)
          (set-message-time! room (- (message-time room) dt))
          (when (<= (message-time room) 0) (set-message! room #f)))
        (cond
         ((room-blocks-editing? room) (use-field! room pressed? text sticky))
         ((<= mods mod-shift) ; no Ctrl, Alt, or Gui
          (when (pressed? key-up) (vertical! blocks-move-up -1))
          (when (pressed? key-down) (vertical! blocks-move-down 1))
          (when (pressed? key-left) (tweak! room -1))
          (when (pressed? key-right) (tweak! room 1))
          (cond ((and in-palette? (or (pressed? key-enter) (key? #\a)))
                 (add! room (list-ref (palette-types room) (palette room)) #f))
                ((key? #\a) (add! room (car (palette-types room)) #t))
                ((pressed? key-enter) (open-field! room #f)))
          (when (or (pressed? key-backspace) (pressed? key-delete)) (delete! room))
          (when (key? #\p) (if in-palette? (set-focus! room 'stack) (open-palette! room)))
          (when (key? #\s) (next-slot! room))
          (unless (odd? mods)
            (when (key? #\[) (show! room (history-rewind! (history room))))
            (when (key? #\]) (show! room (history-forward! (history room)))))
          (when (pressed? key-f2) (next-starter! room))
          (when (pressed? key-tab) (next-view! room))
          (when (or (key? #\r) (pressed? key-f5)) (play! room 'run))
          (when (pressed? key-f6) (play! room 'pause))
          (when (pressed? key-f7) (play! room 'next))
          (when (pressed? key-f8) (play! room 'speed))
          (when (key? #\e) (graduate! room))))
        (cond
         ((not test?)
          (handle-pointer! room (km/mouse-x) (km/mouse-y)
                           (km/mouse-pressed? 0) (km/mouse-down? 0) (km/mouse-released? 0)))
         ((not mouse-arg)
          (cancel-drag! room))
         ((not (pair? (cdr mouse-arg)))
          (cancel-drag! room)
          (let ((target (target-at (room-blocks-targets room) (car mouse-arg) (cdr mouse-arg))))
            (when (and (not (press-in-field! room target (car mouse-arg))) target)
              (act! room (list-tail target 4)))))
         (else
          (scroll-stack! room (list-ref mouse-arg 5))
          (handle-pointer! room
                           (car mouse-arg) (cadr mouse-arg)
                           (list-ref mouse-arg 2) (list-ref mouse-arg 3) (list-ref mouse-arg 4))))
        (unless (= old-scroll (scroll room)) (player-note-scroll! player))
        (when (run? room)
          (player-run! player (room-blocks-code room) #t (eq? (run? room) 'paused))
          (set-run! room #f))
        (follow-step! room)))

    (define (result key) (cdr (assq key (qb/sandbox-result))))

    ;; What a block does, from the catalog, or `other` if it has no function there.
    (define (about-function name other)
      (let ((entry (and name (function-find name)))) (if entry (function-about entry) other)))

    ;; The name of each palette type and what it does, so that no frame has to look them all up.
    (define palette-abouts
      (map (lambda (type)
             (list type
                   (block-palette-label type)
                   (case type
                     ((true) "Always says yes.")
                     ((false) "Always says no.")
                     (else (about-function (block-function type) "Add this block.")))))
           (apply append (map (lambda (category) (list-ref category 3)) (block-palette-categories)))))

    (define (room-blocks-tips room)
      (define editing? (room-blocks-editing? room))
      (define in-palette? (eq? (focus room) 'palette))
      (define slots (stack-slots room))
      (define next-type (let ((types (palette-types room))) (if in-palette? (list-ref types (palette room)) (car types))))
      (define (key name) (and (not editing?) name)) ; while a slot is open, the keys type in it
      (define (node row) (list-ref (list-ref (rows room) row) 2))
      (define (palette-tip type)
        (append (if (pair? type)
                    (list (block-palette-label type) "Use the number that has this name.")
                    (cdr (assq type palette-abouts)))
                (list (and (equal? type next-type) (key (if in-palette? "Enter" "A"))))))
      (define (block-tip node)
        (let ((name (car (block-parts node))))
          (list (cut-text name (* 6 24) 1)
                (string-append (case (car node)
                                 ((begin) "Does these steps in order.")
                                 ((comment) "A note for people to read.")
                                 (else (about-function (block-function (car node) node) "A piece of code.")))
                               " Drag to move it.")
                #f)))
      (define (else-tip node body)
        (if (and (eq? (car node) 'cond) (not (eq? 'else (list-ref node (+ 1 (* 2 body))))))
            (list "or" "Asks this when the answers above are no." #f)
            (list "else" "Does these steps when the answer is no." #f)))
      (define (slot-tip action)
        (let* ((entry (let loop ((slots slots))
                        (if (equal? (list-tail (car (car slots)) 4) action) (car slots) (loop (cdr slots)))))
               (kind (cadr entry))
               (contents (list-ref entry 2)))
          (define (opens title text)
            (list title
                  (string-append text
                                 (case kind
                                   ((condition) ", or drop a question here.")
                                   ((value) ", or drop a number here.")
                                   (else ".")))
                  (and (= (cadr action) (selected room)) (equal? (list-ref action 2) (slot room)) (not in-palette?)
                       (key "Enter"))))
          (cond ((pair? contents) (list "Block" "Drag it out, or drop another one here." #f))
                ((symbol? contents) (list "Name" "It stands for something. Drag it out, or drop a block here." #f))
                ((boolean? contents) (opens "Yes or no" "Click to pick true or false"))
                ((eq? kind 'choice) (opens "Choice" "Click to pick another one"))
                ((number? contents) (opens "Number" "Click to type a number"))
                ((string? contents) (opens "Words" "Click to type new words"))
                (else (list "Value" "Drop a block here to change it." #f)))))
      (define (about action . args)
        (case action
          ((palette) (palette-tip (car args)))
          ((block) (block-tip (node (car args))))
          ((else) (else-tip (node (car args)) (cadr args)))
          ((slot) (slot-tip (cons action args)))
          ((nudge)
           (if (= (car args) 1)
               (list "More" "Make it bigger, or pick the next one." (key "Right"))
               (list "Less" "Make it smaller, or pick the one before." (key "Left"))))
          ((run pause next speed)
           (let ((words (apply player-about (room-blocks-player room) action args)))
             (list (car words) (cadr words) (key (list-ref words 2)))))
          ((starter) (list "Starter" "Bring new blocks to play with." (key "F2")))
          ((view)
           (if (eq? (view room) 'split)
               (list "Hide code" "Make the picture bigger." (key "Tab"))
               (list "Show code" "See the code that your blocks make." (key "Tab"))))
          ((help) (list "Help" "See how to fix this." "F1"))
          ((graduate) (list "Open in Code" "Go on with this program in the Code room." (key "E")))
          ((field)
           (if (null? (field-choices editing?))
               (list "Typing" "Type here. Enter keeps it, and Esc does not." "Enter")
               (list "Choice" "Keep the one you picked." "Enter")))
          ((choose)
           (list (choice-label (list-ref (field-choices editing?) (car args))) "Pick this one."
                 (and (= (car args) (field-at editing?)) "Enter")))
          (else #f))) ; the lines of code share a tip
      (let ((code (code-targets room)))
        (append (if (null? code)
                    '()
                    (list (make-tip (list (right-left) (cadr (car code)) (right-width)
                                          (* (length code) (list-ref (car code) 3)))
                                    "Code" "Click a line to change it in the Code room." #f)))
                (target-tips (room-blocks-targets room) about))))

    (define (room-blocks-state-summary room)
      `((starter-name . ,(starter-name room))
        (block-count . ,(length (rows room)))
        (selected-index . ,(selected room))
        (focus-pane . ,(focus room))
        (right-view . ,(view room))
        (selected-slot . ,(slot room))
        (editing . ,(let ((field (room-blocks-editing? room)))
                      (cond ((not field) #f)
                            ((null? (field-choices field)) (field-text field))
                            (else (choice-label (list-ref (field-choices field) (field-at field)))))))
        (message . ,(message room))
        (speed . ,(player-speed (room-blocks-player room)))
        (highlight . ,(room-blocks-highlight room))
        (running? . ,(if (run? room) #t (result 'pending?)))))

    ;;; Drawing

    (define ink (qb-palette-color 'ink))
    (define muted (qb-palette-color 'muted-ink))
    (define paper (qb-palette-color 'canvas-bg))
    (define panel (qb-palette-color 'panel-bg))
    (define border (qb-palette-color 'panel-border))
    (define drop-glow '(255 236 130 255)) ; shows on a block of any color

    (define (with-alpha color alpha)
      (list (car color) (cadr color) (list-ref color 2) alpha))

    ;; Text that shrinks to fit a width, down to the smallest size that can be read. What still does not fit is cut off.
    (define (draw-text text x y width color)
      (let ((scale (clamp (/ width (max 1 (* 6 (string-length text)))) 1 2)))
        (apply km/text (cut-text text width scale) x y scale color)))

    (define (cut-text text width scale)
      (let ((room (max 0 (exact (floor (/ width (* 6 scale)))))))
        (if (<= (string-length text) room) text (string-copy text 0 room))))

    ;; A shape for a kind of slot: points at both ends for a condition, and round ends for a value.
    (define (draw-shape kind x y w h color)
      (let* ((r (/ (min w h) 2)) (right (+ x w)) (middle (+ y (/ h 2))))
        (apply km/rect (+ x r) y (- w (* 2 r)) h color)
        (cond ((eq? kind 'condition)
               (apply km/triangle x middle (+ x r) y (+ x r) (+ y h) color)
               (apply km/triangle right middle (- right r) y (- right r) (+ y h) color))
              (else
               (apply km/circle (+ x r) middle r color)
               (apply km/circle (- right r) middle r color)))))

    (define (draw-framed-shape kind x y w h frame frame-color color)
      (draw-shape kind x y w h frame-color)
      (draw-shape kind (+ x frame) (+ y frame) (- w (* 2 frame)) (- h (* 2 frame)) color))

    ;; Draws items from lay-out in a block at (x, y). `frame-of` gives a slot's frame from its slot path, kind, and
    ;; contents, as (thickness color).
    (define (draw-items items x y width frame-of)
      (let ((scale (items-scale items width)))
        ;; Text is in the color that shows on what is under it.
        (let loop ((items items) (text-colors (list paper)))
          (when (pair? items)
            (let* ((item (car items)) (level (list-ref item 3)))
              (define (color-at level)
                (if (or (= level 0) (null? (cdr text-colors)))
                    (car (reverse text-colors))
                    (list-ref text-colors (- (length text-colors) level 1))))
              (if (eq? (car item) 'text)
                  (let ((left (+ x text-inset (* scale (cadr item)))))
                    (apply km/text (cut-text (list-ref item 4) (- (+ x width -4) left) scale)
                           left (+ y (/ (- line-height (* 7 scale)) 2)) scale (color-at level))
                    (loop (cdr items) text-colors))
                  (let* ((rect (slot-rect item x y width scale))
                         (kind (list-ref item 5))
                         (contents (list-ref item 6))
                         (filled? (or (pair? contents) (symbol? contents)))
                         (frame (frame-of (list-ref item 4) kind contents)))
                    (when rect
                      (draw-framed-shape kind (car rect) (cadr rect) (list-ref rect 2) (list-ref rect 3)
                                         (car frame) (cadr frame)
                                         (cond ((not filled?) paper)
                                               ((eq? kind 'condition) (type-color '=))
                                               (else (type-color '+)))))
                    (loop (cdr items)
                          (cons (if filled? paper ink)
                                (list-tail text-colors (- (length text-colors) level 1)))))))))))

    (define (plain-frame slot-path kind contents) (list 1 (if (pair? contents) paper border)))

    (define (draw-panel x y w h fill active?)
      (apply km/rect x y w h fill)
      (apply km/rect-lines x y w h (if active? 2 1) (if active? (qb-palette-color 'accent-teal) border)))

    (define (draw-category-names room)
      (let ((line (palette-line-height room)))
        (map-categories
         room
         (lambda (category y)
           (draw-text (cadr category) (* 2 gap) (+ y (/ (- line 14) 2)) (- (palette-width) (* 2 gap))
                      (cdr (assq (car category) category-colors)))))))

    ;; A block, with a tab below that fits the notch at the top of the next one, or the line for a gap in one.
    (define (draw-line room line y)
      (let* ((row (car line)) (node (list-ref line 3)) (body (list-ref line 4)) (items (list-ref line 5))
             (x (indent-x (list-ref line 2)))
             (w (line-width line))
             (h line-height)
             (color (type-color (car node)))
             (chosen? (and (= body 0) (= row (selected room)))))
        (define (frame-of slot-path kind contents)
          (cond ((and chosen? (equal? slot-path (slot room))) (list 3 ink))
                ((and (drag-active? room) (accepts? room (list (list 0 0 0 0 'slot row slot-path) kind)))
                 (list 3 drop-glow))
                (else (plain-frame slot-path kind contents))))
        (apply km/rect x y w h color)
        (apply km/rect (+ x 14) y 16 3 panel)
        (apply km/rect (+ x (if (pair? (block-bodies node)) (+ indent 15) 15)) (+ y h) 14 3 color)
        (apply km/rect-lines x y w h (if (and chosen? (not (slot room))) 3 1) (if chosen? ink border))
        (draw-items items x y w frame-of)
        (draw-step room line x y w)))

    ;; Frames the running block, and shows its answer. The pass goes on the repeat around it, or if the repeat is
    ;; elsewhere, on the block itself.
    (define (draw-step room line x y w)
      (let* ((p (room-blocks-player room)) (lit (room-blocks-highlight room)) (path (cadr line))
             (tag-x (if (= (car line) (selected room)) (- (nudge-left) 68) (nudge-left))))
        (when (and lit (= (list-ref line 4) 0))
          (let ((holder (repeat-around room lit)) (here? (equal? path lit)))
            (when here?
              (let ((frame (if (player-new-step? p) 7 4)))
                (apply km/rect-lines (- x frame) (- y 2) (+ w (* 2 frame)) (+ line-height 4) frame (player-color p))))
            (cond ((and here? (player-answer p)) (draw-tag (player-answer p) tag-x (+ y 6) 64))
                  ((and (player-pass p) (if holder (equal? path holder) here?))
                   (draw-tag (player-pass p) tag-x (+ y 6) 64)))))))

    ;; The path of the nearest repeat that holds the block at `path`, or #f.
    (define (repeat-around room path)
      (and (> (length path) 2)
           (let ((up (holder-of (holder-of path))))
             (if (eq? 'repeat (car (block-at-path (room-blocks-blocks room) up))) up (repeat-around room up)))))

    (define (draw-failure room)
      (let ((note (failure-note room))) (when note (apply draw-bubble note))))

    (define (button-text room action)
      (case action
        ((starter) "Starter (F2)")
        ((view) (if (eq? (view room) 'split) "Hide Code (Tab)" "Show Code (Tab)"))
        (else "Open in Code (E)")))

    (define (draw-target room x y w h action . args)
      (case action
        ((palette)
         (let* ((type (car args))
                (kind (block-slot-kind type))
                (color (type-color type))
                (frame (cond ((not (equal? type (list-ref (palette-types room) (palette room)))) 0)
                             ((eq? (focus room) 'palette) 3)
                             (else 1))))
           (cond (kind (draw-framed-shape kind x y w h frame ink color))
                 (else
                  (apply km/rect x y w h color)
                  (when (> frame 0) (apply km/rect-lines x y w h frame ink))))
           (draw-text (block-palette-label type) (+ x (if kind 16 10)) (+ y (/ (- h 14) 2)) (- w (if kind 30 16))
                      paper)))
        ((run pause next speed) (apply player-draw-target (room-blocks-player room) x y w h action args))
        ((nudge) (qb-draw-pill x y w h (if (= (car args) 1) ">" "<") paper ink))
        (else
         (qb-draw-pill x y w h (button-text room action)
                       (qb-palette-color (case action
                                           ((graduate) 'accent-plum)
                                           (else 'muted-ink)))
                       paper))))

    ;; Draws syntax-highlighted Scheme using the lines and tokens cached in show!.
    (define (draw-code room x y w h)
      (let* ((layout (code-layout room)) (scale (car layout)) (first (cadr layout)))
        (draw-panel x y w h panel #f)
        (km/push-clip x y w h)
        (unless (null? (code-lines room))
          (let loop ((lines (list-tail (code-lines room) first)) (tokens (list-tail (code-tokens room) first))
                     (n 0))
            (when (and (pair? lines) (pair? tokens) (< n (list-ref layout 2)))
              (let* ((p (room-blocks-player room)) (span (player-span p))
                     (part (and span (span-on-line span (+ first n) (car lines)))))
                (when part
                  (apply km/rect (+ x gap (* 6 scale (car part))) (+ y gap (* scale (- (* n 10) 1.5)))
                         (* 6 scale (- (cdr part) (car part))) (* 10 scale)
                         (with-alpha (player-color p) (if (player-new-step? p) 190 110)))))
              (scheme-draw-highlighted-line (car lines) (car tokens) (+ x gap) (+ y gap (* n 10 scale)) 0
                                            (string-length (car lines)) scale)
              (loop (cdr lines) (cdr tokens) (+ n 1)))))
        (draw-text "Read only. Click a line to edit it in Code" (+ x gap) (- (+ y h) 19) (- w (* 2 gap)) muted)
        (km/pop-clip)))

    ;; The edges of the turtle and everything it drew, (left top right bottom), always with the middle of its world.
    (define (drawing-edges ops x y)
      (let loop ((ops ops) (left (min -10 (- x 10))) (top (min -10 (- y 10))) (right (max 10 (+ x 10)))
                 (bottom (max 10 (+ y 10))))
        (if (null? ops)
            (list left top right bottom)
            (let* ((op (cdr (car ops)))
                   (x0 (car op)) (y0 (cadr op)) (x1 (list-ref op 2)) (y1 (list-ref op 3)) (r (list-ref op 4)))
              (loop (cdr ops) (min left (- x0 r) x1) (min top (- y0 r) y1)
                    (max right (+ x0 r) x1) (max bottom (+ y0 r) y1))))))

    ;; The same distance from the middle on every side, and at least the size of the canvas, so that what moves in the
    ;; drawing does not move the view.
    ;; ponytail: a moving picture bigger than the canvas still changes size; remember the biggest one if that shows.
    (define (steady-edges edges w h)
      (let ((across (max (- (/ w 2) gap) (- (car edges)) (list-ref edges 2)))
            (along (max (- (/ h 2) gap) (- (cadr edges)) (list-ref edges 3))))
        (list (- across) (- along) across along)))

    ;; Scales the whole drawing to fit, but never makes a small one more than twice as big.
    (define (draw-turtle ops turtle moving? x y w h)
      (let* ((edges (drawing-edges ops (car turtle) (cadr turtle)))
             (edges (if moving? (steady-edges edges w h) edges))
             (left (car edges)) (top (cadr edges)) (right (list-ref edges 2)) (bottom (list-ref edges 3))
             (scale (min 2 (/ (max 1 (- w (* 2 gap))) (- right left)) (/ (max 1 (- h (* 2 gap))) (- bottom top))))
             (dx (- (+ x (/ w 2)) (* scale (/ (+ left right) 2))))
             (dy (- (+ y (/ h 2)) (* scale (/ (+ top bottom) 2)))))
        (for-each
         (lambda (op)
           (let ((x0 (+ dx (* scale (list-ref op 1)))) (y0 (+ dy (* scale (list-ref op 2))))
                 (r (* scale (list-ref op 5))) (thick (max 1 (* scale (list-ref op 6)))) (color (list-tail op 7)))
             (case (car op)
               ((line)
                (apply km/line x0 y0 (+ dx (* scale (list-ref op 3))) (+ dy (* scale (list-ref op 4))) thick color))
               ((dot) (apply km/circle x0 y0 r color))
               (else (apply km/circle-lines x0 y0 r thick color)))))
         ops)
        (turtle-marker (+ dx (* scale (car turtle))) (+ dy (* scale (cadr turtle))) (list-ref turtle 2))))

    (define (status-line room)
      (let ((status (qb/sandbox-result)) (p (room-blocks-player room)))
        (define (get key) (cdr (assq key status)))
        (cond ((get 'pending?) "Running...")
              ((not (player-own? p)) "Press R to run your blocks")
              ((player-failed? p) (error-details (get 'error)))
              ((player-active? p) (player-status p))
              ((player-stopped? p) "Stopped")
              ((not (get 'ok?)) (error-details (get 'error)))
              ((get 'truncated-draw?) "That is a lot of drawing! Here is the first part")
              ((get 'truncated-audio?) "That is a lot of sound! Here is the first part")
              (else "Done"))))

    (define (draw-canvas room x y w h)
      (let ((status-y (- (+ y h) 26)))
        (draw-panel x y w h paper #f)
        (km/push-clip x y w h)
        (draw-turtle (qb/sandbox-turtle-ops) (cdr (assq 'turtle (qb/sandbox-playback)))
                     (player-draws (room-blocks-player room)) x y w (max 40 (- h 30)))
        (draw-text (status-line room) (+ x gap) (+ status-y 4) (- w (* 2 gap)) muted)
        (km/pop-clip)))

    (define (draw-right room)
      (let ((x (right-left)) (w (right-width)))
        (cond ((eq? (view room) 'canvas) (draw-canvas room x top w (right-height)))
              (else
               (draw-canvas room x top w (split-height))
               (draw-code room x (code-top) w (split-height))))))

    (define (draw-drag-overlays room)
      (when (drag-active? room)
        (let ((kind (drag-kind room))
              (payload (drag-payload room))
              (drop (drag-drop room)))
          (when (memq kind '(stack slot))
            (let ((over? (eq? drop 'delete))
                  (terra (qb-palette-color 'accent-terracotta)))
              (apply km/rect gap top (palette-width) (pane-height) (with-alpha terra (if over? 65 28)))
              (when over?
                (apply km/rect-lines gap top (palette-width) (pane-height) 3 terra))
              (qb-draw-pill (+ gap 8) (- (+ top (pane-height)) 38) (- (palette-width) 16) 28
                            "Drop here to remove" (with-alpha terra (if over? 235 190)) paper)))
          (when (and (pair? drop) (not (eq? (car drop) 'slot)))
            (let ((lx (cadr drop))
                  (ly (list-ref drop 2))
                  (lw (list-ref drop 3))
                  (teal (qb-palette-color 'accent-teal)))
              (apply km/rect lx (- ly 2) lw 4 teal)
              (apply km/circle lx ly 5 teal)))
          ;; The slot that it would go in is filled with a color.
          (when (and (pair? drop) (eq? (car drop) 'slot))
            (let ((rect (list-tail drop 3)))
              (draw-shape (car (dragged-contents room)) (car rect) (cadr rect) (list-ref rect 2) (list-ref rect 3)
                          (with-alpha drop-glow 200))))
          (let* ((piece (dragged-contents room))
                 (node (cond (piece #f)
                             ((eq? kind 'stack) (block-at-path (room-blocks-blocks room) payload))
                             (else (block-default-node payload))))
                 (items (cond (piece (lay-out (list (list 0 (car piece))) (cdr piece)))
                              (node (lay-out (parts-of node #f '()) node))
                              (else '())))
                 (gw (min 240 (+ (* 2 (+ text-inset 2)) (* 2 (items-width items)))))
                 ;; What goes in a slot hangs below the pointer, so that the slot can be seen.
                 (gx (if piece (drag-x room) (- (drag-x room) (/ gw 2))))
                 (gy (if piece (+ (drag-y room) 6) (- (drag-y room) (/ row-height 2)))))
            (when node
              (apply km/rect gx gy gw row-height (with-alpha (type-color (car node)) 185))
              (apply km/rect-lines gx gy gw row-height 2 (with-alpha ink 200)))
            (draw-items items gx gy gw plain-frame)))))

    (define (draw-field room)
      (let ((field (room-blocks-editing? room)) (rect (field-rect room)))
        (when rect
          (let* ((x (car rect)) (y (cadr rect)) (w (list-ref rect 2)) (h (list-ref rect 3))
                 (text (field-text field))
                 (skip (field-skip field rect))
                 (end (min (string-length text) (+ skip (field-columns rect))))
                 (left (+ x 8)))
            (cond
             ((null? (field-choices field))
              (qb-draw-text-field x y w h (string-copy text skip end) (- (field-at field) skip) (field-all? field)))
             (else
              (for-each
               (lambda (target)
                 (when (eq? (list-ref target 4) 'choose)
                   (let* ((y (cadr target)) (h (list-ref target 3)) (n (list-ref target 5)) (chosen? (= n (field-at field))))
                     (apply km/rect x y w h (if chosen? border paper))
                     (draw-text (choice-label (list-ref (field-choices field) n)) left (+ y (/ (- h 14) 2))
                                (- w 16) ink)
                     (apply km/rect-lines x y w h (if chosen? 2 1) (if chosen? ink border)))))
               (field-targets room))))))))

    (define (room-blocks-draw room)
      (apply km/clear paper)
      (draw-panel gap top (palette-width) (pane-height) panel (eq? (focus room) 'palette))
      (draw-panel (stack-left) top (stack-width) (pane-height) panel (eq? (focus room) 'stack))
      (draw-category-names room)
      (when (null? (rows room))
        (draw-text "Press A to add a block" (+ (stack-left) gap) (+ top gap 10) (- (stack-width) (* 2 gap)) muted))
      (map-lines room (lambda (line y) (draw-line room line y)))
      (for-each (lambda (target) (apply draw-target room target))
                (append (palette-targets room) (nudge-targets room) (button-targets)))
      (draw-right room)
      (draw-failure room)
      (draw-field room)
      (when (message room)
        (qb-draw-pill (+ (stack-left) 8) (- (+ top (pane-height)) 38) (- (stack-width) 16) 28 (message room) ink paper))
      (draw-drag-overlays room)
      (qb-draw-room-header "Blocks" (starter-name room)
                           (if (room-blocks-editing? room)
                               "Enter: save  Tab: next slot  Esc: cancel"
                               "P: palette  S: slot  Enter: edit  Arrows: change  [ ]: time  Esc: rooms")))))
