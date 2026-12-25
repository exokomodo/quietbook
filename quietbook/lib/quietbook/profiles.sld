;;; (quietbook profiles) — who is using QuietBook, and what the Parent Menu has set.
(define-library (quietbook profiles)
  (export profiles-new profiles-add! profiles-switch! profiles-active-slug profiles-active-name profiles-list
          profiles-littles? profiles-set-littles! profiles-littles-room profiles-set-littles-room!
          profiles-no-screen? profiles-set-no-screen! profiles-write-enabled? profiles-set-write-enabled!
          profiles-parent-menu-open? profiles-set-parent-menu-open!
          profiles-slugify profiles->sexp sexp->profiles profiles-save! profiles-load!)
  (import (scheme base) (scheme char) (scheme read) (scheme write) (quietbook host))
  (begin
    ;; Where the settings are saved. No kid may have this slug, because it would share the directory.
    (define shared-slug "shared")
    (define filename "profiles.dron")

    (define-record-type <profiles>
      (make-profiles list active-slug littles? littles-room no-screen? write-enabled? parent-menu-open?)
      profiles?
      (list profiles-list set-list!) ; of (slug . display-name), oldest first
      (active-slug profiles-active-slug set-active-slug!)
      (littles? profiles-littles? profiles-set-littles!)
      (littles-room profiles-littles-room set-littles-room!)
      (no-screen? profiles-no-screen? profiles-set-no-screen!)
      (write-enabled? profiles-write-enabled? profiles-set-write-enabled!)
      (parent-menu-open? profiles-parent-menu-open? profiles-set-parent-menu-open!))

    (define (profiles-new)
      (make-profiles (list (cons "explorer" "Explorer")) "explorer" #f 'art #f #f #f))

    (define (profiles-active-name p)
      (cdr (assoc (profiles-active-slug p) (profiles-list p))))

    (define (littles-room? room) (and (memq room '(art music)) #t))

    (define (profiles-set-littles-room! p room)
      (unless (littles-room? room)
        (error "profiles-set-littles-room!: expects art or music" room))
      (set-littles-room! p room))

    (define slug-chars (string->list "abcdefghijklmnopqrstuvwxyz0123456789_-"))
    (define (slug-char? ch) (and (memv ch slug-chars) #t))

    ;; Always a safe directory name: a-z, 0-9, _ and -, with "kid" if nothing is left. Short enough that a number can
    ;; follow it within the storage limit of 64.
    (define (profiles-slugify name)
      (let loop ((chars (string->list name)) (slug '()))
        (if (or (null? chars) (= (length slug) 40))
            (if (null? slug) "kid" (list->string (reverse slug)))
            (let ((ch (if (char=? (car chars) #\space) #\- (char-downcase (car chars)))))
              (loop (cdr chars)
                    (if (slug-char? ch) (cons ch slug) slug))))))

    (define (free-slug slug taken)
      (let loop ((n 1))
        (let ((candidate (if (= n 1) slug (string-append slug "-" (number->string n)))))
          (if (or (equal? candidate shared-slug) (assoc candidate taken))
              (loop (+ n 1))
              candidate))))

    (define (blank? name)
      (let loop ((chars (string->list name)))
        (or (null? chars) (and (char-whitespace? (car chars)) (loop (cdr chars))))))

    ;; Returns the new slug, or #f for a blank name. The active profile does not change.
    (define (profiles-add! p name)
      (and (not (blank? name))
           (let ((slug (free-slug (profiles-slugify name) (profiles-list p))))
             (set-list! p (append (profiles-list p) (list (cons slug name))))
             slug)))

    ;; #f and no change if there is no such profile.
    (define (profiles-switch! p slug)
      (and (assoc slug (profiles-list p))
           (begin (set-active-slug! p slug) #t)))

    ;; Proper lists only, so that the text is DRON as well as Scheme. An open Parent Menu is not saved, because a restart
    ;; must not leave it open for a kid.
    (define (profiles->sexp p)
      `((profiles ,@(map (lambda (entry) (list (car entry) (cdr entry))) (profiles-list p)))
        (active ,(profiles-active-slug p))
        (littles? ,(profiles-littles? p))
        (littles-room ,(profiles-littles-room p))
        (no-screen-music? ,(profiles-no-screen? p))
        (write-enabled? ,(profiles-write-enabled? p))))

    ;; Slugs become directory names, so a slug from a file is checked again.
    (define (saved-profile? entry)
      (and (list? entry)
           (= (length entry) 2)
           (string? (car entry))
           (string? (cadr entry))
           (<= (string-length (car entry)) 64)
           (not (equal? (car entry) shared-slug))
           (> (string-length (car entry)) 0)
           (let loop ((chars (string->list (car entry))))
             (or (null? chars) (and (slug-char? (car chars)) (loop (cdr chars)))))))

    ;; Anything missing or wrong keeps its default.
    (define (sexp->profiles sexp)
      (let ((p (profiles-new)))
        (define (field key)
          (let ((entry (and (list? sexp) (assq key (filter-pairs sexp)))))
            (if (and entry (list? entry)) (cdr entry) '())))
        (define (restore! key valid? set!)
          (let ((values (field key)))
            (when (and (pair? values) (valid? (car values)))
              (set! p (car values)))))
        (let loop ((entries (field 'profiles)) (kept '()))
          (cond ((pair? entries)
                 (loop (cdr entries)
                       (if (and (saved-profile? (car entries)) (not (assoc (caar entries) kept)))
                           (cons (apply cons (car entries)) kept)
                           kept)))
                ((pair? kept)
                 (set-list! p (reverse kept))
                 (set-active-slug! p (caar (profiles-list p))))))
        (restore! 'active string? profiles-switch!)
        (restore! 'littles? boolean? profiles-set-littles!)
        (restore! 'littles-room littles-room? profiles-set-littles-room!)
        (restore! 'no-screen-music? boolean? profiles-set-no-screen!)
        (restore! 'write-enabled? boolean? profiles-set-write-enabled!)
        p))

    (define (filter-pairs items)
      (cond ((null? items) '())
            ((pair? (car items)) (cons (car items) (filter-pairs (cdr items))))
            (else (filter-pairs (cdr items)))))

    ;; #f if the file could not be written.
    (define (profiles-save! p)
      (let ((out (open-output-string)))
        (write (profiles->sexp p) out)
        (qb/storage-save! shared-slug filename (get-output-string out))))

    ;; Returns the saved profiles, or new ones if there are none or the file is damaged.
    (define (profiles-load!)
      (let ((text (qb/storage-load shared-slug filename)))
        (sexp->profiles (and text (guard (e (#t #f)) (read (open-input-string text)))))))))
