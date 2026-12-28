#lang racket/base
;; The copies that OneDrive, iCloud, Dropbox and the like leave in a folder of notes when a note was changed in two places (rackmac #768). They are found by
;; their names each time the folders are listed. Two copies of a log are made one at once, with every line of both. Of others the person is told, and says in a window what stays
;; where they differ. The copy goes to the trash only after the note has what was chosen, and only while it is as it was when it was read.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" button call-soon column computed open-window radio-group row scroll-area signal signal-observe! signal-peek signal-ref signal-set! text window-close!
                  window-closed? window-to-front! window?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-sheets/encoding.rkt" utf-8->text) (only-in "../rackmac-kernel/part/kernel.rkt" file-trash! folder-file) "../rackmac-notes/conflicts.rkt"
         "files.rkt" "folders.rkt" "look.rkt" "menus.rkt" "note-changes.rkt" "note-texts.rkt" "version-store.rkt" "versions.rkt" "workspace.rkt")
(provide merge-copies
         (contract-out
          [conflicts-signal any/c]                             ; its value: the pairs that wait for the person, a list of (list note copy), as paths
          [merging-window (-> (or/c #f window?))]))            ; while it is open

(define conflicts-signal (signal '()))
(define told (make-hash))             ; copy -> #t: the person hears of each once

;; (list note copy sure?) of all folders.
(define (pairs-of paths)
  (define by-folder (for/fold ([all (hash)]) ([p (in-list paths)]) (hash-update all (path-only p) (lambda (its) (cons (name-of p) its)) '())))
  (sort (for*/list ([(folder names) (in-hash by-folder)] [c (in-list (conflicts-among names))]) (list (build-path folder (first c)) (build-path folder (second c)) (third c)))
        path<? #:key second))
(define listed (computed (lambda () (for/list ([p (in-list (sort (hash-keys (listed-notes)) string<?))]) (string->path p))) #:equal? equal?))

(define (look! paths)
  (define pairs (pairs-of paths))
  (cond
    [(null? pairs) (signal-set! conflicts-signal '())]
    [else
     (define wanted (for*/hash ([p (in-list pairs)] [path (in-list (take p 2))]) (values path #t)))
     (define files (for/list ([(path file) (in-hash (listed-notes))] #:when (hash-has-key? wanted (string->path path))) file))
     (define (look notes _left-out)
       (define texts (for/hash ([n (in-list notes)]) (values (note-text-path n) (note-text-text n))))
       (for*/list ([p (in-list pairs)] [a (in-value (hash-ref texts (first p) #f))] [b (in-value (hash-ref texts (second p) #f))]
                   #:when (and a b (or (third p) (alike? a b))))
         (list (first p) (second p) a b (merged-logs a b))))
     (with-note-texts! files look
       (lambda (found)
         (define-values (logs others) (partition fifth found))
         (define failed (filter (lambda (c) (not (merge-log! c))) logs))
         (define waiting (map (lambda (c) (take c 2)) (append others failed)))
         (signal-set! conflicts-signal waiting)
         (for ([w (in-list waiting)] #:unless (hash-ref told (second w) #f))
           (hash-set! told (second w) #t)
           (tell! (format "\u201C~a\u201D was changed in two places, and there is a copy of it, \u201C~a\u201D. Choose File > Merge Conflict Copies." (name-of (first w)) (name-of (second w)))))))]))
(void (signal-observe! listed (lambda (paths) (call-soon (lambda () (look! paths))))))

;; ---- making one of two ------------------------------------------------------------------------------

;; Raises when one of the two is not as it was. The note is written first, so nothing is lost when the copy cannot go.
(define (make-one! note copy ours theirs new)
  (when (view-of-file copy) (raise-user-error (format "Close \u201C~a\u201D first." (name-of copy))))
  (unless (string=? (text-now copy) theirs) (raise-user-error (format "\u201C~a\u201D was changed meanwhile." (name-of copy))))
  (unless (string=? new ours) (change-note! (note-change note ours (list (edit-between ours new)))))
  (call-with-writing copy (lambda (g way) (file-trash! (folder-file g way)))))
(define (edit-between a b)
  (define shorter (min (string-length a) (string-length b)))
  (define from (let loop ([i 0]) (if (and (< i shorter) (char=? (string-ref a i) (string-ref b i))) (loop (add1 i)) i)))
  (define end (let loop ([k 0]) (if (and (< (+ from k) shorter) (char=? (string-ref a (- (string-length a) k 1)) (string-ref b (- (string-length b) k 1)))) (loop (add1 k)) k)))
  (list from (- (string-length a) end) (substring b from (- (string-length b) end))))

(define (merge-log! c)
  (define-values (note copy ours theirs new) (apply values c))
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the log ~a was not merged with its copy: ~a" note (exn-message e)) #f)])
    (make-one! note copy ours theirs new)
    (change-workspace! (message-change (make-message (format "\u201C~a\u201D has all lines of its copy \u201C~a\u201D now, which is in the trash." (name-of note) (name-of copy)))))
    (call-soon refresh!)
    #t))
(define (refresh!) (run-from-window! (active-view (signal-peek workspace-signal)) 'refresh-notes))

;; ---- the window -------------------------------------------------------------------------------------

(define open-one #f)
(define (merging-window) (and open-one (not (window-closed? open-one)) open-one))

;; The texts that the note had here, the newest first.
(define (earlier-texts path)
  (for*/list ([v (in-list (versions-of kept-versions path))] [bytes (in-value (version-bytes kept-versions path (version-id v)))] #:when bytes
              [s (in-value (utf-8->text bytes))] #:when s)
    s))

(define (shown-lines lines) (if (null? lines) "(nothing here)" (string-join (map (lambda (l) (if (string=? (string-trim l) "") " " l)) lines) "\n")))
(define words-of '((ours . "Keep the note\u2019s") (theirs . "Keep the copy\u2019s") (both . "Keep both")))

(define (ask! note copy)
  (when (merging-window) (window-close! open-one))
  (define-values (ours theirs) (values (text-now note) (text-now copy)))
  (define parts (differences ours theirs (earlier-texts note)))
  (define differing (filter difference? parts))
  (define answers (map (lambda (d) (signal (difference-suggested d))) differing))
  (define (merge!)
    (define done?
      (with-handlers ([exn:fail? (lambda (e) (tell! (format "The two were not merged. ~a" (exn-message e))) #f)])
        (make-one! note copy ours theirs (merged ours parts (map signal-peek answers)))
        #t))
    (window-close! window)
    (refresh!)
    (when done? (change-workspace! (message-change (make-message (format "\u201C~a\u201D is one note again. The copy is in the trash." (name-of note)))))))
  (define (one d answer n)
    (define answer-at (index-where words-of (lambda (w) (eq? (car w) (signal-peek answer)))))
    (define (side title lines) (column #:grow 1 #:gap 2 #:align 'stretch (text title #:font 'caption #:foreground 'text-2) (text (shown-lines lines) #:wrap? #t)))
    (column #:gap 6 #:align 'stretch
            (row #:gap 16 #:align 'start (side "In the note" (difference-ours d)) (side "In the copy" (difference-theirs d)))
            (radio-group #:name (format "Difference ~a" n) #:selection answer-at #:on-change (lambda (i) (signal-set! answer (car (list-ref words-of i)))) (map cdr words-of))))
  (define window
    (open-window
     (column #:grow 1 #:padding 20 #:gap 12 #:align 'stretch
             (text (format "Merge \u201C~a\u201D with its copy" (name-of note)) #:style-class 'heading)
             (text (format "The copy is \u201C~a\u201D. ~a" (name-of copy)
                           (case (length differing)
                             [(0) "Both say the same, so the copy can go."]
                             [(1) "They differ in one place. Choose what stays."]
                             [else (format "They differ in ~a places. Choose for each what stays." (length differing))]))
                   #:foreground 'text-2 #:wrap? #t)
             (scroll-area #:grow 1 (apply column #:gap 20 #:align 'stretch (for/list ([d (in-list differing)] [a (in-list answers)] [n (in-naturals 1)]) (one d a n))))
             (row #:gap 8 (column #:grow 1)
                  (button "Cancel" #:action (lambda () (window-close! window)))
                  (button "Merge" #:action merge!)))
     #:title "Merge Conflict Copies" #:width 640 #:height 520 #:min-width 420 #:min-height 300 #:menu-bar? #f #:follow-appearance window-theme))
  (set! open-one window)
  (window-to-front! window))

(define-command (merge-copies)
  #:title "Merge Conflict &Copies\u2026" #:repeatable? #f
  #:help "Makes one note of two that OneDrive, iCloud, Dropbox or another sync program left when it was changed in two places. You choose what stays where they differ."
  (call-soon
   (lambda ()
     (define waiting (signal-peek conflicts-signal))
     (if (null? waiting)
         (change-workspace! (message-change (make-message "No note has a conflict copy.")))
         (try! "The two cannot be merged" (lambda () (ask! (first (first waiting)) (second (first waiting)))))))))
(void (register! 'menu-item 'merge-copies (menu-item 'merge-copies 'file 20 15)))
