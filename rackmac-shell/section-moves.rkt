#lang racket/base
;; Moving a heading, with all under it, under another one of the same file or of another file in the person's folders (rackmac #1023). A part that brings a kind of text says
;; where a section begins and ends, and how it reads under another heading, under the name of its kind:
;;
;;   (register! 'text-sections 'org (section-format find headings move))
;;
;; Rackmac offers the headings, reads the files and writes both. The files are those that it lists, so the kind has `text-tasks` too, and the grant is the same.
;; For Markdown notes it knows this itself (note-sections.rkt), and also changes the links in all notes that lead to what is moved (rackmac #905).
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon signal-peek) (only-in "../rally/rally/editor.rkt" rope->string sel-range-from selection-cursor selection-main)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document? document-text)
         (only-in "commands.rkt" read-only-document?) "entries.rkt" "file-names.rkt" "files.rkt" "folders.rkt" "menus.rkt" "note-changes.rkt" "note-sections.rkt" "note-texts.rkt" (only-in "note-links.rkt" same-file?) (only-in "outline.rkt") "picker.rkt" "text-tasks.rkt"
         "typing.rkt" "workspace.rkt")
(provide move-section
         (contract-out
          ;; For what takes sections out of a text, each a (list from to title), in order, and puts them elsewhere in it: the text without them, and the edits of the whole one, when `words` go to
          ;; the place `at` of that.
          [without-sections (-> string? list? string?)]
          [edits-around (-> list? exact-nonnegative-integer? string? list?)]
          [change-here! (-> view-id? string? list? any)]                       ; raises when the view has another text by now
          [heading-place (-> context? exact-nonnegative-integer?)]
          ;; work: for a thread of its own; it gives what is then to do on the window's. what: says what was not done, when either fails
          [beside-the-window! (-> string? (-> procedure?) void?)]))

(define-registry-kind text-sections
  #:key symbol? #:value section-format? #:role 'task #:access '(notes tasks)
  #:doc "Says what is a section of a text of a kind, and how one is moved to another place or file.")

(define (kind-of ctx) (let ([r (context-record ctx)]) (and r (document? (document-record-value r)) (document-record-kind r))))
(define (format-here ctx) (let ([kind (kind-of ctx)]) (and kind (context-view ctx) (not (read-only-document? (context-record ctx))) (if (eq? kind 'markdown) note-sections (own-format 'text-sections kind)))))

;; The heading of the row that was chosen in the outline, or else where the caret is.
(define (heading-place ctx)
  (define s (context-subject ctx))
  (define chosen (or (subject-focus s) (let ([all (subject-selection s)]) (and (pair? all) (first all)))))
  (define v (if (presented? chosen) (presented-value chosen) chosen))
  (if (outline-entry? v)
      (outline-entry-position v)
      (sel-range-from (selection-main (or (view-state-selection (view-of (context-workspace ctx) (context-view ctx))) (selection-cursor 0))))))

;; Where a section can go: path is of the file, or #f for one that was never saved; place is a heading's, or #f for the top level.
(struct target (path text place title where) #:transparent)
;; others: of a note, what gives (list index other-notes) for section-to-note, once the other one is known; else #f.
(struct offer (from to title targets others))

(define-command (move-section)
  #:title "Move &Heading To\u2026" #:repeatable? #f #:applies format-here
  #:help "Moves the heading at the caret, with all under it, under another heading, in this file or in another one in your folders of notes."
  (let* ([view (context-view ctx)] [kind (kind-of ctx)] [format-of-it (format-here ctx)] [place (heading-place ctx)] [text (rope->string (document-text (context-value ctx)))]
         [source (document-record-source (context-record ctx))] [path (and (path? source) source)])
    (define (work notes left-out)
      (with-handlers ([exn:fail? values])
        (define its ((section-format-find format-of-it) text place))
        (and its (offer (first its) (second its) (third its)
                        (append* (targets-in format-of-it path text (first its) (second its))
                                 (for/list ([n (in-list notes)] #:unless (and path (same-file? (note-text-path n) path)))
                                   (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: the headings of ~a were not read: ~a" (note-text-path n) (exn-message e)) '())])
                                     (targets-in format-of-it (note-text-path n) (note-text-text n) #f #f))))
                        (and (eq? kind 'markdown) path (lambda (to-path) (others-of notes left-out path to-path)))))))
    (define (ask! found)
      (cond [(exn? found) (tell! (format "The heading was not moved: ~a" (exn-message found)))]
            [(not found) (tell! "There is no heading here.")]
            [else
             (define targets (list->vector (offer-targets found)))
             (void (pick! (pick-request (format "Move \u201C~a\u201D To" (offer-title found)) "Under which heading" #f
                                        (for/list ([t (in-vector targets)] [i (in-naturals)]) (candidate i (target-title t) (target-where t) #f)) #f "")
                          (lambda (answer) (when answer (go! view format-of-it path text place found (vector-ref targets (candidate-key answer)))))))]))
    (call-soon
     (lambda ()
       (call-with-notes! #:tasks? #t
         (lambda (files)
           (define (its-kind? f) (eq? kind (document-kind-name (kind-for (string->path (cadr (grant-request f)))))))
           (with-note-texts! (filter its-kind? files) work ask!)))))))

;; Without the two notes that the section goes between. Its own is in the index also when it is in none of the folders.
(define (others-of notes left-out path to-path)
  (define (one-of-them? p) (or (same-file? p path) (same-file? p to-path)))
  (list (notes-index notes (if (ormap (lambda (n) (same-file? (note-text-path n) path)) notes) left-out (cons path left-out)))
        (for/list ([n (in-list notes)] #:unless (one-of-them? (note-text-path n))) (list (note-text-path n) (note-text-text n) (note-text-links n)))))

;; Each heading by the way to it, which begins with the file when that is another one, so that typing a file's name finds what is in it; and the file itself, for the top level.
;; from, to: what is moved, in the file that it is in, which is not offered; #f in others.
(define (targets-in format-of-it path text from to)
  (define name (if path (name-of path) "This file"))
  (define headings (filter (lambda (h) (not (and from (<= from (outline-entry-position h)) (< (outline-entry-position h) to)))) ((section-format-headings format-of-it) text)))
  (define-values (rows _way)
    (for/fold ([rows '()] [way '()]) ([h (in-list headings)])       ; way: the headings around it, the innermost first
      (define around (dropf way (lambda (w) (>= (outline-entry-level w) (outline-entry-level h)))))
      (define all (cons h around))
      (values (cons (target path text (outline-entry-position h) (string-join (append (if from '() (list name)) (map outline-entry-title (reverse all))) " \u203A ") #f) rows) all)))
  (cons (target path text #f name "At the top level, at the end") (reverse rows)))

;; path, text, place: of the file that it is in, and where the caret was. The part reads both texts, on a thread beside the window's.
(define (go! view format-of-it path text place found to)
  (define not-moved (format "\u201C~a\u201D was not moved" (offer-title found)))
  (define-values (from end) (values (offer-from found) (offer-to found)))
  (define here? (or (not (target-path to)) (and path (same-file? (target-path to) path))))
  ;; in the same file: the text without the section, and a place in it
  (define (without i) (if (and i (>= i end)) (- i (- end from)) i))
  (define its (list (list from end (offer-title found))))
  (define between-notes (and (not here?) (offer-others found)))
  (define (work) (if between-notes (work-between-notes) (work-by-format)))
  (define (work-between-notes)
    (define-values (index others) (apply values (between-notes (target-path to))))
    (define answer (section-to-note index #:text text #:path path #:place place #:to (target-text to) #:to-path (target-path to) #:to-place (target-place to) #:others others))
    (when (string? answer) (raise-user-error answer))
    (define-values (from-edits to-edits other-edits) (apply values answer))
    (define texts (for/hash ([o (in-list others)]) (values (first o) (second o))))
    (lambda ()
      (move-section! (offer-title found) #:to (note-change (target-path to) (target-text to) to-edits) #:from (note-change path text from-edits)
                     #:also (for/list ([o (in-list other-edits)]) (note-change (car o) (hash-ref texts (car o)) (cdr o))))
      (say-moved! (length other-edits))))
  (define (work-by-format)
    (define answer ((section-format-move format-of-it) text place (if here? (without-sections text its) (target-text to)) (if here? (without (target-place to)) (target-place to))))
    (when (string? answer) (raise-user-error answer))
    (define-values (at words) (apply values answer))
    (lambda ()
      (cond
        [here? (change-here! view text (edits-around its at words))]
        [(not path) (raise-user-error "save this file first, so that the move can be taken back")]
        [else (move-section! (offer-title found) #:to (note-change (target-path to) (target-text to) (list (list at at words))) #:from (note-change path text (list (list from end ""))))])
      (say-moved! 0)))
  (define (say-moved! others)
    (change-workspace!
     (message-change (make-message (string-append (format "\u201C~a\u201D is now ~a." (offer-title found)
                                                            (cond [(target-place to) (format "under \u201C~a\u201D" (target-title to))] [here? "at the top level"] [else (format "in \u201C~a\u201D" (target-title to))]))
                                                    (cond [(zero? others) ""] [(= others 1) " Links were changed in 1 other note."] [else (format " Links were changed in ~a other notes." others)])
                                                    (if here? "" " Undo Rename, Move or Replace in the menu File takes it back."))))))
  (beside-the-window! not-moved work))

(define (without-sections text all)
  (define-values (parts at) (for/fold ([parts '()] [at 0]) ([s (in-list all)]) (values (cons (substring text at (first s)) parts) (second s))))
  (string-append* (reverse (cons (substring text at) parts))))
(define (edits-around all at words)
  (define (take s) (list (first s) (second s) ""))
  (let loop ([all all] [gone 0] [edits '()])          ; gone: how much of the text the sections before had
    (define s (and (pair? all) (first all)))
    (if (and s (> at (- (first s) gone)))
        (loop (rest all) (+ gone (- (second s) (first s))) (cons (take s) edits))
        (append (reverse edits) (list (list (+ at gone) (+ at gone) words)) (map take all)))))
(define (change-here! view text edits)
  (define now (view-record (signal-peek workspace-signal) view))
  (unless (and now (string=? text (rope->string (document-text (document-record-value now))))) (raise-user-error "the file was changed meanwhile"))
  (unless (memq (send-edits! view 'replace-text edits) '(done running)) (raise-user-error "the file cannot be changed now")))
(define (beside-the-window! what work)
  (void (spawn-task #:name 'move-section
          (lambda (_w)
            (define then (with-handlers ([exn:fail? (lambda (e) (lambda () (raise e)))]) (work)))
            (try! what then)))))

(void (register! 'menu-item 'move-section (menu-item (list 'when-it-applies 'move-section) 'edit 60 10)))
