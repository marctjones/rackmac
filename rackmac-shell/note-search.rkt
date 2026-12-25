#lang racket/base
;; Two panels about all the notes in the folders that the person added: what a search found (rackmac #898), and what links to the note in front. Each has the
;; notes as rows, with the lines in question below them.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon signal signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/editor.rkt" rope->string selection-single)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-facts) (only-in "../rackmac-kernel/part/text.rkt" document? document-text)
         "entries.rkt" "files.rkt" "folders.rkt" "keys.rkt" "menus.rkt" (only-in "note-changes.rkt" note-change replace-in-notes!) "note-links.rkt" "note-texts.rkt" "panel.rkt" "panels.rkt" "workspace.rkt")
(provide search-notes replace-in-all-notes replace-what-was-found find-lost-links open-note-place
         (contract-out
          ;; Where the words are in a text, as (cons from to) in order; '() unless all of them are in it, or in `also`. Capitals do not count.
          [places-of (->* (string? (listof string?)) (string?) (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]))

;; ---- a place in a note ----------------------------------------------------------------------------------

(struct note-place (file line from to)       ; line: as it shows
  #:transparent
  #:methods gen:presentable [(define (present-text p) (note-place-line p)) (define (present-title p) (note-place-line p))])
(define-presentation-type note-place
  #:contract (lambda (v) (and (note-place? v) (grant-live? (note-place-file v)))) #:noun "place in a note" #:default 'open-note-place
  #:doc "A line of a note in one of the person's folders.")
(define (path-of file) (string->path (cadr (grant-request file))))
(define (name-of path) (path->string (path-replace-extension (file-name-from-path path) #"")))

(define-command (open-note-place [place note-place-type #:from-subject])
  #:title "Go to This Place" #:help "Opens the note, with the place chosen in it." #:repeatable? #f
  (let ([file (note-place-file place)])
    (unless (file-facts file) (raise-user-error (format "\u201C~a\u201D is not there any more." (name-of (path-of file)))))
    (call-soon (lambda ()
                 (define view (open-file! (path-of file)))
                 (define record (and view (view-record (signal-peek workspace-signal) view)))
                 (when (and record (document? (document-record-value record)))
                   ;; the note may have changed since: the line is looked for again
                   (define text (rope->string (document-text (document-record-value record))))
                   (define-values (from to) (values (note-place-from place) (note-place-to place)))
                   (define line (note-place-line place))
                   (define there? (and (<= to (string-length text)) (let-values ([(a b) (line-round text from)]) (string=? (shown-line text a b from) line))))
                   (when there? (update-view! view #:selection (selection-single from to))))))))

(define (line-round text at)
  (define start (let loop ([i at]) (if (or (zero? i) (char=? (string-ref text (sub1 i)) #\newline)) i (loop (sub1 i)))))
  (define end (let loop ([i at]) (if (or (= i (string-length text)) (memv (string-ref text i) '(#\newline #\return))) i (loop (add1 i)))))
  (values start end))
;; A long line is cut near the place.
(define (shown-line text start end at)
  (define from (if (> (- at start) 40) (- at 30) start))
  (define to (min end (+ from 120)))
  (string-append (if (> from start) "\u2026" "") (string-normalize-spaces (substring text from to)) (if (< to end) "\u2026" "")))

;; The rows for a note: each line that has one of the places, with the first of them in it.
(define most-lines 8)
(define (note-row n places)
  (define text (note-text-text n))
  (define file (note-text-file n))
  (define path (path-of file))
  (define lines
    (let loop ([places places] [past -1] [found '()])
      (cond [(null? places) (reverse found)]
            [(<= (car (first places)) past) (loop (rest places) past found)]
            [else (define-values (from to) (values (car (first places)) (cdr (first places))))
                  (define-values (start end) (line-round text from))
                  (loop (rest places) end (cons (note-place file (shown-line text start end from) from (min to end)) found))])))
  (define shown (take lines (min most-lines (length lines))))
  (define more (- (length lines) (length shown)))
  (panel-item (path->string path) (list (name-of path)) file
              (append (for/list ([p (in-list shown)]) (panel-item (note-place-from p) (list (note-place-line p)) p '() #f))
                      (if (positive? more) (list (said 'more (format "and ~a more" more))) '()))
              #t))
(define (said key words) (panel-item key (list words) words '() #f))
(define (type-of v) (cond [(grant? v) 'note-file] [(note-place? v) 'note-place] [(replacing? v) 'replacing] [else #f]))

;; ---- the search -----------------------------------------------------------------------------------------

;; One character for each, so that places stay the same.
(define (folded s) (build-string (string-length s) (lambda (i) (char-foldcase (string-ref s i)))))
(define (places-of text words [also ""])
  (define its (folded text))
  (define name (folded also))
  (define found (for/list ([w (in-list words)]) (regexp-match-positions* (regexp-quote (folded w)) its)))
  (if (for/and ([f (in-list found)] [w (in-list words)]) (or (pair? f) (regexp-match? (regexp-quote (folded w)) name)))
      (sort (append* found) (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (> (cdr a) (cdr b))))))
      '()))
;; The words that were typed; those "in quotes" stay together.
(define (words-in typed)
  (remove-duplicates (for*/list ([m (in-list (regexp-match* #px"\"([^\"]+)\"|([^\\s\"]+)" (string-normalize-nfc typed) #:match-select rest))] [w (in-value (or (first m) (second m)))]
                                 #:unless (string=? (string-trim w) ""))
                       w)))

(define (not-looked-at files)
  (define n (length files))
  (if (zero? n) '() (list (said 'left-out (format "~a not looked at: too large, or only in the cloud" (if (= n 1) "1 note was" (format "~a notes were" n)))))))
(define most-notes 300)
(define found (signal '() #:equal? eq?))
(define last-search "")
(define asked 0)
(define (search! typed)
  (define words (words-in typed))
  (set! last-search typed)
  (define (rows-for notes left-out)
    (define hits
      (for*/list ([n (in-list notes)]
                  [name (in-value (name-of (note-text-path n)))]
                  [places (in-value (places-of (note-text-text n) words name))]
                  [named? (in-value (pair? (places-of name words)))]
                  #:when (or named? (pair? places)))
        (cons (if named? 0 1) (lambda () (note-row n places)))))
    (define in-order (map cdr (sort hits < #:key car)))        ; first those whose name says it
    (define n (length in-order))
    (append (list (said 'said (string-append (case n [(0) "No note has"] [(1) "1 note has"] [else (format "~a notes have" n)]) " " (string-join words " + ")
                                             (if (> n most-notes) (format ". The first ~a:" most-notes) ""))))
            (for/list ([row (in-list in-order)] [_ (in-range most-notes)]) (row))
            (not-looked-at left-out)))
  (look! rows-for))
;; Shows what rows-for makes of all notes.
(define (look! rows-for)
  (set! asked (add1 asked))
  (define this asked)
  (signal-set! found (list (said 'looking "Looking\u2026")))
  (define w (signal-peek workspace-signal))
  (unless (panel-in-front? (shown-layout w) 'note-search) (run-from-window! (active-view w) 'show-panel 'note-search))
  (call-with-notes!
   (lambda (files) (with-note-texts! files rows-for (lambda (rows) (when (= this asked) (signal-set! found rows)))))))

(define no-folder "There is no folder of notes yet. Choose File > Add Notes Folder.")
(define-command (search-notes [words string-type #:prompt "Search all notes for" #:default (lambda (_ctx) last-search)])
  #:title "&Search All Notes\u2026" #:help "Looks for words in every note of your notes folders. Notes that have all of them are listed; words \"in quotes\" stay together."
  (cond [(not (any-notes-folder?)) (raise-user-error no-folder)]
        [(null? (words-in words)) (raise-user-error "Type a word to look for.")]
        [else (call-soon (lambda () (search! words)))]))

;; ---- replacing ------------------------------------------------------------------------------------------

;; What Replace in All Notes found. Nothing is written until this is chosen, which is the first row above all the places. changes: with the text that each
;; note had, and a note that has another one by then is left alone (note-changes.rkt).
(struct replacing (from to places changes)
  #:transparent
  #:methods gen:presentable
  [(define (present-title r) (format "Replace ~a in ~a\u2026" (counted (replacing-places r) "place") (counted (length (replacing-changes r)) "note")))
   (define (present-text r) (present-title r))])
(define-presentation-type replacing
  #:contract replacing? #:noun "words to replace" #:default 'replace-what-was-found
  #:doc "Places in the person's notes where words would be replaced.")
(define (counted n what) (format "~a ~a~a" n what (if (= n 1) "" "s")))

;; As they are typed, capitals too: what is replaced in many notes at once should be no surprise.
(define (offer-to-replace! from to)
  (define exactly (regexp (regexp-quote from)))
  (look! (lambda (notes left-out)
           (define hits
             (for*/list ([n (in-list notes)] [places (in-value (regexp-match-positions* exactly (note-text-text n)))] #:when (pair? places))
               (cons n places)))
           (append
            (cond
              [(null? hits) (list (said 'said (string-append "No note has \u201C" from "\u201D")))]
              [else
               (define changes
                 (for/list ([h (in-list hits)])
                   (note-change (note-text-path (car h)) (note-text-text (car h)) (for/list ([p (in-list (cdr h))]) (list (car p) (cdr p) to)))))
               (define offer (replacing from to (for/sum ([h (in-list hits)]) (length (cdr h))) changes))
               (cons (panel-item 'replacing (list (present-title offer)) offer '() #f)
                     (for/list ([h (in-list hits)] [_ (in-range most-notes)]) (note-row (car h) (cdr h))))])
            (not-looked-at left-out)))))

(define-command (replace-in-all-notes [words string-type #:prompt "Replace in all notes" #:default (lambda (_ctx) last-search)] [with string-type #:prompt "Replace it with"])
  #:title "Replace in All N&otes\u2026" #:repeatable? #f
  #:help "Lists the places in your notes that have these words, with the same capitals, and replaces them once you say so. Undo Rename, Move or Replace takes it back."
  (cond [(not (any-notes-folder?)) (raise-user-error no-folder)]
        [(string=? words "") (raise-user-error "Type the words to replace.")]
        [(string=? words with) (raise-user-error "The new words are the same.")]
        [else (call-soon (lambda () (offer-to-replace! words with)))]))
(define-command (replace-what-was-found [found replacing-type #:from-subject])
  #:title "Replace Them\u2026" #:help "Replaces the words in all the notes that are listed, after asking." #:repeatable? #f
  (call-soon (lambda ()
               (ask-choice #f
                           (format (if (string=? (replacing-to found) "") "Delete \u201C~a\u201D~a in ~a?" "Replace \u201C~a\u201D with \u201C~a\u201D in ~a?")
                                   (replacing-from found) (replacing-to found) (counted (length (replacing-changes found)) "note"))
                           '("Replace" "Cancel") (lambda (answer) (when (eqv? answer 0) (replace! found))) #:default 0
                           #:detail "A note that was changed since it was listed is left as it is. Undo Rename, Move or Replace takes it all back."))))
(define (replace! r)
  (define (tell! words level) (change-workspace! (message-change (make-message words #:level level))))
  (with-handlers ([exn:fail? (lambda (e) (tell! (string-append "The words were not replaced. " (exn-message e)) 'warning))])
    (define n (replace-in-notes! (replacing-from r) (replacing-to r) (replacing-changes r)))
    (define words (format "\u201C~a\u201D was replaced in ~a." (replacing-from r) (counted n "note")))
    (set! asked (add1 asked))
    (signal-set! found (list (said 'said words)))
    (tell! words 'info)))

;; ---- links that lead nowhere ----------------------------------------------------------------------------

;; To a note that there is not, or to a picture or another file that is not there. An address of the web is not looked at, and a heading is not either.
(define (lost-links notes left-out)
  (define index (notes-index notes left-out))
  (define (lost? l) (and (note-link-path l) (not (link-note index l)) (not (there? (note-link-path l)))))
  (define (there? p) (or (file-exists? p) (directory-exists? p)))
  (define lost
    (for*/list ([n (in-list notes)] [places (in-value (for/list ([l (in-list (note-text-links n))] #:when (lost? l)) (cons (note-link-from l) (note-link-to l))))] #:when (pair? places))
      (cons (length places) (lambda () (note-row n (sort places < #:key car))))))
  (define-values (links in) (values (apply + (map car lost)) (length lost)))
  (append (list (said 'said (if (zero? links) "Every link leads somewhere" (format "~a nowhere, in ~a" (if (= links 1) "1 link leads" (format "~a links lead" links)) (if (= in 1) "1 note" (format "~a notes" in))))))
          (for/list ([l (in-list lost)] [_ (in-range most-notes)]) ((cdr l)))
          (not-looked-at left-out)))
(define-command (find-lost-links)
  #:title "Find Links That Lead No&where" #:help "Lists the links in all your notes to notes, pictures and other files that are not there."
  (if (any-notes-folder?) (call-soon (lambda () (look! lost-links))) (raise-user-error no-folder)))

;; ---- what links here ------------------------------------------------------------------------------------

(define linking (signal '() #:equal? eq?))
(define linking-for #f)          ; what the rows are, or will be, the answer to
(define (links-here ctx)
  (define record (context-record ctx))
  (define path (and record (document-record-source record)))
  (define listed (listed-notes))
  ;; what is typed in the note itself changes nothing here
  (define others (for/hash ([(number r) (in-hash (workspace-documents (context-workspace ctx)))] #:unless (eq? r record)) (values number (document-record-version r))))
  (define question (list path listed others))
  (unless (equal? question linking-for)
    (define same-note? (and linking-for (equal? path (first linking-for))))
    (set! linking-for question)
    (call-soon (lambda ()
                 (unless same-note? (signal-set! linking '()))
                 (when (path? path) (find-links! path question)))))
  (signal-ref linking))
(define (find-links! path question)
  (define (rows-for notes left-out)
    (define index (notes-index notes left-out))
    (for*/list ([n (in-list notes)] #:unless (same-file? (note-text-path n) path)
                [places (in-value (for/list ([l (in-list (note-text-links n))] #:when (let ([to (link-note index l)]) (and to (same-file? to path)))) (cons (note-link-from l) (note-link-to l))))]
                #:when (pair? places))
      (note-row n (sort places < #:key car))))
  (call-with-notes!
   (lambda (files) (with-note-texts! files rows-for (lambda (rows) (when (eq? question linking-for) (signal-set! linking rows)))))))

(void
 (register! 'menu-item 'search-notes (menu-item 'search-notes 'edit 30 40))
 (register! 'menu-item 'replace-in-all-notes (menu-item 'replace-in-all-notes 'edit 30 42))
 (register! 'menu-item 'find-lost-links (menu-item 'find-lost-links 'edit 30 45))
 (register! 'key-binding (key-chord "Mod+Shift+F") (invocation-template 'search-notes '()))
 (register! 'panel 'note-search (panel "Search Notes" 'sidebar (lambda (_ctx) (signal-ref found)) #:type type-of #:activate-on 'click #:empty "Choose Edit > Search All Notes or Replace in All Notes."))
 (register! 'panel 'links-here (panel "Links to This Note" 'sidebar links-here #:type type-of #:activate-on 'click #:empty "No other note links to this one.")))
