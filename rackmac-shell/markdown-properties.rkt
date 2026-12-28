#lang racket/base
;; The front matter of a note, which is what stands between two lines of dashes at its start, as one line with the note's title and tags (rackmac #963). It opens where the caret is in
;; it: with a click, with Note Properties, or when Find goes there, and closes when the caret leaves. So nothing is typed before it unseen, and in a note that is opened the caret begins below it. Nothing is kept about it, and the file is as it was.
;; Note Fields shows the same in a form, with what the note's type says of each (rackmac #692, #905).
(provide add-markdown-properties!)
(require racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon signal-peek) (only-in "../rally/rally/editor.rkt" decoration-from decoration-kind decoration-set decoration-set? decoration-to decorations-in replace-range rope-length rope-ref-string
                  rope->string sel-range-from sel-range-head sel-range-to selection-cursor selection-ranges)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "decorations.rkt") (only-in "files.rkt") "../rackmac-notes/blanks.rkt" "../rackmac-notes/note-types.rkt" "blank-form.rkt" (only-in "commands.rkt" read-only-document?) "menus.rkt" "note-types.rkt" "workspace.rkt")

(define here (in-kind 'markdown))

;; Where it ends, or #f: read from the look, which moves with every edit, as this is asked at each key. It is the only thing that is dim from the start of a note that begins so.
(define (end-of record)
  (define look (hash-ref (document-record-derived record) 'markdown-look #f))
  (define text (document-text (document-record-value record)))
  (and (decoration-set? look) (>= (rope-length text) 7) (string=? (rope-ref-string text 0 3) "---")
       (for/first ([d (in-list (decorations-in look 0 1))] #:when (and (eq? (decoration-kind d) 'mark) (= (decoration-from d) 0) (> (decoration-to d) 3))) (decoration-to d))))

(define (in-it? selection end)
  (and selection
       (for/or ([r (in-list (selection-ranges selection))])
         (or (<= (sel-range-head r) end) (and (<= (sel-range-to r) end) (> (sel-range-to r) (sel-range-from r)))))))

;; The words for it, and the decoration, which stays the same one while they do.
(define last-shown (list #f #f '()))      ; its text, where it ends, and what shows
(define (closed text)
  (define size (string-length text))
  (cond
    [(and (equal? text (first last-shown))) (third last-shown)]
    [else
     (define words (summary text))
     (define shown (if words (list (decoration-set (list (replace-range 0 size words #:style 'dim)))) '()))
     (set! last-shown (list text size shown))
     shown]))
(define (summary text)      ; or #f where it is none any more
  (define its (findf md:front-matter? (md:document-children (md:parse-document text #:extensions md:all-extensions))))
  (define fields (if its (md:front-matter-fields its) '()))
  (define (said . names)
    (or (for*/first ([f (in-list fields)] #:when (member (string-foldcase (car f)) names)) (cdr f)) ""))
  (define title (let ([t (said "title")]) (if (string? t) (string-normalize-spaces t) "")))
  (define tags (let ([t (said "tags" "tag" "keywords")]) (filter (lambda (s) (not (string=? s ""))) (map string-normalize-spaces (if (string? t) (string-split t ",") t)))))
  (define parts (append (if (string=? title "") '() (list title)) (if (null? tags) '() (list (string-join (map (lambda (t) (string-append "#" (string-trim t "#" #:right? #f))) tags) " ")))))
  (define names (append (map car fields) (if its (md:front-matter-skipped its) '())))
  (and its
       (string-append "\u25B8 "
                      (short (cond [(pair? parts) (string-join parts " \u00B7 ")]
                                   [(pair? names) (string-append "Properties: " (string-join names ", "))]
                                   [else "Properties"])))))
(define (short s) (if (> (string-length s) 120) (string-append (substring s 0 119) "\u2026") s))

(define (view-now ctx) (view-of (context-workspace ctx) (context-view ctx)))
(define (end-here ctx) (and (context-view ctx) (context-record ctx) (end-of (context-record ctx))))

;; The start of the line below the front matter, which ends at end, or the end of the text.
(define (below text end)
  (define size (rope-length text))
  (define after (rope-ref-string text end (min size (+ end 200))))
  (+ end (cdar (or (regexp-match-positions #px"^[ \t]*\r?\n" after) '((0 . 0))))))
;; The same for a text that has no look yet; 0 where there is none.
(define (start-of value)
  (define text (document-text value))
  (define first-part (rope-ref-string text 0 (min (rope-length text) 20000)))
  (define its (regexp-match-positions #px"^---[ \t]*\r?\n(?:[^\n]*\n)*?(?:---|[.]{3})[ \t]*(?=\r?\n|$)" first-part))
  (if its (below text (cdar its)) 0))
(define (open-here? ctx) (in-it? (view-state-selection (view-now ctx)) (end-here ctx)))
(define (caret-to! ctx place) (arrange! (view-change (context-view ctx) (with-view (view-now ctx) #:selection (selection-cursor place)))))
;; The caret at the end of the first property.
(define (open! ctx)
  (caret-to! ctx (cdr (first (regexp-match-positions #rx"^[^\n]*\n[^\r\n]*" (rope-ref-string (document-text (context-value ctx)) 0 (end-here ctx)))))))

;; ---- as a form --------------------------------------------------------------------------------------

(define (words-of value) (if (list? value) (string-join value ", ") value))
(define (value-of words list?) (if list? (filter (lambda (w) (not (string=? w ""))) (map string-normalize-spaces (string-split words ","))) words))
;; What is asked about a note: its fields, in the order they have there, then those of its type that it lacks, and its tags. What a template says of new notes is left out.
(define (fields-asked text)
  (define has (filter (lambda (p) (not (regexp-match? #px"^(?:template$|template[.]|field[.])" (car p)))) (note-values text)))
  (define type (let ([v (cdr (or (assoc "type" has) '(#f . "")))]) (and (string? v) (not (string=? v "")) (note-type-named v))))
  (define of-type (if type (note-type-fields type) '()))
  (define (its-field name) (findf (lambda (f) (string=? (blank-key (note-field-name f)) (blank-key name))) of-type))
  (define (has? name) (ormap (lambda (p) (string=? (blank-key (car p)) (blank-key name))) has))
  (define there
    (for/list ([p (in-list has)])
      (asked-for (note-field (car p) (let ([f (its-field (car p))]) (if (and f (string? (cdr p))) (note-field-kind f) 'text))) (words-of (cdr p)))))
  ;; what the file does not understand is not asked for either: it would be written over
  (define skipped (note-not-understood text))
  (define missing (filter (lambda (f) (not (or (has? (note-field-name f)) (member (note-field-name f) skipped)))) of-type))
  (append there (map (lambda (f) (asked-for f "")) missing) (if (or (has? "tags") (member "tags" skipped)) '() (list (asked "tags" 'text "")))))

(define (with-answers text questions answers)
  (define had (note-values text))
  (for/fold ([text text]) ([q (in-list questions)])
    (define name (asked-name q))
    (define answer (hash-ref answers (blank-key name)))
    (define was (assoc name had))
    (cond [(string=? answer (asked-initial q)) text]
          [else (with-note-value text name (value-of answer (if was (list? (cdr was)) (string=? name "tags"))))])))
;; The one edit between two texts, as small as it can be, so that the caret stays where it is.
(define (edit-between old new)
  (define most (min (string-length old) (string-length new)))
  (define from (let next ([i 0]) (if (and (< i most) (char=? (string-ref old i) (string-ref new i))) (next (add1 i)) i)))
  (define after
    (let next ([n 0])
      (if (and (< n (- most from)) (char=? (string-ref old (- (string-length old) n 1)) (string-ref new (- (string-length new) n 1)))) (next (add1 n)) n)))
  (list from (- (string-length old) after) (substring new from (- (string-length new) after))))

(define (ask-fields! ctx)
  (define view (context-view ctx))
  (define version (document-record-version (context-record ctx)))
  (define text (rope->string (document-text (context-value ctx))))
  (define questions (fields-asked text))
  (define skipped (note-not-understood text))
  (call-soon
   (lambda ()
     (ask-questions! "Note Fields" questions "Change Note"
                     (lambda (answers)
                       (define new (if answers (with-answers text questions answers) text))
                       (unless (string=? new text)
                         (when (view-record (signal-peek workspace-signal) view) (void (run-from-window! view 'replace-text (list (edit-between text new)) version)))))
                     #:hint (and (pair? skipped) (string-append "Not understood, and kept as written: " (short (string-join skipped ", "))))))))

(define (add-markdown-properties!)
  (register! 'selection-decorations 'markdown-properties
             (lambda (record selection)
               (define end (end-of record))
               (if (and end (not (in-it? selection end))) (closed (rope-ref-string (document-text (document-record-value record)) 0 end)) '()))
             #:scope here)
  (register! 'selection-decorations 'markdown-properties (lambda (_record _selection) '()) #:scope (in-mode 'markdown-source #:kind 'markdown))
  (define-command (note-properties)
    #:title "Note &Properties" #:repeatable? #f #:scope here
    #:help "Opens the lines at the start of a note that hold its title, tags and other properties, and closes them again."
    #:applies (lambda (ctx) (and (end-here ctx) (not (memq 'markdown-source (view-state-modes (view-now ctx))))))
    (if (open-here? ctx)
        (caret-to! ctx (below (document-text (context-value ctx)) (end-here ctx)))
        (open! ctx)))
  (define-command (note-fields)
    #:title "Note Fields\u2026" #:repeatable? #f #:scope here
    #:help "Shows the fields at the start of the note, such as its status or its client, in a form where you can change them. The note's type says what each can be."
    #:applies (lambda (ctx) (and (context-view ctx) (not (read-only-document? (context-record ctx)))))
    (ask-fields! ctx))
  (void (register! 'menu-item 'note-fields (menu-item 'note-fields 'format 60 10) #:scope here))
  (register! 'text-start 'markdown start-of #:scope here)
  (void (register! 'menu-item 'note-properties (menu-item 'note-properties 'view 15 50) #:scope here)))
