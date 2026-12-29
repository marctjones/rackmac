#lang rackmac/part
;; What a person does to the look of a .docx document: bold, italic, underline and strikethrough on letters, and alignment on paragraphs.
(require racket/list racket/string rackmac/docx rackmac/documents rackmac/shell rackmac/text "margins.rkt" "tracked.rkt" "typing.rkt")
(provide add-commands! add-letter-commands! add-command! for-documents commit! commit-structure! commit-read! commit-always! document-at selection-at author stamp chosen-words words-in letters-said! ends-in breaks-of paragraphs-marked)

;; The window has a Format menu and commands of these names for notes, so these have names of their own.
(define (add-letter-commands! here)
  (define (add! name title help run #:keys [keys #f] group order) (add-command! here name title help run keys group order #:margins? #t))
  (register! 'menu 'wordprocessor-format (menu-title "F&ormat" 25) #:scope here)
  (add! 'wordprocessor-bold "&Bold" "Makes the selected words bold, or no longer bold." (toggle 'bold "Bold") #:keys "Mod+B" 10 10)
  (add! 'wordprocessor-italic "&Italic" "Makes the selected words italic, or no longer italic." (toggle 'italic "Italic") #:keys "Mod+I" 10 20)
  (add! 'wordprocessor-underline "&Underline" "Underlines the selected words, or no longer." (toggle 'underline "Underline") #:keys "Mod+U" 10 30)
  (add! 'wordprocessor-strikethrough "&Strikethrough" "Strikes the selected words through, or no longer." (toggle 'strike "Strikethrough") 10 40)
  (register! 'toolbar-item 'wordprocessor-bold (toolbar-item 'wordprocessor-bold 'text-bold 30 10) #:scope here)
  (register! 'toolbar-item 'wordprocessor-italic (toolbar-item 'wordprocessor-italic 'text-italic 30 20) #:scope here))
(define (add-commands! here)
  (define (add! name title help run group order) (add-command! here name title help run #f group order #:margins? #t))
  (add-letter-commands! here)
  (add! 'wordprocessor-align-left "Align &Left" "Lines the selected paragraphs up at the left." (align #f "Align Left") 20 10)
  (add! 'wordprocessor-align-center "&Center" "Puts the selected paragraphs in the middle." (align 'center "Center") 20 20)
  (add! 'wordprocessor-align-right "Align &Right" "Lines the selected paragraphs up at the right." (align 'end "Align Right") 20 30)
  (add! 'wordprocessor-justify "&Justify" "Lines the selected paragraphs up at both sides." (align 'justify "Justify") 20 40))

;; applies?: whether it is of any use, of a context. The menus ask after each key, and commands with the same procedure once: so it is made once with for-documents, and not for
;; each command.
;; menu: #f for one that office work seldom needs: Find a Command has it, and no menu (docs/PRODUCT.md, "What gets a place").
(define (add-command! here name title help run keys group order #:arguments [arguments '()] #:menu [menu 'wordprocessor-format] #:applies [applies? in-text?] #:margins? [margins? #f])
  (register! 'command name (make-command name (if margins? run (in-the-text run)) #:title title #:help help #:arguments arguments #:applies applies?) #:scope here)
  (when menu (register! 'menu-item name (menu-item name menu group order) #:scope here))
  (when keys (register! 'key-binding (key-chord keys) (invocation-template name '()) #:scope here)))

;; Where there is a caret, and in documents that are so.
(define ((for-documents so?) ctx) (and (context-selection ctx) (so? (context-value ctx)) #t))
;; Most commands are for the text. One with #:margins? also is for a header, a footer or a note that is edited in the page: it goes by document-at and selection-at, and what it
;; commits is a change of that.
(define ((in-the-text run) ctx . arguments)
  (when (margin-of ctx) (error "This cannot be done in a header, a footer or a note. Click in the text first."))
  (apply run ctx arguments))
(define (document-at ctx)
  (define open (margin-of ctx))
  (if open (or (margin-document (context-value ctx) (first open)) (error "That part of the document cannot be changed here.")) (context-value ctx)))
(define (selection-at ctx) (let ([open (margin-of ctx)]) (if open (rest open) (context-selection ctx))))
(define in-text? (for-documents (lambda (_document) #t)))

;; What the person is called at comments and tracked changes, and with the time of now.
(define (author ctx) (let ([name (string-trim (context-setting ctx 'author.name))]) (if (string=? name "") "Author" (string->immutable-string name))))
(define (stamp ctx) (list (author ctx) (time-stamp)))

;; A change of how paragraphs look. set, remove: as text-change has them. Nothing at all to do is no step of undo. While changes are tracked each
;; paragraph also says what it was before.
(define (commit! ctx label set remove)
  (define document (document-at ctx))
  (define-values (marks unmarks) (if (tracking? document) (paragraphs-marked document set remove (stamp ctx)) (values '() '())))
  (when (pair? marks) (need-record! document))
  (commit-formatting! ctx label (append set marks) (append remove unmarks)))
(define (commit-formatting! ctx label set remove)
  (unless (and (null? set) (null? remove)) (commit-change! ctx (text-change (document-at ctx) '() #:set set #:remove remove) (hasheq 'label label))))
;; One that says itself what the text is to be, tracked or not: a row of a table, a comment, and what is done about tracked changes themselves.
(define (commit-structure! ctx label change) (commit-change! ctx change (hasheq 'label label 'wordprocessor-structure #t)))
;; One that makes the document another that was read from a file, which says all of itself already.
(define (commit-read! ctx label change) (commit-change! ctx change (hasheq 'label label 'wordprocessor-structure #t 'wordprocessor-read #t)))
(define commit-always! commit-structure!)

(define (paragraphs-marked document set remove state)
  ;; what the change says of single places: (cons place key) -> its value, or #f for none
  (define said
    (for/fold ([h (for/hash ([r (in-list remove)] #:when (= (add1 (first r)) (second r))) (values (cons (first r) (third r)) #f))])
              ([s (in-list set)] #:when (= (add1 (first s)) (second s)))
      (hash-set h (cons (first s) (third s)) (fourth s))))
  (define ends (remove-duplicates (for*/list ([s (in-list (append set remove))] [end (in-value (paragraph-end document (first s)))] #:when end) end)))
  (for/fold ([sets '()] [removals '()]) ([end (in-list ends)])
    (define start (first (breaks-of document end)))
    (define-values (at-start at-end) (values (property-set-at (document-properties document) start) (property-set-at (document-properties document) end)))
    (define (now key) (hash-ref (if (memq key of-first-line) at-start at-end) key #f))
    (define (after key) (hash-ref said (cons (if (memq key of-first-line) start end) key) (lambda () (now key))))
    (define record (hash-ref at-end 'word-paragraph-was #f))
    (define next (next-record record (paragraph-says now) (paragraph-says after) paragraph-properties (first state) (second state)))
    ;; a paragraph that the same person put in is new as a whole
    (if (or (equal? next record) (equal? (first (hash-ref at-end 'inserted '(#f))) (first state)))
        (values sets removals)
        (values (if next (cons (list end (add1 end) 'word-paragraph-was next) sets) sets)
                (list* (list end (add1 end) 'word-paragraph-was) (list end (add1 end) 'word-paragraph-restored) removals)))))
(define (commit-change! ctx asked note)
  (define open (margin-of ctx))
  (define change (if open (margin-change (context-value ctx) (first open) asked) asked))
  (define version (snapshot-version (call-service 'documents 'read (context-document ctx))))
  (unless (call-service 'documents 'commit-one (context-document ctx) version change note)
    (error "That part of the document cannot be changed here.")))

;; ---- letters ------------------------------------------------------------------------------------------

(define ((toggle key label) ctx)
  (define document (document-at ctx))
  (define-values (from to) (chosen-words document (selection-at ctx)))
  (define stretches (words-in document from to))
  (define on? (for/and ([s (in-list stretches)]) (all-of? document key (car s) (cdr s))))
  (cond
    [(null? stretches) (when (< from to) (error "That part of the document cannot be changed here."))]
    [else (letters-said! ctx label stretches key (not on?))]))
;; Has all letters of these stretches, (from . to) each, say this, or no longer say anything of it for #f. While changes are tracked each also says what it was before.
(define (letters-said! ctx label stretches key value)
  (define document (document-at ctx))
  (define-values (marks unmarks)
    (if (tracking? document)
        (letters-marked document stretches (lambda (said) (if value (hash-set said key value) (hash-remove said key))) (author ctx) (time-stamp))
        (values '() '())))
  (when (pair? marks) (need-record! document))
  (define its (for/list ([s (in-list stretches)]) (list (car s) (cdr s) key)))
  (if value
      (commit-formatting! ctx label (append (map (lambda (s) (append s (list value))) its) marks) unmarks)
      (commit-formatting! ctx label marks (append its unmarks))))

;; With nothing chosen it is the word that the caret is in, as in Word.
(define (chosen-words document selection)
  (define-values (from to) (values (first selection) (second selection)))
  (define text (document-text document))
  (define (letter? i) (and (<= 0 i) (< i (rope-length text)) (regexp-match? #px"\\p{L}|\\p{N}" (rope-ref-string text i (add1 i)))))
  (cond [(< from to) (values from to)]
        [(and (letter? from) (letter? (sub1 from)))
         (values (let back ([i from]) (if (letter? (sub1 i)) (back (sub1 i)) i)) (let on ([i from]) (if (letter? i) (on (add1 i)) i)))]
        [else (values from from)]))

;; The words of from..to in paragraphs that can be changed, and whose letters can have a look, without their breaks, as (from . to).
(define (words-in document from to)
  (let loop ([at from] [found '()])
    (define end (and (< at to) (paragraph-end document at)))
    (cond [(not end) (reverse found)]
          [(and (changeable? document end) (< at (min end to)) (not (hash-ref (property-set-at (document-properties document) end) 'word-plain #f))) (loop (add1 end) (cons (cons at (min end to)) found))]
          [else (loop (add1 end) found)])))

(define (all-of? document key from to)
  (define covered (for/sum ([p (in-list (property-set-in (document-properties document) from to))] #:when (eq? (third p) key))
                    (- (min to (second p)) (max from (first p)))))
  (= covered (- to from)))

;; ---- paragraphs ---------------------------------------------------------------------------------------

(define ((align value label) ctx)
  (define document (document-at ctx))
  (define ends (ends-in document (selection-at ctx)))
  (when (null? ends) (error "That part of the document cannot be changed here."))
  (define places (append* (map (lambda (end) (breaks-of document end)) ends)))
  (define (now at) (hash-ref (property-set-at (document-properties document) at) 'align #f))
  (define others (filter (lambda (at) (not (eq? (now at) value))) places))
  (if value
      (commit! ctx label (for/list ([at (in-list others)]) (list at (add1 at) 'align value)) '())
      (commit! ctx label '() (for/list ([at (in-list others)]) (list at (add1 at) 'align)))))

;; The breaks of the paragraphs that a selection is in or has something of, of those that can be changed.
(define (ends-in document selection)
  (define to (second selection))
  (let loop ([at (first selection)] [found '()])
    (define end (paragraph-end document at))
    (define more (if (changeable? document end) (cons end found) found))
    (if (and end (< (add1 end) to)) (loop (add1 end) more) (reverse more))))
;; A paragraph's break and those of the lines in it, which say the same of it.
(define (breaks-of document end)
  (define text (document-text document))
  (let back ([line (rope-offset->line text end)] [found (list end)])
    (define before (sub1 (rope-line->offset text line)))
    (if (and (>= before 0) (eq? (hash-ref (property-set-at (document-properties document) before) 'word-break #f) 'line))
        (back (rope-offset->line text before) (cons before found))
        found)))
