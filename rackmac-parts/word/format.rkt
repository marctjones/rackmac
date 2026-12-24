#lang rackmac/part
;; What a person does to the look of a Word document: bold, italic, underline and strikethrough on letters, and alignment on paragraphs.
(require racket/list rackmac/documents rackmac/shell rackmac/text "tracked.rkt" "typing.rkt")
(provide add-commands! add-command! commit! commit-structure! commit-always! chosen-words words-in ends-in breaks-of)

;; The window has a Format menu and commands of these names for notes, so these have names of their own.
(define (add-commands! here)
  (define (add! name title help run #:keys [keys #f] group order) (add-command! here name title help run keys group order))
  (register! 'menu 'word-format (menu-title "F&ormat" 25) #:scope here)
  (add! 'word-bold "&Bold" "Makes the selected words bold, or no longer bold." (toggle 'bold "Bold") #:keys "Mod+B" 10 10)
  (add! 'word-italic "&Italic" "Makes the selected words italic, or no longer italic." (toggle 'italic "Italic") #:keys "Mod+I" 10 20)
  (add! 'word-underline "&Underline" "Underlines the selected words, or no longer." (toggle 'underline "Underline") #:keys "Mod+U" 10 30)
  (add! 'word-strikethrough "&Strikethrough" "Strikes the selected words through, or no longer." (toggle 'strike "Strikethrough") 10 40)
  (add! 'word-align-left "Align &Left" "Lines the selected paragraphs up at the left." (align #f "Align Left") 20 10)
  (add! 'word-align-center "&Center" "Puts the selected paragraphs in the middle." (align 'center "Center") 20 20)
  (add! 'word-align-right "Align &Right" "Lines the selected paragraphs up at the right." (align 'end "Align Right") 20 30)
  (add! 'word-justify "&Justify" "Lines the selected paragraphs up at both sides." (align 'justify "Justify") 20 40)
  (register! 'toolbar-item 'word-bold (toolbar-item 'word-bold 'text-bold 30 10) #:scope here)
  (register! 'toolbar-item 'word-italic (toolbar-item 'word-italic 'text-italic 30 20) #:scope here))

(define (add-command! here name title help run keys group order #:arguments [arguments '()] #:menu [menu 'word-format])
  (register! 'command name (make-command name run #:title title #:help help #:arguments arguments #:applies (lambda (ctx) (and (context-selection ctx) #t))) #:scope here)
  (register! 'menu-item name (menu-item name menu group order) #:scope here)
  (when keys (register! 'key-binding (key-chord keys) (invocation-template name '()) #:scope here)))

;; set, remove: as text-change has them. Nothing at all to do is no step of undo.
(define (commit! ctx label set remove)
  (untracked! ctx)
  (unless (and (null? set) (null? remove)) (commit-change! ctx (text-change (context-value ctx) '() #:set set #:remove remove) (hasheq 'label label))))
;; A change that puts in or takes out what typing may not, such as a row of a table.
(define (commit-structure! ctx label change)
  (untracked! ctx)
  (commit-always! ctx label change))
;; One that is no change of the text to be tracked: a comment, and what is done about tracked changes themselves.
(define (commit-always! ctx label change) (commit-change! ctx change (hasheq 'label label 'word-structure #t)))
;; Formatting and tables cannot be tracked here. Done all the same they would be changes that nobody is shown, so the person is told instead.
(define (untracked! ctx)
  (when (tracking? (context-value ctx)) (error "Only typing and deleting can be tracked here. Turn off Track Changes to do this.")))
(define (commit-change! ctx change note)
  (define version (snapshot-version (call-service 'documents 'read (context-document ctx))))
  (unless (call-service 'documents 'commit-one (context-document ctx) version change note)
    (error "That part of the document cannot be changed here.")))

;; ---- letters ------------------------------------------------------------------------------------------

(define ((toggle key label) ctx)
  (define document (context-value ctx))
  (define-values (from to) (chosen-words document (context-selection ctx)))
  (define stretches (words-in document from to))
  (define on? (for/and ([s (in-list stretches)]) (all-of? document key (car s) (cdr s))))
  (cond
    [(null? stretches) (when (< from to) (error "That part of the document cannot be changed here."))]
    [on? (commit! ctx label '() (for/list ([s (in-list stretches)]) (list (car s) (cdr s) key)))]
    [else (commit! ctx label (for/list ([s (in-list stretches)]) (list (car s) (cdr s) key #t)) '())]))

;; With nothing chosen it is the word that the caret is in, as in Word.
(define (chosen-words document selection)
  (define-values (from to) (values (first selection) (second selection)))
  (define text (document-text document))
  (define (letter? i) (and (<= 0 i) (< i (rope-length text)) (regexp-match? #px"\\p{L}|\\p{N}" (rope-ref-string text i (add1 i)))))
  (cond [(< from to) (values from to)]
        [(and (letter? from) (letter? (sub1 from)))
         (values (let back ([i from]) (if (letter? (sub1 i)) (back (sub1 i)) i)) (let on ([i from]) (if (letter? i) (on (add1 i)) i)))]
        [else (values from from)]))

;; The words of from..to in paragraphs that can be changed, without their breaks, as (from . to).
(define (words-in document from to)
  (let loop ([at from] [found '()])
    (define end (and (< at to) (paragraph-end document at)))
    (cond [(not end) (reverse found)]
          [(and (changeable? document end) (< at (min end to))) (loop (add1 end) (cons (cons at (min end to)) found))]
          [else (loop (add1 end) found)])))

(define (all-of? document key from to)
  (define covered (for/sum ([p (in-list (property-set-in (document-properties document) from to))] #:when (eq? (third p) key))
                    (- (min to (second p)) (max from (first p)))))
  (= covered (- to from)))

;; ---- paragraphs ---------------------------------------------------------------------------------------

(define ((align value label) ctx)
  (define document (context-value ctx))
  (define ends (ends-in document (context-selection ctx)))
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
