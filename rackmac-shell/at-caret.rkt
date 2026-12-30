#lang racket/base
;; What a person does with the keys in a text, as commands: typing at the caret, moving it, and deleting beside it. The keys themselves do not go through
;; these, since the text view does them at once (text-pane.rkt); a recording that is played does (recording.rkt), and so may a part, such as one
;; that was made from a recording. All of them act where the caret is, however far that is from where it was the first time.
;;
;; Where the row above or the start of a row is, only the text view knows, as it is drawn there. So it is asked (ask-window!).
(require racket/contract/base racket/list
         (only-in "../rally/rally/element.rkt" element-root-of) (only-in "../rally/rally/main.rkt" call-soon)
         (only-in "../rally/rally/editor.rkt" changes-replacements make-selection sel-range sel-range-anchor sel-range-empty? sel-range-from sel-range-head
                  sel-range-to selection-main selection-main-index selection-ranges selection-single text-commands text-view-run! text-view-set-selection!
                  text-view-state-of text-view-state-selection transaction-changes transaction?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" [document? text?] document-text rope-length)
         "commands.rkt" "jumps.rkt" "workspace.rkt")
(provide type-at-caret move-caret delete-at-caret select-range paste-words
         (contract-out
          [text-shown! (-> view-id? any/c void?)]     ; the text view that shows it now
          [caret-moves (listof symbol?)]              ; Rally's names
          [deletions (hash/c symbol? symbol?)]))      ; Rally's name -> what delete-at-caret calls it

(define caret-moves
  '(left right up down page-up page-down word-back word-forward row-start row-end text-start text-end select-all
    caret-above caret-below select-next-match select-all-matches one-selection))
(define deletions
  (hasheq 'delete-back 'back 'delete-forward 'forward 'delete-word-back 'word-back 'delete-word-forward 'word-forward 'delete-to-row-start 'row-start 'cut-to-line-end 'line-end))

;; ---- the text views ---------------------------------------------------------------------------------

(define shown (make-hasheqv))   ; only the window's thread uses it
(define (text-shown! view element)
  (for ([(v el) (in-hash (hash-copy shown))] #:unless (element-root-of el)) (hash-remove! shown v))
  (hash-set! shown view element))
(define (text-of view)
  (change-workspace!)   ; so that it shows what the command did until now
  (define el (hash-ref shown view #f))
  (or (and el (element-root-of el) el) (raise-user-error "The text is not in the window.")))
(define (selected el) (text-view-state-selection (text-view-state-of el)))

;; ---- the commands -----------------------------------------------------------------------------------

(define-presentation-type caret-move
  #:contract (lambda (v) (memq v caret-moves)) #:noun "way to move the caret" #:parent #f #:examples '(row-start down)
  #:doc "Where the caret goes, such as down or row-end, by the name that Rally gives it.")
(define-presentation-type deleted-part
  #:contract (lambda (v) (memq v (hash-values deletions))) #:noun "part of a text beside the caret" #:parent #f #:examples '(back word-forward)
  #:doc "What is deleted beside the caret: back, forward, word-back, word-forward, row-start or line-end.")

(define (in-a-text? ctx) (and (context-view ctx) (text? (context-value ctx))))
(define (selection-in ctx) (let ([v (view-of (context-workspace ctx) (context-view ctx))]) (or (and v (view-state-selection v)) (selection-single 0 0))))

(define-command (type-at-caret [text string-type] [before number-type #:optional] [after number-type #:optional])
  #:title "Type at the Caret" #:help "Types a text where the caret is, or in place of what is selected."
  #:applies in-a-text?
  ;; before and after: how much beside the caret it takes the place of, as a completion does with the beginning of the word
  (let ([size (string-length text)])
    (edit-at-carets! ctx (for/list ([r (in-list (selection-ranges (selection-in ctx)))])
                           (list (max 0 (- (sel-range-from r) (or before 0))) (+ (sel-range-to r) (or after 0)) text)))))

(define-command (move-caret [where caret-move-type] [select? boolean-type #:optional])
  #:title "Move the Caret" #:help "Moves the caret as a key does, and selects on the way if that is asked for."
  #:applies in-a-text?
  (begin (ask-window! (lambda () (move! (context-view ctx) where select?))) (void)))
(define (move! view where select?)
  (define el (text-of view))
  (define from (selection-main (selected el)))
  (define (go! selection) (unless (equal? selection (selected el)) (text-view-set-selection! el selection)))
  (when select? (go! (selection-single (sel-range-head from) (sel-range-head from))))   ; else a selection would end at its own side first
  (text-view-run! el where)
  (when select? (go! (selection-single (sel-range-anchor from) (sel-range-head (selection-main (selected el))))))
  (update-view! view #:selection (selected el)))

(define-command (delete-at-caret [what deleted-part-type])
  #:title "Delete at the Caret" #:help "Deletes what is selected, or a letter, a word or the row beside the caret."
  #:applies in-a-text?
  (let ([command (for/first ([(its-command name) (in-hash deletions)] #:when (eq? name what)) its-command)])
    (define edits (ask-window! (lambda () (would-change (text-of (context-view ctx)) command))))
    (when (pair? edits) (edit-at-carets! ctx edits))))

;; For a part that finds something, and shows it by selecting it. jump?: whether Go Back leads to where the person was, as after a link.
(define-command (select-range [from number-type] [to number-type] [jump? boolean-type #:optional])
  #:title "Select a Range" #:help "Selects what is between two places in a text, and shows it."
  #:applies in-a-text?
  (let ([size (rope-length (document-text (context-value ctx)))] [view (context-view ctx)])
    (unless (and (exact-nonnegative-integer? from) (exact-nonnegative-integer? to) (<= from to size)) (raise-user-error "There is no such range in this text."))
    (when jump? (leaving!))
    (arrange! (view-change view (with-view (view-of (context-workspace ctx) view) #:selection (selection-single from to))))))

;; What a part offers to paste goes where Paste would put it: at the caret of a text, or to what has the keyboard, such as the cells of a table.
(define-command (paste-words [words value-type])
  #:title "Paste Words" #:help "Puts words where the keyboard is, as Paste does."
  #:applies context-view
  (cond [(not (string? words)) (raise-argument-error 'paste-words "string?" words)]
        ;; after this command, since it runs one of its own
        [(ask-window! paster-in-focus) => (lambda (paste!) (call-soon (lambda () (paste! words))) (void))]
        [(in-a-text? ctx)
         (edit-at-carets! ctx (for/list ([r (in-list (selection-ranges (selection-in ctx)))]) (list (sel-range-from r) (sel-range-to r) words)) #:label "Paste")]
        [else (raise-user-error "Text cannot be pasted here.")]))
;; What the text view would do for this key, without doing it.
(define (would-change el command)
  (define does #f)
  (text-view-run! el (lambda (c) (set! does ((hash-ref text-commands command) c)) #f))
  (if (transaction? does) (changes-replacements (transaction-changes does)) '()))

;; Makes the edits, one for each caret, and puts the carets after them.
(define (edit-at-carets! ctx edits #:label [label "Typing"])
  (define ordered (sort edits < #:key first))
  (define main (selection-main-index (selection-in ctx)))
  (define-values (carets _shift)
    (for/fold ([carets '()] [shift 0] #:result (values (reverse carets) shift)) ([e (in-list ordered)])
      (define at (+ (first e) shift (string-length (third e))))
      (values (cons (sel-range at at) carets) (+ shift (string-length (third e)) (- (first e) (second e))))))
  (edit-document! ctx ordered #:label label #:carets (make-selection carets (min main (sub1 (length carets))))))
