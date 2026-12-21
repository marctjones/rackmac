#lang racket/base
;; Editing Racket the way Racket reads it (the developers-and-modes plan, A1): Tab and Enter indent by
;; Racket's conventions, the bracket at the caret and its partner are marked, and the caret moves and
;; selects by whole expressions. The rules are racket-sexp.rkt's, read from Racket's own lexer, so a
;; bracket in a string or a comment is never counted.
;;
;; Only Racket documents get these keys: they are in racket-mode's keymap, which a Racket tab consults
;; before Code's and the global one (mode.rkt's mode-keymaps), so Tab and Enter elsewhere are unchanged.
;; The bracket marks are a decoration set (set-buffer-decorations!), refreshed after each command; they
;; are not an edit, so they never touch undo or the modified flag.
(require racket/class
         "../../mode.rkt" "../../keymap.rkt" "../../command.rkt" "../../editor.rkt" "../../hook.rkt"
         (only-in "../../document-kind.rkt" editable-code?)
         (only-in "../../buffer-caret.rkt" text-buffer?)
         (only-in "../../buffer-api.rkt" buffer-selection buffer-length buffer-substring replace-range!
                  set-buffer-selection! buffer-line-start buffer-line-end buffer-position->line call-with-edit-group
                  register-decoration-set! set-buffer-decorations! clear-buffer-decorations! decoration-style
                  buffer-read-only-reason)
         "racket-sexp.rkt")
(provide racket-keymap racket-tab? reindent-lines! racket-reindent-edits)

;; A Racket tab: its Language is racket-mode or a child of it.
(define (racket-tab? [b (current-buffer)])
  (and b (text-buffer? b)
       (let ([m (send b get-mode)])
         (and m (memq 'racket-mode (map mode-name (mode-chain m))) #t))))
(define (editable-racket?) (and (racket-tab?) (editable-code?)))

(define (whole-text b) (buffer-substring 0 (buffer-length b) b))

;; ---- indentation ---------------------------------------------------------------------------------------

;; The edits that reindent lines first..last (1-based) of `text`, top line first: each (list from to
;; new-leading-whitespace), in the coordinates of the text after the edits before it, so they apply in order
;; and each line is indented against the lines above it as already reindented. A line holding only spaces
;; keeps nothing, unless blank? (Enter's new line, where the caret waits at the indentation).
(define (racket-reindent-edits text first last #:blank? [indent-blank? #f])
  (let loop ([n first] [t text] [ls (line-start-of text first)] [acc '()])
    (cond
      [(or (> n last) (not ls)) (reverse acc)]
      [else
       (define lead (cdar (regexp-match-positions #px"^[ \t]*" t ls)))
       (define blank? (or (= lead (string-length t)) (char=? (string-ref t lead) #\newline)))
       (define want (if (and blank? (not indent-blank?)) "" (make-string (racket-indent t ls) #\space)))
       (define t* (if (string=? want (substring t ls lead)) t (string-append (substring t 0 ls) want (substring t lead))))
       (define acc* (if (eq? t* t) acc (cons (list ls lead want) acc)))
       (define eol (let ([m (regexp-match-positions #rx"\n" t* ls)]) (and m (cdar m))))
       (loop (add1 n) t* eol acc*)])))

;; Where line n (1-based) of text starts, or #f.
(define (line-start-of text n)
  (let loop ([i 1] [p 0])
    (cond [(= i n) p]
          [else (define m (regexp-match-positions #rx"\n" text p))
                (and m (loop (add1 i) (cdar m)))])))

;; Reindents the lines the selection touches (or the caret's line) as one undoable edit, and keeps the
;; caret where it was in its text, or at the first character when it sat in the leading space.
(define (reindent-lines! [b (current-buffer)] #:blank? [indent-blank? #f])
  (define-values (s e) (buffer-selection b))
  (define first (buffer-position->line s b))
  (define last (buffer-position->line (if (and (> e s) (= e (buffer-line-start (buffer-position->line e b) b))) (sub1 e) e) b))
  (define text (whole-text b))
  (define edits (racket-reindent-edits text first last #:blank? indent-blank?))
  (define (shift p)                                   ; where p goes, through the edits in order
    (for/fold ([p p]) ([ed (in-list edits)])
      (define-values (from to new) (apply values ed))
      (cond [(<= p from) p]
            [(< p to) (+ from (string-length new))]
            [else (+ p (- (string-length new) (- to from)))])))
  (unless (null? edits)
    (call-with-edit-group
     (lambda () (for ([ed (in-list edits)]) (replace-range! (car ed) (cadr ed) (caddr ed) b)))
     b))
  (cond
    [(= s e)
     (define ls (buffer-line-start first b))
     (define lead-end (let ([t (buffer-substring ls (buffer-line-end first b) b)])
                        (+ ls (string-length (car (regexp-match #px"^[ \t]*" t))))))
     (define p (max (shift s) lead-end))
     (set-buffer-selection! p p b)]
    [else (set-buffer-selection! (shift s) (shift e) b)]))

(define-command (indent-racket-lines)
  #:title "Indent Racket Lines" #:category "Racket"
  #:aliases ("reindent" "indent line" "indent region" "fix indentation")
  #:help "Indent the current line, or the selected lines, the way Racket code is indented."
  #:doc "Tab in a Racket document: reindent the caret's line, or every selected line, by Racket's conventions (bodies by 2, arguments under the first argument)."
  #:when editable-racket?
  (reindent-lines!))

(define-command (racket-newline)
  #:title "New Line in Racket" #:category "Racket"
  #:aliases ("racket newline" "newline and indent racket")
  #:help "Start a new line indented the way Racket code is indented."
  #:when editable-racket?
  (define b (current-buffer))
  (define-values (s e) (buffer-selection b))
  (when (replace-range! s e "\n" b)
    (set-buffer-selection! (add1 s) (add1 s) b)
    (reindent-lines! b #:blank? #t)))

;; ---- moving by expression -------------------------------------------------------------------------------

(define (caret b) (let-values ([(s e) (buffer-selection b)]) e))

(define-command (next-expression)
  #:title "Next Expression" #:category "Racket" #:keys ("Ctrl-Alt-Right")
  #:aliases ("forward sexp" "next sexp" "forward expression")
  #:help "Move past the next Racket expression."
  #:when racket-tab?
  (define b (current-buffer))
  (define p (forward-expression (whole-text b) (caret b)))
  (if p (set-buffer-selection! p p b) (message "No expression after the cursor in this form.")))

(define-command (previous-expression)
  #:title "Previous Expression" #:category "Racket" #:keys ("Ctrl-Alt-Left")
  #:aliases ("backward sexp" "previous sexp" "backward expression")
  #:help "Move to the start of the previous Racket expression."
  #:when racket-tab?
  (define b (current-buffer))
  (define p (backward-expression (whole-text b) (let-values ([(s e) (buffer-selection b)]) s)))
  (if p (set-buffer-selection! p p b) (message "No expression before the cursor in this form.")))

(define-command (enclosing-form)
  #:title "Up to Enclosing Form" #:category "Racket" #:keys ("Ctrl-Alt-Up")
  #:aliases ("up list" "backward up list" "enclosing form" "parent expression")
  #:help "Move to the opening bracket of the form around the cursor."
  #:when racket-tab?
  (define b (current-buffer))
  (define p (enclosing-open (whole-text b) (let-values ([(s e) (buffer-selection b)]) s)))
  (if p (set-buffer-selection! p p b) (message "The cursor is not inside a form.")))

;; Selects the expression after the caret; with an expression selected, the form around it.
(define-command (select-expression)
  #:title "Select Expression" #:category "Racket" #:keys ("Ctrl-Alt-Space")
  #:aliases ("mark sexp" "select sexp" "expand selection" "select form")
  #:help "Select the expression after the cursor; again, the form around it."
  #:when racket-tab?
  (define b (current-buffer))
  (define text (whole-text b))
  (define-values (s e) (buffer-selection b))
  (define-values (ns ne)
    (cond
      [(and (= s e) (forward-expression text s))
       => (lambda (end) (values (or (backward-expression text end) s) end))]
      [else
       (define o (enclosing-open text (if (= s e) s s)))
       (define o* (and o (= o s) (enclosing-open text o)))   ; the whole form is selected: go out one more
       (define start (or o* o))
       (values (or start s) (or (and start (forward-expression text start)) e))]))
  (set-buffer-selection! ns ne b))

;; ---- the bracket at the caret --------------------------------------------------------------------------

(register-decoration-set! 'racket-bracket #:style (decoration-style #:background 'match))
(register-decoration-set! 'racket-unmatched #:style (decoration-style #:background 'face-error))

(define (show-brackets! [b (current-buffer)])
  (when (and b (text-buffer? b))
    (cond
      [(racket-tab? b)
       (define-values (s e) (buffer-selection b))
       (define m (and (= s e) (matching-bracket (whole-text b) s)))
       (cond
         [(and m (cdr m))
          (set-buffer-decorations! 'racket-bracket (list (cons (car m) (add1 (car m))) (cons (cdr m) (add1 (cdr m)))) b)
          (clear-buffer-decorations! 'racket-unmatched b)]
         [m (clear-buffer-decorations! 'racket-bracket b)
            (set-buffer-decorations! 'racket-unmatched (list (cons (car m) (add1 (car m)))) b)]
         [else (clear-buffer-decorations! 'racket-bracket b)
               (clear-buffer-decorations! 'racket-unmatched b)])]
      [else (void)])))

(add-hook! 'after-command (lambda (_name) (with-handlers ([exn:fail? void]) (show-brackets!))))

;; ---- the keys ------------------------------------------------------------------------------------------

(define racket-keymap (make-keymap/pairs 'racket-mode (list (cons "Tab" 'indent-racket-lines)
                                                            (cons "Enter" 'racket-newline))))
