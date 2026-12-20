#lang racket/base
;; One picker for everything: command palette, quick open, buffer switcher, mode chooser,
;; the shortcut cheat sheet. Type to fuzzy-filter, Up/Down to move, Enter to choose, Esc to
;; cancel. Extended per docs/UI-DESIGN.md §2/§7.3 with extra columns, a footer line that
;; tracks the highlighted row, a helpful empty state, and custom placement; callers that use
;; none of that (Quick Open, Language, Line Endings) are unaffected.
;;
;; The window is a racket/gui `dialog%`; what is in it is Rackmac's own (docs/TEXT-ENGINE-DESIGN.md
;; §8, "The chrome", step 4): a text-field-control%, a list-control% with columns and a header, and a
;; label-control% for the footer, all on ui/controls/. Up, Down, Return and Escape are the dialog's,
;; taken before the focused control sees them, so they work from the field and from the list alike.
;;
;; Stages (docs/COMMAND-ARGS-DESIGN.md §5): `pick-stages` keeps one dialog and changes what is in it
;; -- the field's label, the list, the footer -- after each Return, which is how the palette asks a
;; command's arguments one after another in its own field. Escape at any stage cancels them all. A
;; stage may also be typed text (a number, a name) or run outside the dialog (the Open panel). `pick`
;; is one stage. Under current-answers (command.rkt) `pick` takes the next answer and opens nothing.
(require racket/class racket/gui/base racket/list racket/string "fuzzy.rkt" "editor.rkt"
         (only-in "command.rkt" current-answers take-answer!)
         "platform.rkt" "projection.rkt" "ui/projection-copy.rkt"
         "../rally/host/gui/list.rkt" "../rally/host/gui/text-field.rkt" "../rally/host/gui/simple.rkt"
         (only-in "../rally/look.rkt" focus-margin) (only-in "ui/layout.rkt" list-inset))
(provide pick pick-item-fields picker-list% pick-stages make-stage stage?)

;; The picker's rows as a list-projection<%> (docs/TEXT-FIRST-SURFACES-DESIGN.md §4): each row's
;; columns joined by a tab. The picker is modal, so it handles ⌘C and ⌘A on its list itself
;; rather than waiting for the menu bar (Ctrl+C and Ctrl+A on Windows).
(define picker-list%
  (class* list-control% (list-projection<%>)
    (init-field title [lines (lambda () '())] [find-row! (lambda (q dir) #f)])
    (super-new)
    (inherit get-selection)
    (define all-selected? #f)
    (define/public (note-selection!) (set! all-selected? #f))
    (define/public (projection-title) title)
    (define/public (projection-text) (string-join (lines) "\n"))
    (define/public (projection-selected-text)
      (define ls (lines))
      (define i (get-selection))
      (cond [all-selected? (projection-text)]
            [(and i (< i (length ls))) (list-ref ls i)]
            [else #f]))
    (define/public (projection-select-all!) (set! all-selected? #t))
    (define/public (projection-find! q [dir 'forward]) (set! all-selected? #f) (find-row! q dir))))

(define (shortcut? ev ch)
  (and (eqv? (send ev get-key-code) ch)
       (if (mac?) (send ev get-meta-down) (send ev get-control-down))))

;; items: list of (list label detail value [extras]). Returns the chosen value, or #f.
;; `extras` is a string or a list of strings (the palette puts the command name and its
;; aliases there). Each of label, detail and extras is scored on its own; the best one counts.
(define (pick-item-fields it)
  (define extra (if (> (length it) 3) (cadddr it) '()))
  (list* (car it) (cadr it) (if (list? extra) extra (list extra))))

(define (default-rank q its) (fuzzy-filter* q its pick-item-fields))

;; One stage of a picker dialog.
;; label: the field's label, or #f. items, columns, cells, initial, footer, no-match, rank: as `pick`.
;; typed: #f (only a row answers) or (string -> (list 'ok value) or (list 'bad sentence)): what typed
;;   text answers when no row is highlighted (a number, free text) or on the new row.
;; new-row: #f or (query -> label): a last row offering the typed text itself (ask-choice #:allow-new?).
;; empty: what the list says when it has no rows at all (a text or number stage).
;; external: #f or a thunk run with the dialog hidden, returning the value or #f to cancel.
(struct stage (label items columns cells initial footer no-match rank typed new-row empty external dim?))

(define (make-stage #:label [label #f] #:items [items '()]
                    #:detail-heading [detail-heading ""]
                    #:columns [columns (list "Name" detail-heading)]
                    #:cells [cells (lambda (it) (list (cadr it)))]
                    #:initial [initial ""] #:footer [footer #f] #:no-match [no-match #f]
                    #:rank [rank default-rank] #:typed [typed #f] #:new-row [new-row #f]
                    #:empty [empty #f] #:external [external #f]
                    #:dim? [dim? #f])         ; item -> #t when its row is drawn in the disabled ink
  (stage label items columns cells initial footer no-match rank typed new-row empty external dim?))

(define typed-marker (string->uninterned-symbol "typed"))
(define (typed-row? it) (eq? (caddr it) typed-marker))

(define (pick prompt items
              #:detail-heading [detail-heading ""]
              #:columns [columns (list "Name" detail-heading)]
              #:cells [cells (lambda (it) (list (cadr it)))]  ; item -> strings for columns 1..N-1
              #:initial [initial ""]
              #:width [width 640]
              #:height [height 440]
              #:style [extra-style '()]
              #:footer [footer #f]                ; (item-or-#f query) -> string, shown under the list
              #:no-match [no-match #f]             ; query -> string, the empty-state row's label
              #:placement [placement #f]           ; (dialog-w dialog-h) -> (cons x y), or #f to center
              ;; query items -> items, best first: the default is plain best-field fuzzy
              ;; matching; lib-quick-open (#290) supplies one that ranks a title match over a
              ;; path-only match, which no single per-field score can express.
              #:rank [rank default-rank]
              #:dim? [dim? #f])                    ; item -> #t draws the row in the disabled ink
  (cond
    [(list? (current-answers))
     ;; A test answering for the person: the answer is an item's value, or #f for Escape.
     (define v (take-answer! prompt))
     (cond [(not v) #f]
           [(member v (map caddr items)) v]
           [else (error 'pick "~s is not one of the choices for ~a" v prompt)])]
    [else
     (define r (pick-stages prompt
                            (make-stage #:items items #:columns columns #:cells cells #:initial initial
                                        #:footer footer #:no-match no-match #:rank rank #:dim? dim?)
                            (lambda (v) #f)
                            #:width width #:height height #:style extra-style #:placement placement))
     (and r (car r))]))

;; first: a stage. next: value -> the next stage, or #f when that was the last.
;; Returns every stage's value, in order, or #f when the person cancelled (Escape, or an empty
;; Return on a list stage, as `pick` always did).
(define (pick-stages prompt first next
                     #:width [width 640] #:height [height 440] #:style [extra-style '()]
                     #:placement [placement #f]
                     #:footer-line? [footer-line? (and (stage-footer first) #t)])
  (define acc '())
  (define st #f)                 ; the stage on show
  (define pending 'cancel)       ; after the dialog closes: 'cancel, 'done, or an external stage
  (define problem #f)            ; what a typed answer got wrong, shown in the footer
  (define shown '())
  (define dlg #f)
  (define lb #f)
  (define tf #f)
  (define footer-msg #f)

  (define (query) (send tf get-value))

  (define (update-footer!)
    (when footer-msg
      (define q (query))
      (define sel (and (pair? shown) (send lb get-selection)))
      (define it (and sel (< sel (length shown)) (list-ref shown sel)))
      (send footer-msg set-label
            (cond [problem problem]
                  [(stage-footer st) ((stage-footer st) (and it (not (typed-row? it)) it) q)]
                  [else ""]))))

  (define (refresh!)
    (define q (query))
    (define items (stage-items st))
    (define ranked (if (string=? q "")
                       (if (> (length items) 200) (take items 200) items)
                       ((stage-rank st) q items)))
    (define new-row
      (and (stage-new-row st)
           (not (string=? (string-trim q) ""))
           (not (for/or ([it (in-list items)]) (string-ci=? (car it) (string-trim q))))
           (list ((stage-new-row st) (string-trim q)) "" typed-marker)))
    (set! shown (if new-row (append ranked (list new-row)) ranked))
    (cond
      [(and (null? shown) (stage-no-match st))
       (send lb set (list (list ((stage-no-match st) q))))
       (send lb set-selection 0)]
      [else
       (send lb set (for/list ([it (in-list shown)])
                      (if (typed-row? it) (list (car it)) (cons (car it) ((stage-cells st) it)))))
       (when (stage-dim? st)
         (send lb set-dimmed! (for/list ([it (in-list shown)]) (and (not (typed-row? it)) ((stage-dim? st) it) #t))))
       (send lb set-selection (and (pair? shown) 0))])
    (update-footer!))

  ;; Each shown row as a line, columns joined by a tab (the empty state shows none).
  (define (shown-lines)
    (for/list ([it (in-list shown)])
      (if (typed-row? it) (car it) (string-join (cons (car it) ((stage-cells st) it)) "\t"))))

  ;; Find in the rows: the next one (wrapping) whose line contains q, ignoring case.
  (define (find-row! q dir)
    (define ls (shown-lines))
    (define n (length ls))
    (define fq (string-foldcase q))
    (define from (or (send lb get-selection) (if (eq? dir 'forward) -1 n)))
    (define hit
      (and (> n 0) (not (string=? fq ""))
           (for/first ([k (in-range 1 (add1 n))]
                       #:when (string-contains? (string-foldcase (list-ref ls (modulo ((if (eq? dir 'forward) + -) from k) n))) fq))
             (modulo ((if (eq? dir 'forward) + -) from k) n))))
    (when hit (send lb set-selection hit) (update-footer!))
    (and hit #t))

  (define (move! delta)
    (send lb note-selection!)
    (when (pair? shown)
      (define cur (or (send lb get-selection) 0))
      (define n (max 0 (min (sub1 (length shown)) (+ cur delta))))
      (send lb set-selection n))
    (update-footer!))

  (define (take! v)
    (set! acc (cons v acc))
    (define n (next v))
    (cond [(not n) (set! pending 'done) (send dlg show #f)]
          [(stage-external n) (set! pending n) (send dlg show #f)]
          [else (enter! n)]))

  (define (accept!)
    (define sel (send lb get-selection))
    (define it (and sel (pair? shown) (< sel (length shown)) (list-ref shown sel)))
    (define typed (stage-typed st))
    (cond
      [(and it (not (typed-row? it))) (take! (caddr it))]
      [typed
       (define r (typed (if it (string-trim (query)) (query))))
       (cond [(eq? (car r) 'ok) (take! (cadr r))]
             [else (set! problem (cadr r)) (update-footer!)])]
      [else (set! pending 'cancel) (send dlg show #f)]))

  (define (make-list-control s)
    (define cols (stage-columns s))
    (define ncols (if cols (length cols) 1))
    (new picker-list% [parent dlg]
         [columns cols] [horiz-margin focus-margin]   ; the list's edge under the field's box
         ;; the last columns are narrow; the first takes the rest
         [fixed (if (= ncols 2) (list 160) (for/list ([_ (in-range 1 ncols)]) 120))]
         [empty (stage-empty s)]
         [title (or (stage-label s) prompt)] [lines shown-lines] [find-row! find-row!]
         [callback (lambda (l e)
                     (send l note-selection!)
                     (if (eq? (send e get-event-type) 'list-box-dclick) (accept!) (update-footer!)))]))

  ;; Show stage s in the dialog: the field's label and text, a list with its columns, the footer.
  (define (enter! s)
    (set! st s)
    (set! problem #f)
    (send tf set-label (stage-label s))
    (send tf set-value (stage-initial s))
    (set! lb (make-list-control s))                ; columns are fixed when a list is made
    (send dlg change-children (lambda (kids) (filter values (list tf lb footer-msg))))
    (refresh!)
    (send tf focus))

  (define (build-dialog!)
    (set! dlg
          (new (class dialog%
                 (define/override (on-subwindow-char receiver ev)
                   (cond
                     [(and (eq? receiver lb) (shortcut? ev #\c)) (copy-projection! lb (send ev get-time-stamp)) #t]
                     [(and (eq? receiver lb) (shortcut? ev #\a)) (send lb projection-select-all!) #t]
                     [else (keys receiver ev)]))
                 (define/private (keys receiver ev)
                   (case (send ev get-key-code)
                     [(escape) (set! pending 'cancel) (send this show #f) #t]
                     [(down) (move! 1) #t]
                     [(up) (move! -1) #t]
                     [(next) (move! 8) #t]
                     [(prior) (move! -8) #t]
                     [(#\return #\newline numpad-enter) (accept!) #t]
                     [else (super on-subwindow-char receiver ev)]))
                 (super-new))
               [label prompt] [parent (ui-parent)] [width width] [height height] [style extra-style]
               [border 8] [spacing 4]))
    (cond [(and placement (placement width height)) => (lambda (pos) (send dlg move (car pos) (cdr pos)))]
          [placement (send dlg center)])
    (set! tf (new text-field-control% [parent dlg] [label #f]
                  [callback (lambda (t e)
                              (when (eq? (send e get-event-type) 'text-field)
                                (set! problem #f)
                                (refresh!)))])))

  (let loop ([s first])
    (cond
      [(stage-external s)
       (define v ((stage-external s)))
       (cond [(not v) #f]
             [else (set! acc (cons v acc))
                   (define n (next v))
                   (if n (loop n) (reverse acc))])]
      [else
       (set! pending 'cancel)
       (unless dlg
         (build-dialog!)
         (when footer-line?
           (set! footer-msg (new label-control% [parent dlg] [label ""] [stretch? #t] [role 'text-2]
                                 [horiz-margin (+ focus-margin list-inset)]))))   ; under the list's text
       (enter! s)
       (queue-callback (lambda () (send tf focus)))   ; runs once the modal dialog is up (as recovery.rkt's OK)
       (send dlg show #t)
       (cond [(eq? pending 'done) (reverse acc)]
             [(eq? pending 'cancel) #f]
             [else (loop pending)])])))
