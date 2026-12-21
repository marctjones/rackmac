#lang racket/base
;; One picker for everything: command palette, quick open, buffer switcher, mode chooser,
;; the shortcut cheat sheet. Type to fuzzy-filter, Up/Down to move, Enter to choose, Esc to
;; cancel. Extended per docs/UI-DESIGN.md §2/§7.3 with extra columns, a footer line that
;; tracks the highlighted row, a helpful empty state, and custom placement; callers that use
;; none of that (Quick Open, Language, Line Endings) are unaffected.
;;
;; The window is a racket/gui `dialog%` holding one Rally surface (rally issue #20): a text field, a
;; list-view with columns and headings, and a footer line, drawn by Rally. Up, Down, Page Up, Page
;; Down, Return and Escape are the dialog's, taken before the surface sees them, so they work from
;; the field and from the list alike. The surface is the list's list-projection<%> (Copy, Select
;; All, Find), and answers tests' questions about what the dialog shows.
;;
;; Stages (docs/COMMAND-ARGS-DESIGN.md §5): `pick-stages` keeps one dialog and changes what is in it
;; -- the field's label, the list, the footer -- after each Return, which is how the palette asks a
;; command's arguments one after another in its own field. Escape at any stage cancels them all. A
;; stage may also be typed text (a number, a name) or run outside the dialog (the Open panel). `pick`
;; is one stage. Under current-answers (command.rkt) `pick` takes the next answer and opens nothing.
(require racket/class racket/gui/base racket/list racket/string "fuzzy.rkt" "editor.rkt"
         (only-in "command.rkt" current-answers take-answer!)
         "platform.rkt" "projection.rkt" "ui/projection-copy.rkt" (only-in "ui/tokens.rkt" current-appearance)
         "../rally/signal.rkt" (only-in "../rally/element.rkt" property) "../rally/layout.rkt" "../rally/root.rkt" "../rally/item-source.rkt"
         "../rally/elements/text.rkt" "../rally/elements/text-field.rkt" "../rally/elements/list-view.rkt"
         "../rally/host/gui/surface.rkt" "../rally/theme/default.rkt")
(provide pick pick-item-fields pick-stages make-stage stage? picker-surface%)

(define (shortcut? ev ch)
  (and (eqv? (send ev get-key-code) ch)
       (if (mac?) (send ev get-meta-down) (send ev get-control-down))))

(define (follow-appearance) (if (eq? current-appearance 'dark) dark-theme light-theme))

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

;; The dialog's surface: a Rally tree plus the list's projection. `session` is the closures of the
;; pick-stages call that made it (a hash), so this class keeps no picker state of its own.
(define picker-surface%
  (class* rally-surface% (list-projection<%>)
    (init-field session)
    (super-new)
    (define (op name . args) (apply (hash-ref session name) args))
    ;; list-projection<%>
    (define/public (projection-title) (op 'title))
    (define/public (projection-text) (string-join (op 'lines) "\n"))
    (define/public (projection-selected-text)
      (define ls (op 'lines))
      (define i (op 'selection))
      (cond [(op 'all-selected?) (projection-text)]
            [(and i (< i (length ls))) (list-ref ls i)]
            [else #f]))
    (define/public (projection-select-all!) (op 'select-all!))
    (define/public (projection-find! q [dir 'forward]) (op 'find-row! q dir))
    ;; what the dialog shows, for tests and for the dialog's own keys
    (define/public (type! q) (op 'type! q))
    (define/public (get-query) (op 'query))
    (define/public (get-field-label) (op 'label))
    (define/public (get-footer) (op 'footer))
    (define/public (get-row-count) (length (op 'lines)))
    (define/public (get-row i) (list-ref (op 'lines) i))
    (define/public (get-selection) (op 'selection))
    (define/public (row-dimmed? i) (op 'dimmed? i))
    (define/public (get-empty-text) (op 'empty))
    (define/public (has-footer?) (op 'footer-line?))
    (define/public (select-row! i) (op 'select! i))      ; as a click on row i
    (define/public (list-focused?) (op 'list-focused?))
    (define/public (focus-list!) (op 'focus-list!))))

;; first: a stage. next: value -> the next stage, or #f when that was the last.
;; Returns every stage's value, in order, or #f when the person cancelled (Escape, or an empty
;; Return on a list stage, as `pick` always did).
(define (pick-stages prompt first next
                     #:width [width 640] #:height [height 440] #:style [extra-style '()]
                     #:placement [placement #f]
                     #:footer-line? [footer-line? (and (stage-footer first) #t)]
                     #:theme [theme follow-appearance])
  (define acc '())
  (define pending 'cancel)       ; after the dialog closes: 'cancel, 'done, or an external stage
  (define dlg #f)
  (define surface #f)
  (define all-selected? #f)

  ;; What the surface shows, as signals: the stage, the typed text, the rows, the highlighted row
  ;; (an index into the rows), a typed answer's problem, and the footer.
  (define st (signal first))
  (define query (signal ""))
  (define shown (signal '()))
  (define sel (signal #f))
  (define problem (signal #f))
  (define footer (signal ""))
  (define (stage) (signal-ref st))

  (define (update-footer!)
    (define i (signal-ref sel))
    (define rows (signal-ref shown))
    (define it (and i (< i (length rows)) (list-ref rows i)))
    (signal-set! footer
                 (cond [(signal-ref problem) => values]
                       [(stage-footer (stage)) ((stage-footer (stage)) (and it (not (typed-row? it)) it) (signal-ref query))]
                       [else ""])))

  (define (refresh!)
    (define s (stage))
    (define q (signal-ref query))
    (define items (stage-items s))
    (define ranked (if (string=? q "")
                       (if (> (length items) 200) (take items 200) items)
                       ((stage-rank s) q items)))
    (define new-row
      (and (stage-new-row s)
           (not (string=? (string-trim q) ""))
           (not (for/or ([it (in-list items)]) (string-ci=? (car it) (string-trim q))))
           (list ((stage-new-row s) (string-trim q)) "" typed-marker)))
    (with-transaction
      (signal-set! shown (if new-row (append ranked (list new-row)) ranked))
      (signal-set! sel (and (pair? (signal-ref shown)) 0)))
    (set! all-selected? #f)
    (update-footer!))

  ;; Each shown row as a line, columns joined by a tab.
  (define (shown-lines)
    (for/list ([it (in-list (signal-ref shown))])
      (if (typed-row? it) (car it) (string-join (cons (car it) ((stage-cells (stage)) it)) "\t"))))

  (define (select! i)
    (signal-set! sel i)
    (when i (list-view-scroll-to! lv i))
    (update-footer!))

  ;; Find in the rows: the next one (wrapping) whose line contains q, ignoring case.
  (define (find-row! q dir)
    (set! all-selected? #f)
    (define ls (shown-lines))
    (define n (length ls))
    (define fq (string-foldcase q))
    (define from (or (signal-ref sel) (if (eq? dir 'forward) -1 n)))
    (define step (if (eq? dir 'forward) + -))
    (define hit
      (and (> n 0) (not (string=? fq ""))
           (for/first ([k (in-range 1 (add1 n))]
                       #:when (string-contains? (string-foldcase (list-ref ls (modulo (step from k) n))) fq))
             (modulo (step from k) n))))
    (when hit (select! hit))
    (and hit #t))

  (define (move! delta)
    (set! all-selected? #f)
    (define rows (signal-ref shown))
    (when (pair? rows)
      (select! (max 0 (min (sub1 (length rows)) (+ (or (signal-ref sel) 0) delta))))))

  (define (take! v)
    (set! acc (cons v acc))
    (define n (next v))
    (cond [(not n) (set! pending 'done) (send dlg show #f)]
          [(stage-external n) (set! pending n) (send dlg show #f)]
          [else (enter! n)]))

  (define (accept!)
    (define i (signal-ref sel))
    (define rows (signal-ref shown))
    (define it (and i (< i (length rows)) (list-ref rows i)))
    (define typed (stage-typed (stage)))
    (cond
      [(and it (not (typed-row? it))) (take! (caddr it))]
      [typed
       (define r (typed (if it (string-trim (signal-ref query)) (signal-ref query))))
       (cond [(eq? (car r) 'ok) (take! (cadr r))]
             [else (signal-set! problem (cadr r)) (update-footer!)])]
      [else (set! pending 'cancel) (send dlg show #f)]))

  (define (type! q)
    (signal-set! query q)
    (signal-set! problem #f)
    (refresh!))

  ;; ---- the tree -------------------------------------------------------------------------------
  ;; The first column takes what the others leave; a second is 160 wide, more are 120 each.
  (define (columns-of s)
    (define cols (stage-columns s))
    (and cols
         (for/list ([c (in-list cols)] [i (in-naturals)])
           (list c (cond [(zero? i) #f] [(= (length cols) 2) 160] [else 120])))))
  (define (source-of rows s)
    (list-source (for/list ([it (in-list rows)] [i (in-naturals)]) (cons i it))
                 #:key car
                 #:label (lambda (p) (car (cdr p)))
                 #:cells (lambda (p) (if (or (typed-row? (cdr p)) (not (stage-columns s))) '() ((stage-cells s) (cdr p))))
                 #:dimmed? (lambda (p) (and (stage-dim? s) (not (typed-row? (cdr p))) ((stage-dim? s) (cdr p)) #t))))
  (define field
    (text-field query #:grow 0 #:name prompt
                #:on-change type!))
  (define lv
    (list-view #:source (signal-map source-of shown st)
               #:columns (signal-map columns-of st)
               #:empty (signal-map (lambda (s q rows)
                                     (cond [(pair? rows) #f]
                                           [(and (pair? (stage-items s)) (stage-no-match s)) ((stage-no-match s) q)]
                                           [else (stage-empty s)]))
                                   st query shown)
               #:selected sel
               #:on-select (lambda (p) (set! all-selected? #f) (signal-set! sel (car p)) (update-footer!))
               #:on-activate (lambda (p) (signal-set! sel (car p)) (accept!))
               #:grow 1 #:name prompt))
  (define view
    (column #:padding 8 #:gap 6
            (text (signal-map (lambda (s) (or (stage-label s) "")) st)
                  #:visible? (signal-map (lambda (s) (and (stage-label s) #t)) st))
            field
            lv
            (and footer-line? (text footer #:style-class 'secondary))))

  (define session
    (hasheq 'title (lambda () (or (stage-label (stage)) prompt))
            'lines shown-lines
            'selection (lambda () (signal-ref sel))
            'all-selected? (lambda () all-selected?)
            'select-all! (lambda () (set! all-selected? #t))
            'find-row! find-row!
            'type! type!
            'query (lambda () (signal-ref query))
            'label (lambda () (stage-label (stage)))
            'footer (lambda () (signal-ref footer))
            'dimmed? (lambda (i) (source-dimmed? (property lv 'source) (cons i (list-ref (signal-ref shown) i))))
            'empty (lambda () (property lv 'empty))
            'footer-line? (lambda () footer-line?)
            'select! (lambda (i) (set! all-selected? #f) (select! i))
            'list-focused? (lambda () (eq? (root-focused (send surface get-root)) lv))
            'focus-list! (lambda () (root-focus! (send surface get-root) lv))))

  ;; Show stage s: the field's label and text, a list with its columns, the footer.
  (define (enter! s)
    (with-transaction
      (signal-set! st s)
      (signal-set! problem #f)
      (signal-set! query (stage-initial s)))
    (refresh!)
    (when surface (root-focus! (send surface get-root) field)))

  (define (build-dialog!)
    (set! dlg
          (new (class dialog%
                 (define/override (on-subwindow-char receiver ev)
                   (define on-list? (and surface (send surface list-focused?)))
                   (cond
                     [(and on-list? (shortcut? ev #\c)) (copy-projection! surface (send ev get-time-stamp)) #t]
                     [(and on-list? (shortcut? ev #\a)) (send surface projection-select-all!) #t]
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
               [label prompt] [parent (ui-parent)] [width width] [height height] [style extra-style]))
    (cond [(and placement (placement width height)) => (lambda (pos) (send dlg move (car pos) (cdr pos)))]
          [placement (send dlg center)])
    (set! surface (new picker-surface% [parent dlg] [tree view] [theme theme] [session session])))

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
       (unless dlg (build-dialog!))
       (enter! s)
       (queue-callback (lambda () (send surface focus)))   ; runs once the modal dialog is up
       (send dlg show #t)
       (cond [(eq? pending 'done) (reverse acc)]
             [(eq? pending 'cancel) #f]
             [else (loop pending)])])))
