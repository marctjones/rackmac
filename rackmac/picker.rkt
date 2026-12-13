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
(require racket/class racket/gui/base racket/list racket/string "fuzzy.rkt" "editor.rkt"
         "platform.rkt" "projection.rkt" "ui/projection-copy.rkt"
         "ui/controls/list.rkt" "ui/controls/text-field.rkt" "ui/controls/simple.rkt"
         (only-in "ui/controls/look.rkt" focus-margin) (only-in "ui/layout.rkt" list-inset))
(provide pick pick-item-fields picker-list%)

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
              #:rank [rank (lambda (q its) (fuzzy-filter* q its pick-item-fields))])
  (define result #f)
  (define shown '())
  (define ncols (length columns))
  (define lb #f)
  (define tf #f)
  (define footer-msg #f)

  (define (update-footer!)
    (when footer-msg
      (define q (send tf get-value))
      (define sel (and (pair? shown) (send lb get-selection)))
      (define it (and sel (< sel (length shown)) (list-ref shown sel)))
      (send footer-msg set-label (footer it q))))

  (define (refresh!)
    (define q (send tf get-value))
    (set! shown
          (if (string=? q "")
              (if (> (length items) 200) (take items 200) items)
              (rank q items)))
    (cond
      [(and (null? shown) no-match)
       (send lb set (list (list (no-match q))))
       (send lb set-selection 0)]
      [else
       (send lb set (for/list ([it (in-list shown)]) (cons (car it) (cells it))))
       (send lb set-selection (and (pair? shown) 0))])
    (update-footer!))

  ;; Each shown row as a line, columns joined by a tab (the empty state shows none).
  (define (shown-lines)
    (for/list ([it (in-list shown)]) (string-join (cons (car it) (cells it)) "\t")))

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

  (define (accept!)
    (define sel (send lb get-selection))
    (when (and sel (pair? shown) (< sel (length shown)))
      (set! result (caddr (list-ref shown sel))))
    (send dlg show #f))

  (define dlg
    (new (class dialog%
           (define/override (on-subwindow-char receiver ev)
             (cond
               [(and (eq? receiver lb) (shortcut? ev #\c)) (copy-projection! lb (send ev get-time-stamp)) #t]
               [(and (eq? receiver lb) (shortcut? ev #\a)) (send lb projection-select-all!) #t]
               [else (keys receiver ev)]))
           (define/private (keys receiver ev)
             (case (send ev get-key-code)
               [(escape) (send this show #f) #t]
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

  (set! tf (new text-field-control% [parent dlg] [label #f] [init-value initial]
                [callback (lambda (t e) (when (eq? (send e get-event-type) 'text-field) (refresh!)))]))
  (set! lb (new picker-list% [parent dlg]
                [columns columns] [horiz-margin focus-margin]   ; the list's edge under the field's box
                ;; the last columns are narrow; the first takes the rest
                [fixed (if (= ncols 2) (list 160) (for/list ([_ (in-range 1 ncols)]) 120))]
                [title prompt] [lines shown-lines] [find-row! find-row!]
                [callback (lambda (l e)
                            (send l note-selection!)
                            (if (eq? (send e get-event-type) 'list-box-dclick) (accept!) (update-footer!)))]))
  (when footer
    (set! footer-msg (new label-control% [parent dlg] [label ""] [stretch? #t] [role 'text-2]
                                      [horiz-margin (+ focus-margin list-inset)])))   ; under the list's text
  (refresh!)
  (queue-callback (lambda () (send tf focus)))   ; runs once the modal dialog is up (as recovery.rkt's OK)
  (send dlg show #t)
  result)
