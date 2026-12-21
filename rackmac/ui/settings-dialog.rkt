#lang racket/base
;; Settings… (#291, settings-dialog-min): a dialog% generated from the define-setting registry
;; (rackmac/settings.rkt), one row per registered setting, grouped by category. Rows apply their
;; setting live through setting-set!, whose own contract check reports (and refuses) a bad value
;; -- so a bad text-field entry is simply left unapplied and the field snaps back to the current
;; value, never raised. An "Edit as Code" button runs the edit-settings role (Base fills it with Customize with Code)
;; (⌘, moves here from that command; see rackmac/commands.rkt).
;;
;; `make-settings-dialog` builds the dialog% but never shows it (same convention as
;; `make-main-frame`), so tests can inspect and drive its controls headless; the `open-settings`
;; command below is the only caller that shows it for real.
;;
;; Every control is Rackmac's own (rackmac/ui/controls/, docs/TEXT-ENGINE-DESIGN.md §8 "The
;; chrome", #536), drawn through the drawing layer: no native control is left. The dialog, its
;; layout panels and its scrolling stay racket/gui's; Tab, Return (Close) and Escape are the
;; controls' own.
(require racket/class racket/gui/base racket/list racket/string racket/runtime-path
         "../settings.rkt" "../command.rkt" "../editor.rkt" "../hook.rkt" "../text-first.rkt" "layout.rkt"
         "../definition-site.rkt" "../show-definition.rkt" "definition-menu.rkt" "controls/main.rkt")
(provide make-settings-dialog settings-dialog-height-cap edit-settings-as-code!)

;; ---- settings.rkt open in a tab ----------------------------------------------------------------
;; The settings file is text first (rackmac/settings.rkt): when it is open in a tab, the tab is the
;; text a change is computed from and where its patch goes (rackmac/text-first.rkt).
(settings-text-reader (lambda (path) (text-first-read path)))
(settings-file-writer (lambda (path old-text new-text edits) (text-first-write! path new-text edits)))

;; Edit as Code: runs the existing Customize with Code command (both Settings dialogs' button).
(define (edit-settings-as-code!) (when (find-command 'customize-with-code) (run-command/safe 'customize-with-code)))

(define (friendly-title name) (default-title name))
;; A setting's own plain-word label (#424) when it gave one, else its name title-cased.
(define (label-for s) (or (setting-label s) (friendly-title (setting-name s))))

;; A setting's current value formatted for a text field.
(define (format-value v) (if (string? v) v (format "~a" v)))

;; Parses a text field's committed text back into a value to try against setting-set!. A numeric
;; default means the field holds a number; anything else is taken as a plain string. A string
;; that will not parse as a number is reported directly (setting-set! never even sees it), the
;; same "reported, not applied" outcome as a value that fails the contract.
(define (commit-text! s field)
  (define name (setting-name s))
  (define raw (send field get-value))
  (cond
    [(number? (setting-default s))
     (define n (string->number raw))
     (if n
         (setting-set! name n)
         (report-error! name (format "~a: ~v is not a number" name raw)))]
    [else (setting-set! name raw)])
  (send field set-value (format-value (setting-ref name))))

;; One control for `s`, added to `parent`, and recorded in `controls` under the setting's name. A
;; value code set (init.rkt, an extension) is shown read-only, saying where, with a link there:
;; code sets it again at every launch, so a change here could only be lost.
(define (add-row! parent* controls s)
  (define name (setting-name s))
  (define label (label-for s))
  (define code-site (definition-site 'setting-value name))
  (define parent (if code-site
                     (new horizontal-panel% [parent parent*] [stretchable-height #f] [alignment '(left center)]
                          [spacing dialog-spacing])
                     parent*))
  (define control
    (cond
      ;; A finite set of values (e.g. editor-theme): a pop-up chooser, its friendly labels from #:choices.
      [(setting-choices s)
       (define pairs (setting-choices s))
       (define values* (map car pairs))
       (define idx (or (index-of values* (setting-ref name)) 0))
       (new chooser-control% [label label] [parent parent] [choices (map cdr pairs)] [selection idx]
            [callback (lambda (c e) (setting-set! name (list-ref values* (send c get-selection))))])]
      ;; A plain boolean: a checkbox.
      [(eq? (setting-contract s) boolean?)
       (new checkbox-control% [label label] [parent parent] [value (and (setting-ref name) #t)]
            [callback (lambda (c e) (setting-set! name (send c get-value)))])]
      ;; Everything else (strings, numbers, anything with its own predicate): a text field,
      ;; applied when the user presses Return so a half-typed number is never reported as invalid.
      [else
       (new text-field-control% [label label] [parent parent] [init-value (format-value (setting-ref name))]
            [callback (lambda (t e) (when (eq? (send e get-event-type) 'text-field-enter)
                                      (commit-text! s t)))])]))
  (hash-set! controls name control)
  (when code-site
    (send control enable #f)
    (new label-control% [parent parent] [label (format "Set by ~a" (site-label code-site))] [role 'text-2])
    (new button-control% [parent parent] [label "Show"] [callback (lambda (b e) (show-definition! code-site))])))

;; The tallest the Settings dialog may be asked to be (#430): 80% of the main display's height,
;; never over 720 pt, so the button row is on screen even on a small laptop.
(define (settings-dialog-height-cap)
  (define-values (w h) (get-display-size))
  (max 300 (min 720 (inexact->exact (floor (* 0.8 h))))))

;; Builds the dialog, unshown. Returns (values dialog control-for), where (control-for name) is
;; the checkbox-control%/chooser-control%/text-field-control% for that registered setting (or #f).
(define (make-settings-dialog)
  (define controls (make-hasheq))
  ;; Right-click on a row: Show Definition, of the define-setting behind it.
  (define (setting-of control)
    (for/first ([(name c) (in-hash controls)] #:when (eq? c control)) name))
  (define dlg (new (class dialog%
                     (define/override (on-subwindow-event receiver e)
                       (define name (and (send e button-down? 'right) (setting-of receiver)))
                       (cond
                         [name
                          (define-values (sx sy) (send receiver client->screen (send e get-x) (send e get-y)))
                          (define-values (x y) (send this screen->client sx sy))
                          (or (popup-definition-menu! this (list (cons 'setting name)) x y)
                              (super on-subwindow-event receiver e))]
                         [else (super on-subwindow-event receiver e)]))
                     (super-new))
                   [label "Settings…"] [parent (ui-parent)]
                   [width 480] [height (settings-dialog-height-cap)] [style '(resize-border)]))
  ;; The categories scroll (#430): a 'vscroll panel reports a small minimum height, so the dialog
  ;; is sized to the cap and the button row below it is always on screen.
  (define body (new vertical-panel% [parent dlg] [border dialog-border] [spacing dialog-spacing]
                    [alignment '(left top)] [style '(vscroll auto-vscroll)]))
  (define categories (sort (remove-duplicates (map setting-category (all-settings))) string<?))
  (for ([category (in-list categories)])
    (define box (new group-panel% [label category] [parent body] [alignment '(left top)]
                     [stretchable-height #f] [spacing 2]))
    (for ([s (in-list (all-settings))] #:when (equal? (setting-category s) category))
      (add-row! box controls s)))
  (define buttons (new horizontal-panel% [parent dlg] [alignment '(right center)] [stretchable-height #f]
                       [border (- dialog-border focus-margin)] [spacing (- dialog-spacing (* 2 focus-margin))]))
  (new button-control% [label "Edit as Code"] [parent buttons]
       [callback (lambda (b e) (send dlg show #f) (run-role-command! 'edit-settings))])
  (new button-control% [label "Close"] [parent buttons] [default? #t]
       [callback (lambda (b e) (send dlg show #f))])
  (values dlg (lambda (name) (hash-ref controls name #f))))

(define-runtime-path settings-rally-module "settings-rally.rkt")

(define-command (open-settings)
  #:icon "settings"
  #:aliases ("settings" "preferences" "options" "settings dialog")
  #:help "Open the Settings dialog."
  #:title "Settings…" #:menu "File" #:menu-order 40 #:keys ("Mod-,")
  #:doc "Open the Settings dialog, generated from every registered setting."
  ;; The dialog is Rally's (settings-rally.rkt; go decided on rally#10). make-settings-dialog above
  ;; is the racket/gui one, kept only until its tests move to the Rally dialog (rally#20).
  (define-values (dlg surface) ((dynamic-require settings-rally-module 'make-settings-dialog/rally)))
  (send dlg show #t))
