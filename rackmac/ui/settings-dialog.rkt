#lang racket/base
;; The Settings dialog: one Rally window built from the settings registry (issue #666's port). The
;; view is a function of the registry (`settings-view`), so tests drive it headless, by keys and
;; clicks, and compare its accessibility tree.
;;
;; One row per registered setting, grouped by category in a scrolling body with the buttons below it;
;; a #:choices setting is a choice, a boolean a checkbox, anything else a text field applied on Return
;; (a number parsed first; a bad value reported and the field put back); a value set by code is shown
;; read-only with "Set by ..." and Show; Edit as Code and Close (Return closes, Escape closes); a
;; right-click on a row's label or control (or Shift-F10, or the Menu key) offers Show Definition when
;; the setting has a recorded definition.
;;
;; The Settings… command (open-settings) opens it.
(require racket/class racket/list
         "../settings.rkt" "../command.rkt" "../editor.rkt" "../hook.rkt" "../text-first.rkt"
         "../definition-site.rkt" "../show-definition.rkt"
         "../../rally/signal.rkt" "../../rally/element.rkt" "../../rally/layout.rkt"
         "../../rally/controls/simple.rkt" "../../rally/elements/text-field.rkt"
         "../../rally/controls/choice.rkt" "../../rally/elements/scroll-area.rkt" "../../rally/controls/menu.rkt"
         (only-in "../../rally/host/window.rkt" open-window window-close! window-closed? screens host-screen-h)
         "../../rally/theme/default.rkt"
         (only-in "tokens.rkt" current-appearance))

;; ---- settings.rkt open in a tab ----------------------------------------------------------------
;; The settings file is text first (rackmac/settings.rkt): when it is open in a tab, the tab is the
;; text a change is computed from and where its patch goes (rackmac/text-first.rkt).
(settings-text-reader (lambda (path) (text-first-read path)))
(settings-file-writer (lambda (path old-text new-text edits) (text-first-write! path new-text edits)))
(provide settings-view open-settings-window! settings-dialog-height-cap edit-settings-as-code!)

(define (edit-settings-as-code!) (run-role-command! 'edit-settings))   ; Base's Customize with Code

;; The tallest the Settings dialog may be asked to be (#430): 80% of the main screen's height, never
;; over 720 pt, so the button row is on screen even on a small laptop.
(define (settings-dialog-height-cap)
  (define ss (screens))
  (define h (if (pair? ss) (host-screen-h (car ss)) 900))
  (max 300 (min 720 (inexact->exact (floor (* 0.8 h))))))

(define (label-for s) (or (setting-label s) (default-title (setting-name s))))

;; A row's right-click menu: Show Definition for the setting's recorded definition, or none.
(define (definition-context-menu name)
  (lambda ()
    (define loc (first-definition-site (list (cons 'setting name))))
    (and loc (menu (list (menu-item "Show Definition" (lambda () ((definition-opener) loc))))))))
(define (format-value v) (if (string? v) v (format "~a" v)))

;; The text a field holds, applied: a number parsed when the default is one; then the field shows
;; the value that holds (the new one, or the old one when it was refused).
(define (commit-text! s text-signal raw)
  (define name (setting-name s))
  (cond
    [(number? (setting-default s))
     (define n (string->number raw))
     (if n (setting-set! name n) (report-error! name (format "~a: ~v is not a number" name raw)))]
    [else (setting-set! name raw)])
  (signal-set! text-signal (format-value (setting-ref name))))

;; One setting's control, for the grid's second column at row r; on-menu is its right-click menu.
(define (control-for s #:row r #:context-menu on-menu)
  (define name (setting-name s))
  (define label (label-for s))
  (define code-site (definition-site 'setting-value name))
  (define enabled? (not code-site))
  ;; the cell's placement and menu go on the control, or on the row that holds it
  (define-values (gr gc menu*) (if code-site (values 0 0 #f) (values r 1 on-menu)))
  (define control
    (cond
      [(setting-choices s)
       (define pairs (setting-choices s))
       (define vals (map car pairs))
       (choice (map cdr pairs) #:selection (or (index-of vals (setting-ref name)) 0) #:enabled? enabled?
                #:name label #:key name
                #:grid-row gr #:grid-column gc #:context-menu menu*
                #:on-change (lambda (i) (setting-set! name (list-ref vals i))))]
      [(eq? (setting-contract s) boolean?)
       (checkbox label #:checked? (and (setting-ref name) #t) #:enabled? enabled? #:key name
                 #:grid-row gr #:grid-column gc #:context-menu menu*
                 #:on-change (lambda (on?) (setting-set! name on?)))]
      [else
       (define text (signal (format-value (setting-ref name))))
       ;; one-way binding: the field shows `text`, so typing is stored there as it happens
       (text-field text #:enabled? enabled? #:name label #:key name #:grow 1
                   #:grid-row gr #:grid-column gc #:context-menu menu*
                   #:on-change (lambda (raw) (signal-set! text raw))
                   #:on-enter (lambda (raw) (commit-text! s text raw)))]))
  (if code-site
      (row #:gap 8 #:align 'center #:grid-row r #:grid-column 1 #:context-menu on-menu
             control
             (text (format "Set by ~a" (site-label code-site)) #:style-class 'secondary)
             (button "Show" #:action (lambda () (show-definition! code-site))))
      control))

;; The whole dialog's content. close: what Close and Escape do; edit-as-code: the other button.
(define (settings-view #:close close #:edit-as-code edit-as-code)
  (define categories (sort (remove-duplicates (map setting-category (all-settings))) string<?))
  (define sections
    (for/list ([category (in-list categories)])
      (define rows (filter (lambda (s) (equal? (setting-category s) category)) (all-settings)))
      (define cells
        (append*
         (for/list ([s (in-list rows)] [r (in-naturals)])
           (define boolean-row? (and (not (setting-choices s)) (eq? (setting-contract s) boolean?)))
           (define on-menu (definition-context-menu (setting-name s)))
           (list (and (not boolean-row?)
                      (text (label-for s) #:grid-row r #:grid-column 0 #:align-self 'center #:context-menu on-menu))
                 (control-for s #:row r #:context-menu on-menu)))))
      (column #:gap 6 #:name category
             (text category #:style-class 'heading)
             (apply grid #:columns (list auto (fr 1)) #:rows (for/list ([_ rows]) auto)
                    #:column-gap 12 #:row-gap 4 (filter values cells)))))
  (column #:padding 16 #:gap 12
         #:keys (hash 'enter close 'escape close)
         (scroll-area #:grow 1 (apply column #:gap 16 #:padding 4 sections))
         (row #:gap 8 #:align 'center
                (column #:grow 1)
                (button "Edit as Code" #:action (lambda () (edit-as-code)))
                (button "Close" #:style-class 'accent #:action (lambda () (close))))))

;; Opens the dialog (or leaves the open one as it is), and returns its window.
(define (follow-appearance) (if (eq? current-appearance 'dark) dark-theme light-theme))
(define the-window #f)
(define (open-settings-window! #:theme [theme (follow-appearance)])
  (unless (and the-window (not (window-closed? the-window)))
    (define (close) (when the-window (window-close! the-window)))
    (define tree (settings-view #:close close
                                #:edit-as-code (lambda () (close) (edit-settings-as-code!))))
    (set! the-window (open-window tree #:title "Settings…" #:width 520 #:height (settings-dialog-height-cap)
                                  #:theme theme)))
  the-window)

(define-command (open-settings)
  #:icon "settings"
  #:aliases ("settings" "preferences" "options" "settings dialog")
  #:help "Open the Settings dialog."
  #:title "Settings…" #:menu "File" #:menu-order 40 #:keys ("Mod-,")
  #:doc "Open the Settings dialog, generated from every registered setting."
  (void (open-settings-window!)))
