#lang racket/base
;; The find bar on Rally: the rows below the document that find-session.rkt's state is shown in
;; (docs/PRODUCT.md, "The window" and the old UI design §7.4 (git history)). A function from the session's signals to elements;
;; what the person does goes back through the session's procedures, so data flows one way.
;;
;;   Find [query]  3 of 12  [ ] Match case  [ ] Whole word  Advanced ▾  ↑  ↓  ✕
;;   Replace [replacement]  Replace  Replace All              (Find and Replace only)
;;   [ ] Regular expression  [ ] In selection                (Advanced, on demand)
;;
;; The keyboard, in either field: Return steps forward (Replace in the replace field), Shift-Return
;; back, Escape closes the bar (on-close: the document gets the keyboard back). Tab moves through
;; the fields and controls (rally's focus order). The count has a fixed width, so the row does not
;; move as it changes; its colour follows what it says (accent, or error for no match).
(require racket/contract/base
         (only-in "../../../rally/signal.rkt" signal-ref signal-map signal-observe!)
         (only-in "../../../rally/layout.rkt" column row)
         (only-in "../../../rally/controls/simple.rkt" text button checkbox)
         (only-in "../../../rally/controls/icon-button.rkt" icon-button)
         (only-in "../../../rally/elements/text-field.rkt" text-field text-field-select-all!)
         (only-in "../../../rally/element.rkt" element? has-state?)
         (only-in "../../../rally/root.rkt" root-focus! element-root-of)
         "find-session.rkt")

(provide (contract-out
          [find-bar-view (->* (find-session?) (#:on-close (-> any)) element?)]
          [find-bar-view-parts (-> element? (hash/c symbol? element?))]
          [find-bar-field-focused? (-> element? boolean?)]))

;; The count's width: fixed, so the row does not move as the count changes.
(define count-width 210)

;; Every part a test or the bar's owner reaches, by name, for each view.
(define parts (make-weak-hasheq))
(define (find-bar-view-parts v) (hash-ref parts v))
(define (find-bar-field-focused? v) (and (has-state? (hash-ref (find-bar-view-parts v) 'find-field) 'focused) #t))

(define (find-bar-view fs #:on-close [on-close void])
  (define (step dir) (lambda () (find-session-find! fs dir)))
  (define (option label which sig)
    (checkbox label #:checked? sig #:on-change (lambda (on?) (find-session-set-option! fs which on?))))
  (define find-field
    (text-field #:value (find-session-query fs) #:name "Find" #:placeholder "Find"
                #:on-change (lambda (s) (find-session-set-query! fs s))
                #:on-enter (lambda (_) (find-session-find! fs 'forward))
                #:keys (hash '(shift enter) (step 'backward) 'escape on-close)
                #:grow 1))
  (define replace-field
    (text-field #:value (find-session-replacement fs) #:name "Replace" #:placeholder "Replace"
                #:on-change (lambda (s) (find-session-set-replacement! fs s))
                #:on-enter (lambda (_) (find-session-replace-current! fs))
                #:keys (hash '(shift enter) (step 'backward) 'escape on-close)
                #:grow 1))
  (define count
    (text (find-session-count fs) #:name "Matches" #:min-width count-width #:max-width count-width
          #:style-class (signal-map (lambda (role) (and (memq role '(accent error)) role))
                                    (find-session-count-role fs))))
  (define (action-button label act) (button label #:action act))
  (define replace-all (action-button "Replace All" (lambda () (find-session-replace-all! fs))))
  (define regex (option "Regular expression" 'regex? (find-session-regex? fs)))
  (define in-selection (option "In selection" 'in-selection? (find-session-in-selection? fs)))
  (define close (icon-button 'dismiss #:name "Close" #:action on-close))
  (define advanced
    (button (signal-map (lambda (on?) (if on? "Advanced ▴" "Advanced ▾")) (find-session-advanced-shown? fs))
            #:action (lambda () (find-session-toggle-advanced! fs))))
  (define view
    (column
     #:padding 8 #:gap 8
     (row #:gap 8 #:align 'center
          (text "Find") find-field count
          (option "Match case" 'case? (find-session-case? fs))
          (option "Whole word" 'word? (find-session-word? fs))
          advanced
          (icon-button 'arrow-up #:name "Previous" #:action (step 'backward))
          (icon-button 'arrow-down #:name "Next" #:action (step 'forward))
          close)
     (row #:gap 8 #:align 'center #:visible? (find-session-replace-shown? fs)
          (text "Replace") replace-field
          (action-button "Replace" (lambda () (find-session-replace-current! fs)))
          replace-all)
     (row #:gap 8 #:align 'center #:visible? (find-session-advanced-shown? fs)
          regex in-selection)))
  ;; The session asks for the keyboard (the bar opened, or Find again): the find field takes it, its
  ;; text selected so typing replaces the query.
  (signal-observe! (find-session-focus-requests fs)
                   (lambda (_)
                     (define r (element-root-of find-field))
                     (when r
                       (root-focus! r find-field)
                       (text-field-select-all! find-field))))
  (hash-set! parts view (hasheq 'find-field find-field 'replace-field replace-field 'count count
                                'advanced advanced 'replace-all replace-all 'regex regex
                                'in-selection in-selection 'close close))
  view)
