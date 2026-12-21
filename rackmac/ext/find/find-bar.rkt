#lang racket/base
;; Find's half of the window (fast path §3, SHELL-CUT): the find bar below the document, one per
;; window (window-bars.rkt), and Find's four commands -- Find, Find and Replace, Find Next, Find
;; Previous. The bar's state and actions are find-session.rkt's, with no window; find-bar-view.rkt
;; draws it on Rally. A list with the keyboard is searched instead (list-search.rkt, core), so
;; Base's commands and Find's need each other not.
;;
;; Find again while the find field has the keyboard selects its text again, as Tab into it does: the
;; document's selection (the match just stepped to) never replaces the query then.
(require racket/class racket/contract/base
         "find-session.rkt" "find-bar-view.rkt"
         (only-in "../../window-bars.rkt" window-bar register-bar! main-bar bar-shown? set-bar-shown! focus-editor!)
         (only-in "../../command.rkt" define-command text-prompt)
         (only-in "../../document-kind.rkt" document-open? editable-document?)
         (only-in "../../editor.rkt" message current-document)
         (only-in "../../projection.rkt" list-projection<%>)
         "../../list-search.rkt")

;; The controller main-bar gives: the window's session and the view that shows it.
(struct find-bar (session element))

(provide
 (contract-out
  [struct find-bar ([session find-session?] [element any/c])]
  [main-find-bar (-> (or/c #f find-bar?))]
  [show-find-bar! (->* () (any/c) void?)]
  [hide-find-bar! (-> void?)]
  [find! (->* ((or/c 'forward 'backward)) (#:from-start? any/c) any)]
  [replace-current! (-> void?)]
  [replace-all! (-> void?)]
  [set-find-options! (->* (string?) (#:replace (or/c #f string?) #:match-case? any/c #:whole-word? any/c
                                     #:regex? any/c #:in-selection? any/c)
                          void?)]
  [ask-find-in-list (parameter/c (-> string? (or/c #f string?)))]))

;; ---- the bar in the window -------------------------------------------------------------------

(register-bar! 'find
               (lambda ()
                 (define fs (make-find-session))
                 (define fb (find-bar fs (find-bar-view fs #:on-close (lambda () (hide-find-bar!)))))
                 (window-bar (find-bar-element fb) fb))
               #:where 'below)

(define (main-find-bar) (main-bar 'find))

;; Runs (act session) on this window's bar; with no window (a script), there is none to act on.
(define (with-session act) (define fb (main-find-bar)) (if fb (act (find-bar-session fb)) (void)))

;; Shown first, then asked for the keyboard: the field is in the window when it takes it.
(define (show-find-bar! [replace? #f])
  (define fb (main-find-bar))
  (when fb
    (cond
      [(and (bar-shown? 'find) (find-bar-field-focused? (find-bar-element fb)))
       (find-session-show-again! (find-bar-session fb) replace?)]
      [else
       (set-bar-shown! 'find #t)
       (find-session-show! (find-bar-session fb) replace?)])))

(define (hide-find-bar!)
  (define fb (main-find-bar))
  (when fb (find-session-hide! (find-bar-session fb)))   ; clears the highlight-all wash (#109)
  (set-bar-shown! 'find #f)
  (focus-editor!))

(define (find! dir #:from-start? [from-start? #f])
  (with-session (lambda (fs) (find-session-find! fs dir #:from-start? from-start?))))
(define (replace-current!) (with-session find-session-replace-current!))
(define (replace-all!) (with-session find-session-replace-all!))

;; What the find bar searches for, without its controls (tests, and recorded actions later).
(define (set-find-options! query #:replace [replacement #f] #:match-case? [case? #f]
                           #:whole-word? [word? #f] #:regex? [regex? #f] #:in-selection? [in-selection? #f])
  (with-session (lambda (fs) (find-session-set-options! fs query replacement case? word? regex? in-selection?))))

;; ---- Find's commands ---------------------------------------------------------------------------

;; Find in a list asks for the words (a parameter, so tests answer it).
(define ask-find-in-list
  (make-parameter (lambda (title) (text-prompt "Find" (format "Find in ~a:" title) ""))))

;; A document may be editable yet refuse typing (a .docx, its `typing-refusal`); Replace types, so
;; it asks. The same test as commands.rkt's.
(define (typing-allowed?)
  (define doc (current-document))
  (not (and (object-method-arity-includes? doc 'typing-refusal 0) (send doc typing-refusal))))

(define-command (find)
  #:when (lambda () (or (and ((projection-in-focus)) #t) (document-open?)))
  #:icon "find"
  #:aliases ("search" "find in document")
  #:help "Search for text in this document."
  #:title "Find…" #:menu "Edit" #:menu-order 30 #:keys ("Mod-f")
  (define p ((projection-in-focus)))
  (cond [(not p) (show-find-bar! #f)]
        [(is-a? p list-projection<%>)
         (define q ((ask-find-in-list) (send p projection-title)))
         (when (and q (not (string=? q "")))
           (unless (search-list! p q) (message "No rows match \"~a\"." q)))]
        [else (message "This list cannot be searched.")]))
(define-command (replace)
  #:when (lambda () (and (editable-document?) (typing-allowed?) (not ((projection-in-focus)))))
  #:icon "replace"
  #:aliases ("find and replace" "substitute")
  #:help "Find text and replace it with something else."
  #:title "Find and Replace…" #:menu "Edit" #:menu-order 31
  #:keys/mac ("Mod-Alt-f") #:keys/windows ("Ctrl-h")
  (show-find-bar! #t))
(define-command (find-next)
  #:when (lambda () (or (and ((projection-in-focus)) #t) (document-open?)))
  #:icon "arrow-down"
  #:aliases ("next match" "search again")
  #:help "Jump to the next match."
  #:title "Find Next" #:menu "Edit" #:menu-order 32 #:keys/mac ("Mod-g") #:keys/windows ("F3")
  (unless (find-in-list! 'forward) (find! 'forward)))
(define-command (find-previous)
  #:when (lambda () (or (and ((projection-in-focus)) #t) (document-open?)))
  #:icon "arrow-up"
  #:aliases ("previous match")
  #:help "Jump to the previous match."
  #:title "Find Previous" #:menu "Edit" #:menu-order 33
  #:keys/mac ("Mod-Shift-g") #:keys/windows ("Shift-F3")
  (unless (find-in-list! 'backward) (find! 'backward)))


;; The hooks this module runs, in the table extensions read (hardening item 2: a feature's hooks are its own).
(require (only-in "../../hook-names.rkt" declare-hook!))
(declare-hook! 'reveal-range '(document start end) "a range should be shown (a fold around it opened)" #:public? #f)
