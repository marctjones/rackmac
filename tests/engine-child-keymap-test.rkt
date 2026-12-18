#lang racket/base
;; An extension's Language that is a child of an engine Language's old name and has no codec of its own
;; (a child of markdown-mode or of a code Language) runs on that engine Language's document (buffer.rkt's
;; tab-codec), and so takes the engine Language's keys too: the keys its keymap binds and the ones a
;; person or an extension binds for it (bind-key! #:mode 'markdown-engine-mode), below the child's own
;; and above the old name's (mode.rkt's mode-keymaps; K's gap, wave 3).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "engine-test-language.rkt")
(require rackunit racket/class racket/list
         (only-in "../rackmac/editor.rkt" kill-buffer!)
         (only-in "../rackmac/lang-engines.rkt")
         "../rackmac/mode.rkt" "../rackmac/keymap.rkt")

(define (command-for b seq)
  (define-values (kind cmd) (lookup-key (send b get-keymaps) (parse-key-sequence seq)))
  cmd)

;; A key only the engine Language binds: in its own keymap, and in its person's keymap.
(keymap-bind! (mode-keymap (find-mode 'markdown-engine-mode)) "Mod-Shift-F9" 'engine-own-test-command)
(keymap-bind! (mode-user-keymap 'markdown-engine-mode) "Mod-Shift-F10" 'engine-user-test-command)

(register-mode! 'memo-child-test-mode #:label "Memo" #:parent 'markdown-mode
                #:keymap (make-keymap/pairs 'memo-child-test-mode
                                            (list (cons "Mod-Shift-F11" 'memo-own-test-command)
                                                  (cons "Mod-Shift-F9" 'memo-wins-test-command))))
(register-mode! 'memo-grandchild-test-mode #:label "Memo 2" #:parent 'memo-child-test-mode)

(test-case "a codec-less child of markdown-mode runs in the engine and takes the engine Language's keys"
  (define b (new-engine-buffer! "memo.md" #:mode 'memo-child-test-mode))
  (check-eq? (send b get-mode) 'memo-child-test-mode "the tab keeps its own Language")
  (check-eq? (command-for b "Mod-Shift-F10") 'engine-user-test-command "the engine Language's person's keys")
  (check-eq? (command-for b "Mod-Shift-F11") 'memo-own-test-command "its own keys")
  (check-eq? (command-for b "Mod-Shift-F9") 'memo-wins-test-command "its own keys come first")
  (check-eq? (command-for b "Mod-]") 'demote-heading "Markdown's keys")
  (kill-buffer! b))

(test-case "a grandchild takes them too, below its parent's own"
  (define b (new-engine-buffer! "memo2.md" #:mode 'memo-grandchild-test-mode))
  (check-eq? (command-for b "Mod-Shift-F10") 'engine-user-test-command)
  (check-eq? (command-for b "Mod-Shift-F9") 'memo-wins-test-command)
  (kill-buffer! b))

(test-case "the engine Language itself has each layer once, and plain text's is not added to a note"
  (define kms (mode-keymaps 'markdown-engine-mode))
  (check-equal? (length kms) (length (remove-duplicates kms eq?)))
  (check-false (memq (mode-user-keymap 'plain-text-engine-mode) kms)))

(test-case "a child Language's own engine Language is not repeated"
  (define kms (mode-keymaps 'memo-child-test-mode))
  (check-equal? (length kms) (length (remove-duplicates kms eq?)))
  (check-not-false (memq (mode-keymap (find-mode 'markdown-engine-mode)) kms))
  (check-false (memq (mode-user-keymap 'plain-text-engine-mode) kms)
               "only the nearest claimed ancestor's engine Language"))

(register-mode! 'memo-minor-test-mode #:minor? #t #:label "Memo minor"
                #:keymap (make-keymap/pairs 'memo-minor-test-mode (list (cons "Mod-Shift-F12" 'memo-minor-test-command))))
(register-mode! 'memo-orphan-test-mode #:label "Orphan")

(test-case "a minor mode, or a Language under no claimed ancestor, borrows no engine Language's keys"
  (for ([n '(memo-minor-test-mode memo-orphan-test-mode)])
    (define kms (mode-keymaps n))
    (check-false (memq (mode-user-keymap 'plain-text-engine-mode) kms) (format "~a: no plain text layer" n))
    (check-false (memq (mode-user-keymap 'markdown-engine-mode) kms) (format "~a: no Markdown layer" n))))
