#lang racket/base
;; The structure field on engine tabs (rackmac/text-engine/structure-install.rkt; TEXT-ENGINE-DESIGN
;; §4.5, S2, #555), in the real, hidden main window: a plain-text file opened in the engine carries
;; paragraphs (its Language, text-mode, plain text's, registers no provider); a provider
;; registered for the Language is installed when the file opens, is reloaded or is restored from a backup,
;; or when new-buffer! makes the tab, with no undo step and without marking the tab modified; typing
;; keeps the structure current.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class racket/file racket/gui/base
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt"
         "../rackmac/settings.rkt" "../rackmac/hook.rkt"
         "../rackmac/lang-plain-text.rkt"
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/structure.rkt"
         "../rackmac/text-engine/structure-install.rkt"
         "../rackmac-text/main.rkt")

(define f (make-main-frame))                ; hidden: show is never called
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define dir (make-temporary-file "structure-tab-~a" 'directory))
(define (write-file! name content)
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (write-string content o)) #:exists 'truncate)
  p)
(define (open! p) (let ([b (open-file! p)]) (set-current-buffer! b) (pump) b))

(define (structure-of b) (state-structure (send (engine-document-of b) get-state)))
(define (spans b)
  (define st (structure-of b))
  (for/list ([n (structure-node-children st (structure-root st))]) (structure-node-range st n)))

(test-case "an engine tab carries paragraphs, kept current as it is edited"
  (define b (open! (write-file! "a.txt" "one\n\ntwo\n")))
  (check-not-false (engine-document-of b))
  (check-eq? (send b get-mode) text-mode-name)
  (check-eq? (structure-provider (structure-of b)) paragraph-structure-provider)
  (check-equal? (spans b) '((0 . 3) (5 . 8)))
  (send (engine-document-of b) text-replace! 3 3 "\nmore")
  (check-equal? (spans b) '((0 . 8) (10 . 13)))
  (kill-buffer! b))

(test-case "a provider registered for the Language is installed on open and reload, with no undo step"
  (define custom
    (make-structure-provider 'custom
                             #:parse (lambda (m t) (text-length t))
                             #:update (lambda (m old ot nt cs) (values (text-length nt) (structure-report '() #f #f)))
                             #:root values #:kind (lambda (n) 'document)
                             #:range (lambda (n) (cons 0 n)) #:children (lambda (n) '())))
  (register-structure-provider! text-mode-name custom)
  (define p (write-file! "b.txt" "hello\n"))
  (define b (open! p))
  (define d (engine-document-of b))
  (check-eq? (structure-provider (structure-of b)) custom)
  (check-equal? (structure-tree (structure-of b)) 6)
  (check-false (send b is-modified?))
  (check-false (undo-transaction (send d get-state)))        ; the switch is no undo step
  (send d text-replace! 0 0 "ab")
  (check-equal? (structure-tree (structure-of b)) 8)
  ;; installing again changes nothing
  (check-false (install-structure-provider! b))
  ;; a reload makes a new state (paragraphs), and the hook installs the Language's provider again
  (call-with-output-file p (lambda (o) (write-string "reloaded text\n" o)) #:exists 'truncate)
  (send b set-modified #f)
  (check-not-false (reload-buffer! b))
  (pump)
  (define d2 (engine-document-of b))
  (check-eq? (structure-provider (state-structure (send d2 get-state))) custom)
  (check-equal? (structure-tree (state-structure (send d2 get-state))) 14)
  ;; a backup restored as recovery.rkt restores it: through the codec, then marked modified
  (send b restore-backup! #"from a backup\n")
  (send b set-modified #t)
  (define d3 (engine-document-of b))
  (check-not-eq? d3 d2)
  (check-eq? (structure-provider (state-structure (send d3 get-state))) custom)
  (check-equal? (structure-tree (state-structure (send d3 get-state))) 14)
  (send b set-modified #f)
  (kill-buffer! b)
  ;; leave the Language as it was
  (register-structure-provider! text-mode-name paragraph-structure-provider))

;; A tab the app makes (new-buffer!: a review note, a restored backup, an extension's tab) sets its
;; Language before the engine attaches its document, so 'mode-changed finds no document yet; the
;; attach itself must install the provider, or a generated Markdown tab shows unstyled until edited.
(test-case "a tab new-buffer! makes is on its Language's provider from the start"
  (define custom
    (make-structure-provider 'custom
                             #:parse (lambda (m t) (text-length t))
                             #:update (lambda (m old ot nt cs) (values (text-length nt) (structure-report '() #f #f)))
                             #:root values #:kind (lambda (n) 'document)
                             #:range (lambda (n) (cons 0 n)) #:children (lambda (n) '())))
  (register-structure-provider! text-mode-name custom)
  (define b (new-buffer! "generated" #:text "hello\n"))
  (define d (engine-document-of b))
  (check-eq? (send b get-mode) text-mode-name)
  (check-eq? (structure-provider (structure-of b)) custom)
  (check-equal? (structure-tree (structure-of b)) 6)
  (check-false (send b is-modified?))
  (check-false (undo-transaction (send d get-state)))        ; the switch is no undo step
  (kill-buffer! b)
  (register-structure-provider! text-mode-name paragraph-structure-provider))

(test-case "a Markdown tab new-buffer! makes is styled from the start (the case seen)"
  (define m (new-buffer! "generated.md" #:mode 'markdown-mode #:text "# Title\n\nBody\n"))
  (check-not-false (engine-document-of m))
  (check-not-eq? (structure-provider-for (send m get-mode)) paragraph-structure-provider)
  (check-eq? (structure-provider (structure-of m)) (structure-provider-for (send m get-mode)))
  (check-false (send m is-modified?))
  (kill-buffer! m))
