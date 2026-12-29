#lang racket/base
;; What the approval says that a request allows (request-words) is what a part with that request alone can do, where that is more than its name says.
;; SECURITY.md, "What a part is allowed", says it too.
(require "isolated.rkt" rackunit racket/list racket/match
         (only-in "../../rally/rally/main.rkt" request-clipboard-text set-clipboard-text!)
         (only-in "../../rally/rally/test.rkt" window-run-frame!)
         "../../rackmac-kernel/main.rkt" "support.rkt" "../files.rkt" "../settings.rkt" "../window.rkt" "../workspace.rkt")
(start-shell!)
(define shell (open-shell!))

;; Its body gives a list of procedures, which run as the part.
(define (part id needs libraries . body)
  (load-approved! (apply part-folder id `((needs ,@needs)) `(require ,@libraries) '(provide start) (append (drop-right body 1) `((define (start grants) ,(last body)))))))
(define (frames) (for ([_ 4]) (turns) (window-run-frame! shell)))
(define (opened name text) (begin0 (open-file! (put! name text)) (frames)))
(define-syntax-rule (says? rx request) (check-regexp-match rx (request-words request)))

;; What is pasted, and by whom: pastes-test.rkt.
(test-case "a part's own controls replace what was copied"
  (says? #rx"take over the keyboard, get what you paste, and replace what you copied" '(view elements))
  (define p (part 'copier '((view elements)) '(rackmac/elements) '(list (lambda () (call-soon (lambda () (set-clipboard-text! "of the part")))))))
  (set-clipboard-text! "copied")
  ((first (part-started p)))
  (define now #f)
  (until "what was put there" (lambda () (request-clipboard-text (lambda (t) (set! now t))) (equal? now "of the part")))
  (end-part! p))

(test-case "who may run a command that pastes with formatting gets what was copied, through a document that its own command was used in"
  (define (check-gets command arguments needs view)
    (says? #rx"^Paste what you copied in any program into your document, at any time, and read it there$" `(call (command ,command)))
    (define p
      (part command `((call (command ,command)) ,@needs) '(rackmac/shell rackmac/documents rackmac/text)
            '(define context (box #f))
            '(define document (box #f))
            `(begin
               (register! 'command 'keep-it (make-command 'keep-it (lambda (ctx d) (set-box! context ctx) (set-box! document d) (void)) #:title "Keep" #:help "Keeps it."
                                                          #:arguments (list (make-argument 'document document-handle-type))))
               (list (lambda () (run-named-command ',command (unbox context) ,@arguments) (void))
                     (lambda () (rope->string (document-text (snapshot-value (call-service 'documents 'read (unbox document))))))))))
    (match-define (list paste! read) (part-started p))
    (check-equal? (run! view 'keep-it) 'done)
    (set-clipboard-text! "secret")
    (paste!)
    (until "the paste" (lambda () (frames) (regexp-match? #rx"secret" (read))))
    (end-part! p)
    (close-all!))
  (check-gets 'paste-as-markdown '('(text)) '((documents read)) (opened "one.md" "one\n"))
  (check-gets 'paste-formatted '() '() (opened "two.md" "two\n"))
  (check-gets 'paste-with-formatting '() '() (begin0 (new-file! 'docx) (frames))))

(test-case "who reads the documents reads the settings, and has a say in what a key types"
  (says? #rx"your settings, and change how documents look and what keys type" '(documents read))
  (set-setting! 'editor.font-size 17)
  (define p
    (part 'reader '((documents read)) '(rackmac/shell rackmac/documents rackmac/text rackmac/undo)
          '(begin
             (register! 'line-break 'any (lambda (_record place) (line-break '((0 0 "typed ")) (+ place 6) "Typed")))
             (list (lambda ()
                     (for/or ([n 20])
                       (with-handlers ([exn:fail? (lambda (_) #f)])
                         (regexp-match? #rx"font-size 17" (rope->string (document-text (snapshot-value (call-service 'documents 'read n))))))))))))
  (check-true ((first (part-started p))))
  (define view (opened "keys.txt" "one\n"))
  (type! view "\n")
  (check-equal? (text-in view) "typed one\n" "Enter")
  (close-all!)
  (end-part! p))

(test-case "who calls the settings changes them"
  (says? #rx"change your settings" '(call (service settings)))
  (define p (part 'setter '((call (service settings))) '(rackmac/shell) '(list (lambda () (call-service 'settings 'set 'editor.font-size 21 #f) (call-service 'settings 'lines)))))
  (check-equal? (second (assq 'editor.font-size ((first (part-started p))))) 21)
  (end-part! p))

;; An element that stands in a text, and types there.
(define (part-in-text id needs)
  (part id `((view elements) (documents read) ,@needs) '(rackmac/shell rackmac/elements rackmac/editor rackmac/in-text)
        '(define seen (box #f))
        '(define said (box #f))
        '(define-element spot #:properties look-properties #:intrinsic (lambda (el) (set-box! seen el) (size 20 10)) #:paint void #:role 'image)
        '(begin
           (register! 'text-decorations 'spot (lambda (_) (list (decoration-set (list (decoration-replace 0 3 (shown-as (inline-view (inputs spot-type #:key 'spot)) #f)))))))
           (list (lambda () (and (unbox seen) #t))
                 (lambda () (call-soon (lambda () (set-box! said (with-handlers ([exn:fail? exn-message]) (edit-round! (text-round-of (unbox seen)) '((0 0 "new "))))))))
                 (lambda () (unbox said))))))
(define (types-in name id needs)
  (define p (part-in-text id needs))
  (match-define (list shown? type! said) (part-started p))
  (define view (opened name "one two\n"))
  (until "the element" (lambda () (window-run-frame! shell) (shown?)))
  (type!)
  (until "an answer" said)
  (turns)
  (begin0 (list (said) (text-in view)) (end-part! p) (close-all!)))
(test-case "an element in a text changes it only for a part that may change documents"
  (match (types-in "read.txt" 'only-reads '())
    [(list said text) (check-regexp-match #rx"was not given \\(documents change\\)" said) (check-equal? text "one two\n")])
  (check-equal? (types-in "change.txt" 'changes-too '((documents change))) '(#t "new one two\n")))

(test-case "a part that was given nothing changes the document that its command was used in"
  (define p
    (part 'plain '() '(rackmac/shell rackmac/documents rackmac/text rackmac/undo)
          '(define kept (box #f))
          '(define (add! d) (let ([now (call-service 'documents 'read d)])
                              (call-service 'documents 'commit-one d (snapshot-version now) (text-change (snapshot-value now) '((0 0 "x"))) (hasheq))))
          '(begin
             (register! 'command 'keep-it (make-command 'keep-it (lambda (_context d) (set-box! kept d) (add! d) (void)) #:title "Keep" #:help "Keeps it."
                                                        #:arguments (list (make-argument 'document document-handle-type))))
             (list (lambda () (add! (unbox kept)))))))
  (define view (opened "plain.txt" "one\n"))
  (check-equal? (run! view 'keep-it) 'done)
  (check-equal? (text-in view) "xone\n")
  ((first (part-started p)))
  (turns)
  (check-equal? (text-in view) "xxone\n" "and later too")
  (end-part! p))
