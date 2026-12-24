#lang rackmac/part
;; Saved mail (docs/MAIL.md): a message in an .eml file or Outlook's .msg, to read. It is a text, so Find, Copy and links work in it as in any other. An attachment opens
;; here when Rackmac has a way to show it, and is saved otherwise: nothing in a message is handed to another program.
(require racket/list rackmac/documents rackmac/mail rackmac/shell rackmac/text)
(provide start)

(define here (in-kind 'mail))
(define (start _grants)
  (register! 'document-kind 'mail
             (make-text-kind 'mail #:files '("*.eml" "*.msg") #:read-only? #t #:doc "A saved message: who, when, its text and what is attached."
                             #:empty empty-mail-document #:decode read-mail-document
                             ;; it cannot be changed, so what it came from is what it is
                             #:encode (lambda (document _file) (mail-document-file document))))
  (register! 'text-links 'mail link-in #:scope here)
  (register! 'menu 'mail (menu-title "&Message" 28) #:scope here)
  (define which (make-argument 'attachment attachment-type #:prompt "Attachment" #:default at-caret))
  (define folder (make-argument 'folder folder-to-write-type #:prompt "Save in"))
  (add-command! 'open-attachment "&Open Attachment\u2026" "Shows an attachment in a tab of its own." 'mail 10 open! #:arguments (list which) #:applies any?)
  (add-command! 'save-attachment "&Save Attachment\u2026" "Saves an attachment in a folder." 'mail 20 save! #:arguments (list which folder) #:applies any?)
  (add-command! 'save-attachments "Save &All Attachments\u2026" "Saves every attachment in a folder." 'mail 30 save-all! #:arguments (list folder) #:applies any?)
  (add-command! 'open-this-attachment "Open &Attachment" "Shows the attachment at the caret in a tab of its own." 'context 10 open-this!
                #:arguments (list (make-argument 'position number-type #:optional? #t)) #:applies at-caret)
  (add-command! 'save-this-attachment "&Save Attachment\u2026" "Saves the attachment at the caret in a folder." 'context 20 save-this! #:arguments (list folder) #:applies at-caret))

(define (add-command! name title help menu order run #:arguments arguments #:applies applies)
  (register! 'command name (make-command name run #:title title #:help help #:arguments arguments #:applies applies #:repeatable? #f) #:scope here)
  (register! 'menu-item name (menu-item name menu 6 order) #:scope here))

(define (any? ctx) (pair? (attachments-in (context-value ctx))))
(define (at-caret ctx) (let ([s (context-selection ctx)]) (and s (attachment-at (context-value ctx) (first s)))))

;; A link to the web or to mail, or the name of an attachment. No other kind of link is one here, whatever the text says.
(define (link-in record place)
  (define document (document-record-value record))
  (define a (attachment-at document place))
  (define range (and a (attachment-range document a)))
  (if (and range (< place (cdr range)))
      (command-link (car range) (cdr range) (attachment-name a) (attachment-name a) 'open-this-attachment (list place))
      (for/first ([p (in-list (property-set-in (document-properties document) place (add1 place)))] #:when (and (eq? (third p) 'link) (regexp-match? #px"^(?i:https?://|mailto:)" (fourth p))))
        (document-link (first p) (second p) (fourth p) (rope-ref-string (document-text document) (first p) (second p))))))

(define (open! ctx a) (run-named-command 'open-copy ctx (attachment-name a) (attachment-content (context-value ctx) a)))
(define (open-this! ctx position) (open! ctx (this ctx position)))
(define (this ctx position)
  (or (if position (attachment-at (context-value ctx) position) (at-caret ctx)) (error "There is no attachment here.")))

(define (save! ctx a folder) (save-in! ctx folder (list a)))
(define (save-this! ctx folder) (save-in! ctx folder (list (this ctx #f))))
(define (save-all! ctx folder) (save-in! ctx folder (attachments-in (context-value ctx))))
;; Never over a file that is there: under the next name that is free.
(define (save-in! ctx folder attachments)
  (for/fold ([taken (map (lambda (e) (string-foldcase (car e))) (folder-list folder))]) ([a (in-list attachments)])
    (define-values (name file)
      (let next ([n 1])
        (define name (name-for-copy (attachment-name a) n))
        (define file (folder-file folder name 'read-write))
        ;; the disk is asked too: to it two names can be one that are not the same text
        (if (or (member (string-foldcase name) taken) (file-facts file)) (next (add1 n)) (values name file))))
    (file-write! file (attachment-content (context-value ctx) a))
    (cons (string-foldcase name) taken))
  (void))
