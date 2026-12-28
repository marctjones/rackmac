#lang rackmac/part
;; Import Word Document as a Note: a .docx, .odt, .rtf or .doc file as a new Markdown note (rackmac #613). rackmac-notes/from-word.rkt makes its words. The pictures go into a folder beside the
;; note, as those that are dropped into one do; charts and drawings are drawn as pictures. The document stays as it is.
(require racket/list racket/string rackmac/markdown rackmac/shell "exports.rkt")
(provide add-imports!)

(define (add-imports!)
  (register! 'command 'import-word
             (make-command 'import-word import #:title "&Import Word Document as a Note\u2026" #:repeatable? #f
                           #:help "Makes a Markdown note of a .docx, .odt, .rtf or .doc file, with its headings, lists, tables and pictures. Tracked changes are accepted. The document stays as it is."
                           #:arguments (list (make-argument 'document file-to-read-type #:prompt "Import Word Document"))))
  (register! 'command 'choose-imported-note
             (make-command 'choose-imported-note choose-note #:title "Choose Where an Imported Note Goes" #:help "Asks for the file of a note that is made of a Word document." #:repeatable? #f
                           #:arguments (list (make-argument 'document value-type))))
  (register! 'command 'write-imported-note
             (make-command 'write-imported-note write-note #:title "Write an Imported Note" #:help "Makes the note of a Word document, with its pictures beside it." #:repeatable? #f
                           #:arguments (list (make-argument 'document value-type) (make-argument 'file file-to-write-type) (make-argument 'folder folder-to-write-type))))
  (register! 'menu-item 'import-word (menu-item 'import-word 'file 10 40)))

(define endings #px"(?i:[.](?:docx|docm|dotx|odt|ott|rtf|doc))$")
(define (import ctx file)
  (define name (file-called file))
  (unless (regexp-match? endings name) (error "Choose a .docx, .odt, .rtf or .doc file."))
  (void (start-work
    (lambda ()
      (define d (with-handlers ([exn:fail? (lambda (e) (log-warning (exn-message e)) "The file could not be read.")]) (document-in-bytes (file-read file))))
      (if (string? d)
          (tell-person! (format "\u201C~a\u201D was not imported. ~a" name d))
          (ask-for-command 'choose-imported-note ctx (list d name)))))))
;; its: the document's bytes and what its file is called.
(define (choose-note ctx its)
  (run-named-command 'choose-new-file ctx (string-append (regexp-replace endings (second its) "") ".md") "Save the Note" "note" 'write-imported-note its #t))

(define (write-note ctx its file folder)
  (define-values (d from) (apply values its))
  (void (start-work
    (lambda ()
      (define made (document->note d file))
      (if (string? made)
          (tell-person! (string-append "The note was not made. " made))
          (with-handlers ([exn:fail? (lambda (e) (tell-person! (format "The note was not written. ~a" (exn-message e))))])
            (define-values (text pictures lost) (apply values made))
            (when (pair? pictures) (folder-make! folder))
            (for ([p (in-list pictures)]) (file-write! (folder-file folder (car p)) (cdr p)))
            (file-write! file (string->bytes/utf-8 text))
            (ask-for-command 'open-new-file ctx file)
            (tell-person! #:level 'info (format "\u201C~a\u201D is made of \u201C~a\u201D~a." (file-called file) from (if (null? lost) "" (string-append ", without " (listed lost)))))))))))
(define (listed things)
  (if (null? (rest things)) (first things) (string-append (string-join (drop-right things 1) ", ") " and " (last things))))
