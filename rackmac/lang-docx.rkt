#lang racket/base
;; Word documents (.docx) as a Language (docs/RICH-DOCUMENTS-DESIGN.md §8, rd-open), on Track 0's
;; codec (DESIGN.md §1, Shared foundations item 2). `#:sniff` claims a zip whose first entries are
;; a Word document's, before anything decodes the file, so it is never locked as binary; `#:files`
;; claims a .docx whose head says otherwise. The codec's load half reads the bytes into the
;; rackmac-docx model and attaches a docx-document% to the tab, which then shows the native view
;; (frame.rkt, document-view.rkt); its save half writes the model back, byte for byte where nothing
;; changed. Typing in the view waits for rd-view-edit (#448): until then a .docx is not read-only (the
;; owner's decision on #526) but its document refuses typing, with the reason, so Accept, Reject, Undo and
;; Save work. It is read-only only for a reason that stops Save too: Word has the file open, or it could
;; not be read.
;;
;; The tab's own text% holds nothing (G5: no mirror of the document's text); the document claims the
;; `own-text` capability, so what reads a buffer's words (word count, the Library's index) goes through
;; buffer-caret.rkt's buffer-text to the model. The tab stays locked: nothing is typed into it.
(require racket/class racket/file racket/list racket/path racket/string "mode.rkt" "document-view.rkt" "docx-document.rkt" "docx-view.rkt"
         "docx-comments.rkt"                ; the Comments panel's provider for this Language
         "docx-review.rkt"                  ; Track Changes: the toolbar group, Edit ▸ Track Changes
         "docx-format.rkt"                  ; Bold, Italic, Underline, alignment, lists, styles, links (#449)
         "hook.rkt" "headings.rkt"
         (only-in "docx-lib.rkt" open-docx [document-text docx-text])
         (only-in "text-engine/structure.rkt" structure-heading-level structure-heading-from structure-heading-to
                  structure-heading-text))
(provide docx-sniff docx-typing-refusal docx-document-of docx-search-text
         docx-editing-enabled docx-owner-file-reason docx-save-refusal)

;; Short: the banner's message% is as wide as its text, and a wider one widens the window.
(define docx-typing-refusal "Typing is not available yet. Accept or reject changes, then Save.")

;; On since rd-view-edit (#448). Off, every .docx opens refusing typing, with that reason (tests turn it off).
;; A Word owner file makes the tab read-only with its own reason, which stays once editing is on.
(define docx-editing-enabled (make-parameter #t))

;; ---- Word's owner file --------------------------------------------------------------------------

;; Word keeps a hidden "~$…" file beside a document it has open: the name with its first characters
;; replaced by "~$" (Report.docx has ~$port.docx), holding the user's name. -> the reason, or #f.
(define (docx-owner-file-reason path)
  (define-values (dir name must-be-dir?) (split-path path))
  (define file (path->string name))
  (define candidates
    (for/list ([k (in-list '(0 1 2))] #:when (< k (string-length file)))
      (string-downcase (string-append "~$" (substring file k)))))
  (define owner
    (and (path? dir) (directory-exists? dir)
         (for/first ([f (in-list (directory-list dir))]
                     #:when (member (string-downcase (path->string f)) candidates))
           (build-path dir f))))
  (and owner
       (let ([who (owner-file-user owner)])
         (format "Read-only: Word has this document open~a. Close it in Word to edit, or use Save As to keep your own copy."
                 (if who (format " (~a)" who) "")))))

;; The user's name in an owner file: a length byte, then that many characters.
(define (owner-file-user owner)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (define bs (call-with-input-file owner (lambda (in) (read-bytes 56 in))))
    (and (bytes? bs) (> (bytes-length bs) 1)
         (let ([n (bytes-ref bs 0)])
           (and (<= 1 n 54) (<= (+ 1 n) (bytes-length bs))
                (let ([s (string-trim (bytes->string/latin-1 (subbytes bs 1 (+ 1 n))))])
                  (and (not (string=? s "")) s)))))))

;; ---- the file as it was read --------------------------------------------------------------------

;; What identifies the file on disk: its modify time (nanoseconds) and size; #f when there is no file.
(define (file-stamp p)
  (with-handlers ([exn:fail:filesystem? (lambda (e) #f)])
    (and (file-exists? p)
         (let ([st (file-or-directory-stat p)])
           (list (hash-ref st 'modify-time-nanoseconds) (hash-ref st 'size))))))

;; Why Save must not write document `d`'s file, or #f: read-only (with the reason), Word has opened
;; the file since, or the file changed on disk since it was read. Each is a refusal commands.rkt turns
;; into an offer to Save a Copy.
(define (docx-save-refusal d)
  (define b (send d get-tab))
  (define p (send b get-path))
  (cond
    [(send b read-only-reason) => values]
    [(not p) #f]
    [(docx-owner-file-reason p) => values]
    [else
     (define read (send b local-ref 'docx-disk-stamp #f))
     (define now (file-stamp p))
     (and read now (not (equal? read now))
          "the file has changed on disk since Rackmac opened it (someone else may have saved it), so saving would overwrite their changes.")]))
(docx-save-check docx-save-refusal)

;; A zip (PK\3\4) with a word/ entry among the names in its first bytes.
(define (docx-sniff head)
  (and (>= (bytes-length head) 4)
       (equal? (subbytes head 0 4) #"PK\3\4")
       (regexp-match? #rx#"word/" head)))

(define (docx-load! b bs)
  (send b local-set! 'docx-bytes bs)          ; what Save writes back if the file cannot be read
  (detach-document! b)
  (define path (send b get-path))
  ;; The file as it is now: a reload, and a restore from a backup (which only trusts a file that has not
  ;; changed since the backup), both stand on it.
  (send b local-set! 'docx-disk-stamp (and path (file-stamp path)))
  (define owner-reason (and path (docx-owner-file-reason path)))
  (with-handlers ([exn:fail? (lambda (e)
                               (send b set-read-only!
                                     (format "This Word document could not be read: ~a" (exn-message e))))])
    (define d (new docx-document% [tab b] [model (open-docx bs)]))
    (send b call-with-write-access (lambda () (send b erase)))   ; a reload: nothing of the old text stays
    (attach-document! b d)
    (send d set-typing-refusal! (and (not (docx-editing-enabled)) docx-typing-refusal))
    (send b set-read-only! owner-reason)
    (send b lock #t)))                  ; the tab's own text% is empty: never typed into, read-only or not

;; What a search index should hold for a .docx: its text with every tracked change accepted, so a
;; search finds what the document says and not what was deleted; #f when it cannot be read.
(define (docx-search-text bs)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (docx-text (open-docx bs) #:view 'accepted)))

(define (docx-save b)
  (define d (docx-document-of b))
  (if d (send d file-bytes) (send b local-ref 'docx-bytes #"")))

;; After a save: the file on disk is now what Rackmac wrote, so the document is saved and the next Save
;; compares against it (a Save a Copy moved the tab to the copy: that file is the one to watch).
(add-hook! 'after-save
           (lambda (b)
             (define d (docx-document-of b))
             (when d
               (send d note-saved!)
               (define p (send b get-path))
               (send b local-set! 'docx-disk-stamp (and p (file-stamp p)))
               ;; Save a Copy of a document that was read-only because Word had the original open: the copy
               ;; is nobody else's, so the tab is editable again (any other reason stays).
               (define why (send b read-only-reason))
               (when (and why p (regexp-match? #rx"^Read-only: Word has this document open" why)
                          (not (docx-owner-file-reason p)))
                 (send b set-read-only! #f)
                 (send b lock #t)             ; the tab's text% is empty: never typed into
                 (send d refresh-typing!)))))
;; A tab marked modified from outside (a restore from a backup, recovery.rkt) makes its document say so too.
(add-hook! 'buffer-modified-changed
           (lambda (b)
             (define d (docx-document-of b))
             (when (and d (send b is-modified?)) (send d mark-modified-by-tab!))))

;; The Outline (headings are a Language capability, headings.rkt): the paragraphs whose style gives them
;; an outline level, as Word's Navigation pane lists them (Heading 1 is level 0 there, 1 here; a Title
;; has none). Asked again after accept or reject re-projects the document ('docx-reprojected).
(define (docx-headings b)
  (define d (docx-document-of b))
  (if (not d)
      '()
      (for/list ([h (in-list (send d document-outline))])   ; the document's own outline (#560)
        (doc-heading (structure-heading-level h) (structure-heading-from h) (structure-heading-to h)
                     (structure-heading-text h)))))
(register-headings-provider! 'docx-mode docx-headings #:refresh-on 'docx-reprojected)

(when docx-view-available?
  (docx-view-maker (lambda (doc parent) (new docx-view% [parent parent] [document doc]))))

(define-mode docx-mode
  #:label "Word Document"
  #:parent 'text-mode
  #:files '("*.docx")
  #:sniff docx-sniff
  #:keymap docx-keymap
  #:locals `((inline-format . ,docx-inline-format))
  #:codec (codec docx-load! docx-save)
  #:doc "A Word document (.docx), shown with its formatting, numbering, tracked changes and comments. Typing and formatting (bold, italic, underline, alignment, indents, lists, styles, links) edit it; Save never overwrites a file that changed on disk or that Word has open.")
