#lang racket/base
;; rd-save (docs/RICH-DOCUMENTS-DESIGN.md §0, §8): a Word document is saved only by an explicit Save,
;; through the codec's save half, and never over a co-author's work. Headless: real files in a temporary
;; folder, the real buffer, codec, recovery store and Save command, with the dialogs answered by
;; parameters. A test for each refusal (read-only, Word's owner file at opening and since, the file
;; changed on disk), for Save a Copy, for autosave and for recovery through the codec.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string racket/path
         "../rackmac/editor.rkt" "../rackmac/ext/base/commands.rkt" "../rackmac/recovery.rkt" "../rackmac/mode.rkt"
         "../rackmac/ext/word/lang-docx.rkt" "../rackmac/ext/word/docx-document.rkt" "../rackmac/hook.rkt"
         (only-in "../rackmac/ext/word/docx-lib.rkt" open-docx docx-body docx-comments [insert-text core:insert-text] [add-comment core:add-comment] [document-text docx-text])
         "../rackmac-docx/tests/build.rkt")

(define dir (make-temporary-file "rackmac-docxsave~a" 'directory))
(define home (build-path dir "home"))
(define docs (build-path dir "docs"))
(make-directory home)
(make-directory docs)
(void (putenv "RACKMAC_HOME" (path->string home)))

(define (para id text) (format "<w:p w14:paraId=\"~a\"><w:r><w:t xml:space=\"preserve\">~a</w:t></w:r></w:p>" id text))
(define (write-docx name . texts)
  (define p (build-path docs name))
  (call-with-output-file p #:exists 'truncate
    (lambda (o) (write-bytes (docx-bytes (string-append* (for/list ([t texts] [i (in-naturals 1)]) (para (format "0000000~a" i) t)))) o)))
  p)
(define (open-it p) (open-file! p))
(define (doc-of b) (docx-document-of b))
(define (edit! b text)
  (define d (doc-of b))
  (define-values (st c) (core:insert-text (send d get-edit-state) '("00000001" . 0) text))
  (send d set-edit-state! st))
(define (stamp p) (let ([s (file-or-directory-stat p)]) (list (hash-ref s 'modify-time-nanoseconds) (hash-ref s 'size))))
(define (text-in-file p) (docx-text (open-docx (file->bytes p))))

;; What the dialogs were asked, and what they answer.
(define asked '())
(define answer 'cancel)
(define copy-to #f)
(define-syntax-rule (with-dialogs a to body ...)
  (parameterize ([confirm-save-a-copy (lambda (b reason) (set! asked (cons reason asked)) a)]
                 [choose-save-path (lambda (b d) to)])
    body ...))

;; ---- the read-only refusal --------------------------------------------------------------------

(test-case "with editing off a Word document refuses only typing (#526): Save writes what the core changed"
  (define p (write-docx "review.docx" "Original text."))
  (define b (parameterize ([docx-editing-enabled #f]) (open-it p)))
  (check-false (send b read-only-reason) "not read-only: accepting changes and Save work")
  (check-equal? (send (doc-of b) typing-refusal) docx-typing-refusal)
  (check-false (send (doc-of b) can-do-edit-operation? 'paste) "typing commands stay off")
  (check-true (send (doc-of b) can-do-edit-operation? 'copy))
  (check-false (docx-save-refusal (doc-of b)))
  (edit! b "Added. ")
  (check-true (save-buffer! b))
  (check-equal? (text-in-file p) "Added. Original text.\n")
  (kill-buffer! b))

(test-case "a read-only Word document: Save refuses with the reason, the file is untouched, Save a Copy is offered"
  (define p (write-docx "readonly.docx" "Original text."))
  (define b (open-it p))
  (define why "Read-only: for this test.")
  (send b set-read-only! why)
  (check-equal? (docx-save-refusal (doc-of b)) why)
  (check-false (send b is-modified?) "nothing to save, so the Save command is off")
  (edit! b "Added. ")                     ; programmatically: no view can edit yet
  (check-true (send b is-modified?))
  (define before (file->bytes p))
  (define s0 (stamp p))
  (set! asked '())
  (check-false (with-dialogs 'cancel #f (save-buffer! b)) "refused: Save returns #f")
  (check-equal? asked (list why) "the person is told why, and offered Save a Copy")
  (check-equal? (file->bytes p) before)
  (check-equal? (stamp p) s0)
  (check-true (send b is-modified?) "the changes are still unsaved"))

;; ---- Word's owner file ------------------------------------------------------------------------

(define (write-owner-file doc-name who)
  (define owner (build-path docs (string-append "~$" (substring doc-name 2))))
  (call-with-output-file owner #:exists 'truncate
    (lambda (o) (write-bytes (bytes-append (bytes (string-length who)) (string->bytes/latin-1 who) (make-bytes 8 0)) o)))
  owner)

(test-case "a .docx with Word's owner file beside it opens read-only, saying who has it; editing being on does not change that"
  (define p (write-docx "Contract.docx" "Terms."))
  (define owner (write-owner-file "Contract.docx" "Pat Lee"))
  (check-equal? (path->string (file-name-from-path owner)) "~$ntract.docx")
  (parameterize ([docx-editing-enabled #t])
    (define b (open-it p))
    (check-regexp-match #rx"^Read-only: Word has this document open [(]Pat Lee[)]" (send b read-only-reason))
    (check-equal? (docx-save-refusal (doc-of b)) (send b read-only-reason))
    (check-eq? (send b get-mode) 'docx-mode))
  (with-dialogs 'cancel #f
    (define b (find-buffer-by-path (simplify-path p)))
    (edit! b "x")
    (define before (file->bytes p))
    (check-false (save-buffer! b))
    (check-equal? (file->bytes p) before "Save wrote nothing")))

(test-case "owner files of other documents do not count; without one, an editable document has no read-only reason"
  (define p (write-docx "Subcontract.docx" "Other."))
  (check-false (docx-owner-file-reason p) "~$ntract.docx belongs to Contract.docx, not to Subcontract.docx")
  (parameterize ([docx-editing-enabled #t])
    (define b (open-it p))
    (check-false (send b read-only-reason))
    (check-false (docx-save-refusal (doc-of b)))))

(test-case "Word opening the file after Rackmac did refuses Save too, and Save works again once Word closes it"
  (define p (write-docx "late.docx" "Late."))
  (parameterize ([docx-editing-enabled #t])
    (define b (open-it p))
    (edit! b "Edit. ")
    (define owner (write-owner-file "late.docx" "Sam Wu"))
    (check-regexp-match #rx"Sam Wu" (docx-save-refusal (doc-of b)))
    (define before (file->bytes p))
    (check-false (with-dialogs 'cancel #f (save-buffer! b)))
    (check-equal? (file->bytes p) before)
    (delete-file owner)
    (check-true (with-dialogs 'cancel #f (save-buffer! b)))
    (check-equal? (text-in-file p) "Edit. Late.\n")))

;; ---- the file changed on disk -----------------------------------------------------------------

(test-case "Save refuses when the file changed on disk since it was read; Save a Copy writes the copy and leaves the other file alone"
  (define p (write-docx "shared.docx" "Mine."))
  (define copy (build-path docs "shared copy.docx"))
  (parameterize ([docx-editing-enabled #t])
    (define b (open-it p))
    (check-false (docx-save-refusal (doc-of b)) "unchanged on disk: no refusal")
    (edit! b "My edit. ")
    ;; a co-author saves
    (call-with-output-file p #:exists 'truncate
      (lambda (o) (write-bytes (docx-bytes (para "00000001" "Their longer version of the text.")) o)))
    (define theirs (file->bytes p))
    (define s0 (stamp p))
    (check-regexp-match #rx"changed on disk" (docx-save-refusal (doc-of b)))
    (set! asked '())
    (check-false (with-dialogs 'cancel #f (save-buffer! b)) "Cancel: nothing is written")
    (check-equal? (length asked) 1)
    (check-equal? (file->bytes p) theirs)
    (check-equal? (stamp p) s0)
    (check-true (send b is-modified?))
    ;; Save a Copy
    (check-true (with-dialogs 'copy copy (save-buffer! b)) "the copy is saved")
    (check-equal? (file->bytes p) theirs "their file is exactly as they left it")
    (check-equal? (text-in-file copy) "My edit. Mine.\n")
    (check-equal? (send b get-path) (simplify-path copy) "the tab continues on the copy")
    (check-false (send b is-modified?))
    (check-false (docx-save-refusal (doc-of b)) "the copy is now the file to watch")
    ;; and Save on the copy works without a prompt
    (edit! b "More. ")
    (set! asked '())
    (check-true (with-dialogs 'cancel #f (save-buffer! b)))
    (check-equal? asked '() "no question asked")
    (check-equal? (text-in-file copy) "More. My edit. Mine.\n")))

(test-case "Save writes the model through the codec: reopened, it is the model; every other part is byte-identical"
  (define p (write-docx "plain.docx" "First." "Second."))
  (define original (file->bytes p))
  (parameterize ([docx-editing-enabled #t])
    (define b (open-it p))
    (define d (doc-of b))
    (define-values (st c) (core:add-comment (send d get-edit-state) '(("00000002" . 0) . ("00000002" . 6)) "Check." #:author "Pat Lee"))
    (send d set-edit-state! st)
    (edit! b "Hello. ")
    (check-true (with-dialogs 'cancel #f (save-buffer! b)))
    (define again (open-docx (file->bytes p)))
    (check-equal? (docx-body again) (docx-body (send d get-model)))
    (check-equal? (map (lambda (c) (vector-ref (struct->vector c) 2)) (docx-comments again)) '("Pat Lee"))
    (check-equal? (text-in-file p) "Hello. First.\nSecond.\n")
    (check-false (equal? (file->bytes p) original))
    (check-false (send b is-modified?))
    (check-false (send d is-modified?))
    (check-equal? (send d edit-version) 2)))

;; ---- autosave and recovery --------------------------------------------------------------------

(test-case "autosave writes a snapshot of the codec's bytes in the recovery folder, never the document or its folder; restoring reloads an equal model"
  (define p (write-docx "recover.docx" "Recoverable."))
  (parameterize ([docx-editing-enabled #t])
    (define b (open-it p))
    (edit! b "Unsaved. ")
    (define before (file->bytes p))
    (define files-before (directory-list docs))
    (autosave-buffer! b)
    (define s (for/first ([s (in-list (list-snapshots))] #:when (equal? (snapshot-path s) (path->string (simplify-path p)))) s))
    (check-not-false s "a snapshot exists")
    (check-true (bytes? (snapshot-text s)) "it holds the bytes, not text")
    (check-equal? (snapshot-text s) (send b file-bytes) "exactly the bytes the save half makes")
    (check-true (string-prefix? (path->string (recovery-dir)) (path->string home)) "in the config folder")
    (check-equal? (file->bytes p) before "the original is untouched")
    (check-equal? (directory-list docs) files-before "nothing new beside the document")
    ;; restore through the load half
    (define b2 (new-buffer! "restored" #:mode 'docx-mode))
    (send b2 restore-backup! (snapshot-text s))
    (check-equal? (docx-body (send (doc-of b2) get-model)) (docx-body (send (doc-of b) get-model)))
    (check-equal? (docx-text (send (doc-of b2) get-model)) "Unsaved. Recoverable.\n")
    (delete-snapshot! (snapshot-id s))))

;; K2 review, finding 1: the document alone keeps the modified flag, so a restored .docx must say it is
;; modified, or it closes without asking and the restored words are lost.
(test-case "a .docx restored from a backup is modified, and the tab hears so"
  (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s)))
  (define p (write-docx "restored.docx" "On disk."))
  (parameterize ([docx-editing-enabled #t])
    (define b (open-it p))
    (edit! b "Unsaved. ")
    (autosave-buffer! b)
    (kill-buffer! b)                                     ; as after a crash
    (define heard '())
    (define (listen t) (set! heard (cons t heard)))
    (add-hook! 'buffer-modified-changed listen)
    (parameterize ([recovery-decide! (lambda (snaps) (for/list ([s snaps]) (cons (snapshot-id s) 'restore)))])
      (recover-on-launch!))
    (remove-hook! 'buffer-modified-changed listen)
    (define r (find-buffer-by-path p))
    (check-not-false r)
    (check-equal? (docx-text (send (doc-of r) get-model)) "Unsaved. On disk.\n")
    (check-true (send r is-modified?) "restored words are unsaved")
    (check-not-false (memq r heard) "'buffer-modified-changed fired for the restored tab")
    (send r set-modified #f)
    (check-false (send r is-modified?) "Save's clearing still clears it")
    (kill-buffer! r)
    (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s)))))

(test-case "a plain buffer is unaffected: no refusal, Save writes its text"
  (define b (new-buffer! "note" #:text "plain"))   ; an engine tab (G2)
  (define p (build-path docs "note.txt"))
  (send b set-path! p)
  (check-true (with-dialogs 'cancel #f (save-buffer! b)))
  (check-equal? (file->string p) "plain"))
