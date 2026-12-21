#lang racket/base
;; A file changed, deleted or renamed behind an open document's back (#79, #80, #81, epic E3
;; "Never lose work"). This module decides what happened and what is safe to do; ui/change-banner.rkt
;; holds and draws the answer, which this module registers as a bar above the document
;; (window-bars.rkt) along with the tab label's "(deleted)"/"(renamed)" note (the window part, at the
;; end). GUI-free: the window shell runs 'window-activated when the window comes to the front.
;;
;; Each document with a file remembers the file's *stamp* -- modify time (nanoseconds), size
;; and identity (device + inode) -- from the moment it was opened, reloaded or saved. When the
;; window comes back to the front, or a tab is switched to, the stamp is compared with the file:
;;
;;   same stamp                      nothing to do
;;   different, document unmodified  reloaded at once, with a note in the status bar (Word does
;;                                   the same); the cursor stays where it was
;;   different, document modified    a banner offers Reload, Keep Mine and Compare; nothing is
;;                                   touched until the person chooses. Reload first writes the
;;                                   edits to the recovery store (recovery.rkt), so even that
;;                                   choice can be walked back.
;;   file gone, same inode beside it renamed: the banner offers Follow Rename
;;   file gone                       deleted or moved: the text stays, the tab is marked, and
;;                                   the document counts as modified so closing it asks first
;;
;; Our own saves and reloads restamp the document (hooks 'after-save, 'after-reload and
;; 'after-open-file), so they never look like an outside change.
(require racket/class racket/file racket/list racket/path
         "../../hook.rkt" "../../editor.rkt" "../../recovery.rkt"
         (only-in "../../command.rkt" run-command/safe call-outside-command)
         (only-in "../../window-bars.rkt" window-bar register-bar! main-bar set-bar-shown! register-tab-note!
                  refresh-tabs! focus-editor!)
         "ui/change-banner.rkt")
(provide (struct-out stamp) file-stamp buffer-stamp
         (struct-out pending)
         buffer-pending buffer-disk-note banner-message banner-actions
         check-buffer! check-all-buffers!
         reload-from-disk! keep-mine! follow-rename! forget-pending!
         enable-external-change-detection! main-change-banner)

;; mtime in nanoseconds (the seconds-only clock would miss two writes in one second), size, and
;; identity = file-or-directory-identity (the device and the file number, on Windows too).
(struct stamp (mtime size identity) #:transparent)

;; #f when `p` is not a file.
(define (file-stamp p)
  (with-handlers ([exn:fail:filesystem? (lambda (e) #f)])
    (and (file-exists? p)
         (let ([st (file-or-directory-stat p)])
           ;; the identity from file-or-directory-identity, not the stat's device and inode: on Windows the stat's
           ;; inode is 0 for every file, so any file in the folder looked like the renamed one (#629)
           (stamp (hash-ref st 'modify-time-nanoseconds) (hash-ref st 'size)
                  (file-or-directory-identity p))))))

;; What the person has been told and still has to answer. `kind`: 'changed, 'deleted or
;; 'renamed; `where`: the new path of a renamed file, else #f; `was-clean?`: we marked the
;; document modified ourselves (deleted/renamed) and it has not been edited since, so following
;; a rename may clear the mark again.
(struct pending (kind where was-clean?) #:transparent)

(define stamps (make-weak-hasheq))     ; document -> stamp of the file as we last read or wrote it
(define pendings (make-weak-hasheq))   ; document -> pending

(define (buffer-stamp b) (hash-ref stamps b #f))
(define (buffer-pending b) (hash-ref pendings b #f))
(define (note-disk-state! b)
  (define p (send b get-path))
  (hash-remove! pendings b)
  (hash-set! stamps b (and p (file-stamp p))))
(define (set-pending! b v)
  (if v (hash-set! pendings b v) (hash-remove! pendings b))
  (run-hook 'external-change-changed b))
(define (forget-pending! b) (when (buffer-pending b) (set-pending! b #f)))

;; A word for the tab (frame.rkt appends it), or #f.
(define (buffer-disk-note b)
  (define pd (buffer-pending b))
  (and pd (case (pending-kind pd) [(deleted) "deleted"] [(renamed) "renamed"] [else "changed"])))

;; ---- what the banner says and offers (#80) -------------------------------------------------

(define (banner-message b)
  (define pd (buffer-pending b))
  (define name (send b get-name))
  (and pd
       (case (pending-kind pd)
         [(changed) (format "~a was changed by another program. You have unsaved edits." name)]
         [(deleted) (format "~a was deleted or moved. Your text is still here." name)]
         [(renamed) (format "~a was renamed to ~a. Your text is still here."
                            name (path->string (file-name-from-path (pending-where pd))))])))

;; (label . action) in the order shown; the UI maps an action symbol to its function.
(define (banner-actions b)
  (define pd (buffer-pending b))
  (if pd
      (case (pending-kind pd)
        [(changed) '(("Reload" . reload) ("Keep Mine" . keep-mine) ("Compare…" . compare))]
        [(deleted) '(("Save" . save) ("Save As…" . save-as) ("Dismiss" . keep-mine))]
        [(renamed) '(("Follow Rename" . follow-rename) ("Save Here Again" . save) ("Dismiss" . keep-mine))])
      '()))

;; ---- checking (#79) -------------------------------------------------------------------------

;; Another file in the same folder with the identity the document's file had: a rename.
(define (find-renamed old p)
  (define-values (dir name d?) (split-path (path->complete-path p)))
  (and old (path? dir) (directory-exists? dir)
       (with-handlers ([exn:fail:filesystem? (lambda (e) #f)])
         (for/first ([q (in-list (directory-list dir #:build? #t))]
                     #:when (let ([s (file-stamp q)]) (and s (equal? (stamp-identity s) (stamp-identity old)))))
           q))))

(define (snapshot-quietly! b)
  (with-handlers ([exn:fail? (lambda (e) (report-error! 'recovery e))]) (snapshot-buffer! b)))

;; Compares the document with its file and acts as described at the top. Returns 'unchanged,
;; 'reloaded, 'changed, 'deleted, 'renamed, 'untracked (no file path) or 'cannot-open (the file is no
;; longer one Rackmac can show; the tab keeps its text).
(define (check-buffer! b)
  (define p (send b get-path))
  (define old (buffer-stamp b))
  (define cur (and p (file-stamp p)))
  (define pd (buffer-pending b))
  (cond
    [(or (not p) (messages-buffer? b)) 'untracked]
    [(not (hash-has-key? stamps b)) (note-disk-state! b) 'unchanged]   ; opened without our hook
    [(not cur)
     (cond
       [pd (pending-kind pd)]                                          ; already told
       [(not old) 'unchanged]                                          ; never existed (a new file)
       [else
        (define moved (find-renamed old p))
        (define clean? (not (send b is-modified?)))
        (snapshot-quietly! b)                                          ; the text survives a crash too
        (send b set-modified #t)                                       ; closing now asks first
        (set-pending! b (pending (if moved 'renamed 'deleted) moved clean?))
        (message "~a was ~a. Your text is still here." (send b get-name) (if moved "renamed" "deleted or moved"))
        (if moved 'renamed 'deleted)])]
    [(and old (equal? (stamp-mtime cur) (stamp-mtime old)) (equal? (stamp-size cur) (stamp-size old)))
     (when (and pd (not (eq? (pending-kind pd) 'changed))) (note-disk-state! b) (set-pending! b #f))
     (if pd (pending-kind pd) 'unchanged)]                             ; a file that came back as it was
    [(and pd (eq? (pending-kind pd) 'changed) (equal? (hash-ref seen b #f) cur)) 'changed]   ; told already
    [(or (not (send b is-modified?)) (and pd (pending-was-clean? pd)))
     (case (reload-from-disk! b)
       [(#t) (message "Reloaded ~a: it was changed by another program." (send b get-name)) 'reloaded]
       [(cannot-open) 'cannot-open]                                    ; said, and noted, once
       [else 'deleted])]
    [else
     (hash-set! seen b cur)
     (set-pending! b (pending 'changed #f #f))
     'changed]))

(define seen (make-weak-hasheq))   ; document -> the file stamp the 'changed banner was shown for

(define (check-all-buffers!)
  (for ([b (in-list (all-buffers))] #:when (send b is-shown?))
    (with-handlers ([exn:fail? (lambda (e) (report-error! 'external-change e))])
      (check-buffer! b))))

;; ---- the banner's answers (#80, #81) ----------------------------------------------------------

;; Reload: the file's text replaces the document's. Edits not yet saved go to the recovery store
;; first. Returns #t once reloaded, #f when the file is gone, and 'cannot-open when it is no longer a
;; file Rackmac can show (editor.rkt's reload-buffer! said so, and 'reload-refused noted its state).
(define (reload-from-disk! b)
  (when (send b is-modified?) (snapshot-quietly! b))
  (define r (reload-buffer! b))
  (when (eq? r #t) (note-disk-state! b) (run-hook 'external-change-changed b))
  r)

;; Keep Mine: the document stays as it is; the file's current stamp is accepted, so this change
;; is not announced again (a later one is). The next Save overwrites the file, which is the
;; choice just made.
(define (keep-mine! b)
  (define p (send b get-path))
  (hash-set! stamps b (and p (file-stamp p)))
  (set-pending! b #f))

;; Follow Rename: the document now belongs to the renamed file.
(define (follow-rename! b)
  (define pd (buffer-pending b))
  (when (and pd (eq? (pending-kind pd) 'renamed))
    (send b set-path! (pending-where pd))
    (send b set-name! (path->string (file-name-from-path (pending-where pd))))
    (hash-set! stamps b (file-stamp (pending-where pd)))
    (when (pending-was-clean? pd) (send b set-modified #f))
    (set-pending! b #f)))

;; ---- wiring -----------------------------------------------------------------------------------

(define (on-state-known b) (when (send b get-path) (note-disk-state! b) (run-hook 'external-change-changed b)))
(define (on-text-edited b)
  (define pd (buffer-pending b))
  (when (and pd (pending-was-clean? pd))
    (hash-set! pendings b (struct-copy pending pd [was-clean? #f]))))
(define (on-tab-switched b) (unless (placeholder-buffer? b) (check-buffer! b)))
(define (on-before-close b) (hash-remove! pendings b))

;; Launch point (fast-path rule 5): before the window.
(add-hook! 'launch-enable (lambda () (enable-external-change-detection!)))

(define (enable-external-change-detection!)
  (add-hooks-or-none! (list (list 'after-open-file on-state-known)
                            (list 'after-save on-state-known)
                            (list 'after-reload on-state-known)
                            (list 'reload-refused on-state-known)
                            (list 'text-changed on-text-edited)
                            (list 'window-activated check-all-buffers!)
                            (list 'current-buffer-changed on-tab-switched)
                            (list 'before-close-buffer on-before-close))))

;; ---- the window part: the banner and the tab label's note ------------------------------------
;; #80: the row above the document that says the current document's file changed, was deleted or
;; renamed. One per window, shown while the current tab has a question pending.

(define (main-change-banner) (main-bar 'file-change))

(define (refresh-change-banner!)
  (define banner (main-change-banner))
  (when banner
    (define b (current-buffer))
    (set-bar-shown! 'file-change (and (not (placeholder-buffer? b)) (change-banner-show-for! banner b)))
    (refresh-tabs!)))

;; What each button does; Compare and the two Save buttons are ordinary commands.
(define (change-banner-action! b act)
  (case act
    [(reload) (reload-from-disk! b)]
    [(keep-mine) (keep-mine! b)]
    [(follow-rename) (follow-rename! b)]
    [(compare) (run-command/safe 'compare-with-disk)]
    [(save) (run-command/safe 'save)]
    [(save-as) (run-command/safe 'save-as)])
  (refresh-change-banner!)
  (focus-editor!))

(register-bar! 'file-change
               (lambda ()
                 (define cb (make-change-banner #:message-of banner-message #:actions-of banner-actions
                                                #:on-action change-banner-action!))
                 (window-bar (change-banner-view cb) cb))
               #:where 'above #:refresh refresh-change-banner!)
(register-tab-note! buffer-disk-note)
(add-hook! 'external-change-changed
           (lambda (b) (call-outside-command (lambda () (refresh-change-banner!)))))

;; The hooks this module runs, in the table extensions read (hardening item 2: a feature's hooks are its own).
(require (only-in "../../hook-names.rkt" declare-hook!))
(declare-hook! 'external-change-changed '(buffer) "what Rackmac knows about a file changed on disk changed" #:public? #f)
