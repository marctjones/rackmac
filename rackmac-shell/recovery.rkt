#lang racket/base
;; The copies of unsaved work (rackmac #869). Rally's documents make them and ask about them at the next start; this says how long
;; one that nobody recovered stays, deletes them all when asked to, and tells the person when no copy can be made: since the disk takes none, or since the kind of document cannot have what was changed.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" action ask-choice computed element? signal-map signal-peek signal-ref
                  window?)
         (only-in "../rally/rally/documents.rkt" document-not-kept document-save! document-set-ids document-set-ref document-title document-unsaved recoveries recovery-discard! recovery-time)
         (only-in "../rally/rally-kit/info-bar.rkt" info-bar)
         (only-in "../rally/rally/platform/recovery.rkt" slot-delete!)
         "../rackmac-kernel/main.rkt" "files.rkt" "settings.rkt" (only-in "workspace.rkt" run-from-window!))
(provide
 (contract-out
  [discard-old-copies! (-> void?)]                      ; at the start, once the settings are loaded and before any copy is offered
  ;; For the parts window. Another provider of documents or undo is on trial: what is unsaved is copied as it is before that provider has
  ;; it, and Rally's own copies are written beside these. They go when the provider is accepted or the one of before is back (docs/REDESIGN.md §3.12).
  [keep-copies-from-before! (-> void?)]
  [drop-copies-from-before! (-> void?)]
  ; Shown while a document has unsaved work and no copy of it. Called once its Save has saved: the button with the keyboard goes.
  [not-kept-bar (-> (-> any) element?)]
  ; Shown while a document has a change that its file cannot have, with why, some seconds after it was made and not only when it is saved.
  [refused-bar (-> element?)]))

(define day (* 24 60 60))

(void (register! 'setting 'files.keep-recovered-days
                 (make-setting-spec 'files.keep-recovered-days (integer-in 1 365) 30
                                    #:doc "How many days a copy of unsaved work stays when nobody recovers it."
                                    #:scopes '(everywhere))))
(void (register! 'settings-item 'files.keep-recovered-days
                 (settings-item "Keep recovery copies" "In days. A copy of unsaved work that was not recovered is deleted after this time."
                                "Files" 40 '(number 1 365))))
(void (register! 'settings-item 'files.clear-recovery
                 (settings-item "Recovery copies" "Deletes the copies of unsaved work that earlier runs left." "Files" 41
                                (list 'button "Clear\u2026" (lambda (window) (clear-copies! window))))))

;; Deletes the copies it can, and says how many it could not.
(define (discard! copies)
  (for/sum ([copy (in-list copies)])
    (with-handlers ([exn:fail? (lambda (e) (log-error "rackmac: a recovery copy was not deleted: ~a" (exn-message e)) 1)])
      (recovery-discard! copy)
      0)))

(define (discard-old-copies!)
  (define oldest (- (current-seconds) (* day (signal-peek (setting-signal 'files.keep-recovered-days)))))
  (void (discard! (filter (lambda (copy) (< (recovery-time copy) oldest)) (recoveries application-name)))))

(define (clear-copies! window)
  (define copies (recoveries application-name))
  (define (tell message [detail #f]) (ask-choice window message '("OK") void #:detail detail #:default 0))
  (if (null? copies)
      (tell "There are no recovery copies." "Copies of the documents that are open now are deleted when you save or close them.")
      (ask-choice window
                  (if (null? (rest copies)) "Delete 1 recovery copy?" (format "Delete ~a recovery copies?" (length copies)))
                  '("Delete" "Cancel")
                  (lambda (answer)
                    (when (eqv? answer 0)
                      (define left (discard! copies))
                      (unless (zero? left)
                        (tell (if (= left 1) "1 copy could not be deleted." (format "~a copies could not be deleted." left))))))
                  #:detail "The unsaved work in them cannot be brought back. Documents that are open now are not affected."
                  #:default 1)))

;; ---- the copies from before a replacement ------------------------------------------------------------

;; Those of the first replacement stay when another joins its trial. One that is there when Rackmac is killed is offered at the next start;
;; when it ends as it should, the person has said of each document whether to save it.
(define from-before '())
(define (keep-copies-from-before!)
  (when (null? from-before)
    (set! from-before
          (for*/list ([view (in-list (signal-peek (document-set-ids files)))]
                      #:when (signal-peek (document-unsaved (document-set-ref files view)))
                      [copy (in-value (with-handlers ([exn:fail? (lambda (e) (log-error "rackmac: no copy from before the trial: ~a" (exn-message e)) #f)])
                                        (copy-aside! view)))]
                      #:when copy)
            copy))))
(define (drop-copies-from-before!)
  (for-each slot-delete! from-before)
  (set! from-before '()))

;; ---- when no copy can be made -----------------------------------------------------------------------

;; The view of the first open document with unsaved work whose last copy failed for such a reason, or #f. One whose part is off has a bar of its own (part-off.rkt). Rally tries again after a while, and logs why it failed.
(define (view-not-kept such?)
  (computed (lambda ()
              (for*/first ([view (in-list (signal-ref (document-set-ids files)))]
                           [d (in-value (document-set-ref files view))]
                           #:when (and d (signal-ref (document-unsaved d)) (not (part-missing view)) (let ([why (signal-ref (document-not-kept d))]) (and why (such? why)))))
                view))))
(define unprotected (signal-map (lambda (view) (and view (document-set-ref files view))) (view-not-kept (lambda (why) (not (refusal? why))))))
(define refused (view-not-kept refusal?))
(define message
  (computed (lambda ()
              (define d (signal-ref unprotected))
              (if d
                  (format "No recovery copy of \u201C~a\u201D can be made. The disk may be full. Save the document to keep your changes."
                          (signal-ref (document-title d)))
                  ""))))

(define (not-kept-bar on-saved)
  (info-bar message #:kind 'caution #:visible? (signal-map (lambda (d) (and d #t)) unprotected)
            #:action (action 'save-unprotected "Save"
                             #:run (lambda ()
                                     (define d (signal-peek unprotected))
                                     (when d (document-save! d on-saved))))))

(define refused-message
  (computed (lambda ()
              (define view (signal-ref refused))
              (define d (and view (document-set-ref files view)))
              (if d
                  (format "\u201C~a\u201D cannot be saved as it is now. ~a" (signal-ref (document-title d)) (or (signal-ref (document-not-kept d)) ""))
                  ""))))
(define (refused-bar)
  (info-bar refused-message #:kind 'caution #:visible? (signal-map (lambda (view) (and view #t)) refused)
            #:action (action 'undo-refused "Undo"
                             #:run (lambda ()
                                     (define view (signal-peek refused))
                                     (when view
                                       (show-view! view)
                                       (run-from-window! view 'undo))))))
