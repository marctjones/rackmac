#lang racket/base
;; When the part that writes a kind of file is off, because it failed too often, was turned off or its approval was withdrawn, what is open and unsaved
;; of that kind cannot be saved, nor have a recovery copy (#942). The window says so at once, turns the part on again, and saves the words alone when that does not help.
(require racket/contract/base racket/list racket/path
         (only-in "../rally/rally/main.rkt" action button call-soon choose-file column computed element? row signal-map signal-peek signal-ref text window?)
         (only-in "../rally/rally/documents.rkt" document-set-ids document-set-ref document-title document-unsaved)
         (only-in "../rally/rally-kit/info-bar.rkt" info-bar)
         "../rackmac-kernel/main.rkt" "approvals.rkt" "files.rkt" "part-name.rkt" "parts.rkt" "workspace.rkt")
(provide
 (contract-out
  ; Shown while a document has unsaved work and its part is off. The first gives the window, for its questions. The second is called when the part is
  ; on again: the button with the keyboard goes.
  [part-off-bar (-> (-> window?) (-> any) element?)]
  ;; In the place of a document that only its part can show, while that is off (#1057). As for the bar.
  [part-off-view (-> view-id? (-> window?) (-> any) element?)]
  [stranded-part (-> (or/c #f symbol?))]            ; the part that the bar speaks of; reads signals
  ;; The view is in front, or #f. The last is called when the part is on again.
  [turn-part-on! (-> symbol? (or/c #f view-id?) (-> window?) (-> any) any)]))

;; (cons view part) for the first such document, or #f
(define stranded
  (computed (lambda ()
              (for*/first ([view (in-list (signal-ref (document-set-ids files)))]
                           [d (in-value (document-set-ref files view))]
                           #:when (and d (signal-ref (document-unsaved d)))
                           [part (in-value (part-missing view))]
                           #:when part)
                (cons view part)))
            #:equal? equal?))
(define (stranded-part) (let ([s (signal-ref stranded)]) (and s (cdr s))))
(define message
  (computed (lambda ()
              (define s (signal-ref stranded))
              (define d (and s (document-set-ref files (car s))))
              (if d
                  (format "\u201C~a\u201D cannot be saved while the part \u201C~a\u201D is off. Your changes are only in this window." (signal-ref (document-title d)) (part-name (cdr s)))
                  ""))))

(define (part-off-bar window on-again)
  (define (doing do!) (lambda () (let ([s (signal-peek stranded)]) (when s (do! s)))))
  (row #:gap 8 #:align 'center #:visible? (signal-map (lambda (s) (and s #t)) stranded)
       (info-bar message #:kind 'caution #:grow 1
                 #:action (action 'turn-on-missing-part "Turn On Part" #:run (doing (lambda (s) (turn-part-on! (cdr s) (car s) window on-again)))))
       (button "Save Text Only\u2026" #:visible? (signal-map (lambda (s) (and s (words-in (car s)) #t)) stranded)
               #:action (doing (lambda (s) (save-text! (car s) window))))))

(define (part-off-view view window on-again)
  (define part (signal-map (lambda (w) (let ([r (view-record w view)]) (and r (part-of-kind (document-record-kind r))))) workspace-signal))
  (column #:grow 1 #:padding 24 #:gap 12 #:align 'start
          (text (signal-map (lambda (id)
                              (if id
                                  (format "The part \u201C~a\u201D, which shows such files, is off. The document is still open, and nothing of it is lost." (part-name id))
                                  "No part that is on can show this document. It is still open, and nothing of it is lost."))
                            part)
                #:wrap? #t)
          (button "Turn On Part" #:visible? (signal-map (lambda (id) (and id #t)) part)
                  #:action (lambda () (let ([id (signal-peek part)]) (when id (turn-part-on! id view window on-again)))))))

;; The document stays open and unsaved: its looks are in no file yet.
(define (save-text! view window)
  (define title (signal-peek (document-title (document-set-ref files view))))
  (choose-file (window) 'save #:name (path->string (path-replace-extension title #".txt"))
               (lambda (paths)
                 (when paths
                   (define path (simple-form-path (first paths)))
                   (with-handlers ([exn:fail? (lambda (e) (say! (format "The text was not saved. ~a" (exn-message e))))])
                     (save-words! view path)
                     (say! (format "The words of \u201C~a\u201D are in \u201C~a\u201D now, without pictures and looks. The document itself is still not saved."
                                   title (path->string (file-name-from-path path)))))))))

;; One of the person's is loaded as from the Parts window, which asks when what is in it was changed. Rackmac's own is loaded beside the window, since a large one takes a while.
(define coming (hasheq))      ; the part -> the thread that loads it, for Rackmac's own: another press while it does starts no second one
(define (turn-part-on! id view window on-again)
  (define own (findf (lambda (p) (eq? (own-part-id p) id)) (own-parts)))
  (define shipped (registry-lookup 'shipped-part id))
  (cond
    [own (load-with-approval! (own-part-path own) #:owner (window) #:on-allowed (lambda (_id) (on-again)))]
    [(let ([t (hash-ref coming id #f)]) (and t (not (thread-dead? t)))) (void)]
    [shipped
     (set! coming
      (hash-set coming id
                (thread
                 (lambda ()
                   (with-handlers ([exn:fail? (lambda (e) (say! (format "The part \u201C~a\u201D could not be turned on. ~a" (part-name id) (exn-message e))))])
                     ((entry-value shipped))
                     (call-soon on-again))))))]
    [else (void (run-from-window! view 'show-parts))]))
(define (say! words) (call-soon (lambda () (change-workspace! (message-change (make-message words #:level 'warning))))))
