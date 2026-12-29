#lang racket/base
;; The window in which the person allows what the assistant wants to change, or does not (docs/ASSISTANT.md). It is the program's own, and not the part's that
;; draws the panel: so no part can answer in the person's place, or lie over the question. It shows what will be put in, whole, with every character that could
;; hide something written out.
(require racket/async-channel racket/contract/base racket/string
         (only-in "../rally/rally/main.rkt" button call-soon column open-window row text window-close! window-closed? window-to-front! window?)
         (only-in "../rally/rally/editor.rkt" text-document text-style text-view)
         "compare-lines.rkt" "look.rkt" "stop.rkt" "window.rkt")
(provide
 (contract-out
  ;; Waits for the answer: #t for yes. For a thread that is not the window's. When that thread ends first, close-review! takes the question away.
  [allowed? (-> string? #:why string? #:shows string? #:yes string? boolean?)]
  [close-review! (-> void?)]
  ;; Who asks, for the person to read: “The assistant” unless another program does.
  [asked-by (parameter/c string?)]
  ;; Runs thunk while nobody else asks the person something here. When the thread that called it ends first, what it asks goes away with it.
  [in-turn (-> (-> any) any)]
  ;; What thunk gives on the interface thread, for a thread that is not that one. What it opens stays when the thread that asked is ended.
  [in-window (-> (-> any/c) any)]
  [review-window (-> (or/c #f window?))]
  ;; What differs, a line for each, with + before what comes and - before what goes, and a few lines round each place.
  [difference (-> string? string? string?)]
  [with-hidden-shown (-> string? string?)]))

(define home (current-custodian))      ; the program's own, since a window of an answer's would be shut down with it
(define (soon! thunk) (parameterize ([current-custodian home]) (call-soon thunk)))
(define (in-window thunk)
  (define answer (make-async-channel))
  (soon! (lambda () (async-channel-put answer (with-handlers ([exn:fail? values]) (box (thunk))))))
  (define its (async-channel-get answer))
  (if (exn? its) (raise its) (unbox its)))

(define shown #f)
(define (review-window) (and shown (not (window-closed? shown)) shown))
(define (close-review!) (soon! (lambda () (when (review-window) (window-close! shown)))) (void))

(define asked-by (make-parameter "The assistant"))

(define turn (make-semaphore 1))
(define (in-turn thunk)
  (define asker (current-thread))
  (define-values (mine done) (values (make-semaphore) (make-semaphore)))
  ;; a thread that is ended gives nothing back, so another one, the program's own, has the turn for it
  (parameterize ([current-custodian home])
    (thread (lambda ()
              (semaphore-wait turn)
              (semaphore-post mine)
              (unless (eq? (sync done (thread-dead-evt asker)) done) (close-review!))
              (semaphore-post turn))))
  (semaphore-wait mine)
  (dynamic-wind void thunk (lambda () (semaphore-post done))))

(define (allowed? title #:why why #:shows content #:yes yes)
  (define answer (make-async-channel))
  (define who (asked-by))
  (define (say! v) (async-channel-put answer v))      ; only the first is heard
  (soon!
   (lambda ()
     (when (review-window) (window-close! shown))
     (define window
       (open-window
        (hear-stop!
         (column #:grow 1 #:padding 20 #:gap 12 #:align 'stretch
                 (text title #:style-class 'heading #:wrap? #t)
                 (and (not (string=? why "")) (text (string-append who " says: " (with-hidden-shown why)) #:wrap? #t))
                 (text-view (text-document (with-hidden-shown content)) #:grow 1 #:name "What it would change" #:read-only? #t #:font (text-style #:family 'code))
                 (row #:gap 8 (column #:grow 1)
                      (button "Don\u2019t Allow" #:action (lambda () (say! #f) (window-close! window)))
                      (button yes #:action (lambda () (say! #t) (window-close! window))))))
        #:title "Allow This Change?" #:width 640 #:height 520 #:min-width 420 #:min-height 300 #:menu-bar? #f
        #:follow-appearance window-theme #:owner (open-shell!) #:on-close (lambda () (say! #f))))
     (set! shown window)
     (window-to-front! window)))
  (async-channel-get answer))

;; Characters without a shape of their own, such as those that turn the direction of the text round.
(define (with-hidden-shown s)
  (regexp-replace* #px"(?![\t\n])(?:\\p{Cc}|\\p{Cf}|[\u2028\u2029])" s (lambda (c) (format "\\u{~a}" (number->string (char->integer (string-ref c 0)) 16)))))

(define round-it 3)
(define (difference old new)
  (define-values (a b) (values (string-split old "\n" #:trim? #f) (string-split new "\n" #:trim? #f)))
  (define-values (va vb) (values (list->vector a) (list->vector b)))
  (define pairs (list->vector (lines-beside a b)))
  (define (differs? i) (and (< -1 i (vector-length pairs)) (not (line-pair-same? (vector-ref pairs i)))))
  (define (near? i) (for/or ([d (in-range (- round-it) (add1 round-it))]) (differs? (+ i d))))
  (define (lines-at i)
    (define p (vector-ref pairs i))
    (define (its v n) (vector-ref v (sub1 n)))
    (if (line-pair-same? p)
        (list (string-append "  " (its va (line-pair-left p))))
        (filter values (list (and (line-pair-left p) (string-append "- " (its va (line-pair-left p)))) (and (line-pair-right p) (string-append "+ " (its vb (line-pair-right p))))))))
  (define-values (lines _left-out?)
    (for/fold ([lines '()] [left-out? #f]) ([i (in-range (vector-length pairs))])
      (cond [(near? i) (values (append (reverse (lines-at i)) (if left-out? (cons "  \u2026" lines) lines)) #f)]
            [else (values lines #t)])))
  (string-join (reverse lines) "\n"))
