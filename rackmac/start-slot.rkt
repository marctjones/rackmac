#lang racket/base
;; The start screen's place in the window (#277, rackmac#782): what the document area shows instead of a
;; document when nothing is open, or when Help > Start Screen brings it back. GUI-free: a feature (the
;; Library) registers a Rally element here and the window shell (rally-app.rkt) shows it in the document
;; area while start-screen-shown? holds. It hides as soon as a document becomes current.
;;
;;   (register-start-screen! build #:focus-target t)  build: (-> element), called once; t: (-> element
;;                                                    or #f), what takes the keyboard while it shows
;;   (start-screen-pane) -> element or #f             the built element, for the shell
;;   (start-screen-shown?) (show-start-screen!) (hide-start-screen!) (start-screen-signal)
;;   (start-screen-focus-target) -> element or #f
(require racket/contract/base
         (only-in "../rally/element.rkt" element?)
         (only-in "../rally/signal.rkt" signal signal-ref signal-set! signal? computed)
         (only-in "document-kind.rkt" set-start-screen-probe!)
         (only-in "owner.rkt" register-undo! current-extension call-as-extension))
(provide
 (contract-out
  [register-start-screen! (->* ((-> element?)) (#:focus-target (-> (or/c #f element?))) void?)]
  [start-screen-registered? (-> boolean?)]
  [start-screen-pane (-> (or/c #f element?))]
  [start-screen-shown? (-> boolean?)]
  [show-start-screen! (-> void?)]
  [hide-start-screen! (-> void?)]
  [start-screen-signal (-> signal?)]
  [start-screen-focus-target (-> (or/c #f element?))]))

;; owner: the extension that registered it (current while it loaded), or #f.
(struct registration (owner build focus-target))
;; The pane is built when the shell first asks, after the load: it is built as its owner's work, so what the
;; build registers (the hooks a sidebar listens to) is undone when that extension unloads (#830).
(define (build-as-owner r) (call-as-extension (registration-owner r) (registration-build r)))
(define current-registration #f)
(define built #f)
(define shown (signal #f #:name 'start-screen-shown))

(define (register-start-screen! build #:focus-target [focus-target (lambda () #f)])
  (define r (registration (current-extension) build focus-target))
  (set! current-registration r)
  (set! built #f)
  (register-undo! 'start-screen
                  (lambda ()
                    (when (eq? current-registration r)
                      (set! current-registration #f)
                      (set! built #f)
                      (signal-set! shown #f))))
  (void))

(define (start-screen-registered?) (and current-registration #t))
(define (start-screen-pane)
  (cond [built built]
        [current-registration (set! built (build-as-owner current-registration)) built]
        [else #f]))

(define (start-screen-shown?) (and (signal-ref shown) current-registration #t))
(define (show-start-screen!) (when current-registration (signal-set! shown #t)) (void))
(define (hide-start-screen!) (signal-set! shown #f) (void))
(define read-only-shown (computed (lambda () (and (signal-ref shown) #t))))
(define (start-screen-signal) read-only-shown)
(define (start-screen-focus-target)
  (and current-registration ((registration-focus-target current-registration))))

;; document-kind.rkt: the start screen is not a document, so no document's commands apply while it shows
(set-start-screen-probe! start-screen-shown?)

(module+ test
  (require rackunit (only-in "../rally/elements/text.rkt" text))
  (show-start-screen!)
  (check-false (start-screen-shown?) "nothing registered: nothing to show")
  (define target (text "New Note"))
  (register-start-screen! (lambda () (text "Rackmac")) #:focus-target (lambda () target))
  (check-pred element? (start-screen-pane))
  (check-eq? (start-screen-pane) (start-screen-pane))
  (show-start-screen!)
  (check-true (start-screen-shown?))
  (check-eq? (start-screen-focus-target) target)
  (hide-start-screen!)
  (check-false (signal-ref (start-screen-signal))))
