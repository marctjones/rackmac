#lang racket/base
;; Whether the connection for Claude Code (claude-code.rkt) is open, and the bar in the window that says so for as long as it is, with who is in and a button that
;; ends it. By itself, since the window has the bar, and what a program can ask for needs the window.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" action computed element? signal signal-map signal-peek signal-ref signal-set! window? window-closed?)
         (only-in "../rally/rally/door.rkt" door-clients door-close! door?) (only-in "../rally/rally-kit/info-bar.rkt" info-bar)
         "claude-code-name.rkt")
(provide
 (contract-out
  [claude-code-bar (-> (-> (or/c #f window?)) element?)]
  [its-window (-> (or/c #f window?))]                 ; the one that has the bar, while it is open
  [open-connection (-> (or/c #f door?))]
  [connection-opened! (-> door? void?)]               ; both on the interface thread
  [close-connection! (-> void?)]
  [clients-now (-> (listof string?))]))               ; those that are in, by their names with the key: not to be shown

(define door (signal #f))
(define (open-connection) (signal-peek door))
(define (connection-opened! d) (void (signal-set! door d)))
(define (close-connection!)
  (define d (signal-peek door))
  (when d
    (signal-set! door #f)
    (door-close! d)))
(define (clients-now) (let ([d (signal-peek door)]) (if d (signal-peek (door-clients d)) '())))

(define window (lambda () #f))
(define (its-window) (let ([w (window)]) (and w (not (window-closed? w)) w)))

(define words
  (computed (lambda ()
              (define d (signal-ref door))
              (define names (if d (remove-duplicates (map name-shown (signal-ref (door-clients d)))) '()))
              (if (null? names) "Claude Code can connect to Rackmac." (format "Connected, and can read what is open here: ~a." (string-join names ", "))))))
(define (claude-code-bar its)
  (set! window its)
  (info-bar words #:kind 'info #:visible? (signal-map (lambda (d) (and d #t)) door) #:action (action 'close-connection "Turn Off" #:run close-connection!)))
