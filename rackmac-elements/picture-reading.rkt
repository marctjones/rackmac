#lang racket/base
;; Pictures from files, decoded where a harmful one can do little (docs/PICTURES.md, section 3): in a program of its own, which the system's sandbox keeps from the
;; person's files and from the network. What comes back is a size and pixels, and Rally checks it. The program starts with the first picture and ends half a minute after the last.
;;
;; Everything in Rackmac that turns a picture's file into pixels comes here, and nothing else calls Rally's own read-picture. Where the system has no sandbox the picture is decoded in
;; Rackmac itself, as it always was, and the person is told once. A picture that ends the program, or takes too long, is one that cannot be read: it is not tried here instead.
(require racket/contract/base
         (only-in "../rally/rally/draw.rkt" current-picture-limit picture? picture-pixels pixels->picture [read-picture decode-here])
         (only-in "../rally/rally/pictures.rkt" current-picture-worker picture-worker picture-worker-problem picture-worker?))
(provide
 (contract-out
  ;; Any thread, which waits, while others run. (cons width height) of one with more pixels than that; #f for one that cannot be read, whatever the reason.
  [decoded-picture (-> bytes? exact-positive-integer? (or/c #f picture? (cons/c exact-positive-integer? exact-positive-integer?)))]
  ;; The same for a part, as Rally's: #f for one with more than current-picture-limit too, and scale of the picture's pixels to a unit.
  [read-picture (->* (any/c) (#:scale (and/c rational? (>/c 0))) (or/c #f picture?))]
  ;; What makes the program, and what is told, on the thread that asked, why there can be none. Before the first picture.
  [read-pictures-with! (-> (-> picture-worker?) (-> string? any) void?)]
  ;; Pictures that are pasted and dropped too, which Rally decodes. On the window's thread, before the first window.
  [take-pictures-apart! (-> void?)]
  ;; Why pictures are decoded in Rackmac itself, or #f.
  [pictures-apart-problem (-> (or/c #f string?))]))

;; The program, and the thread that talks to it, are Rackmac's own, whoever asks first: a part may start no program, and what it has ends with it.
(define as-it-was (current-parameterization))
(define make picture-worker)
(define tell! void)
(define (read-pictures-with! its-make its-tell!) (set! make its-make) (set! tell! its-tell!) (set! known #f) (set! told? #f))

(define known #f)      ; (cons the program, why it cannot be), once somebody asked
(define told? #f)
(define (known-now)
  (unless known          ; two threads that ask at once each make one, and nothing starts before the first picture. No lock: a part's thread can be killed while it has it
    (define its (call-with-parameterization as-it-was (lambda () (let ([its (make)]) (cons its (picture-worker-problem its))))))
    (unless known (set! known its)))
  known)
(define (pictures-apart-problem) (cdr (known-now)))
(define (take-pictures-apart!) (current-picture-worker (and (not (pictures-apart-problem)) (car (known-now)))))

(define (decoded-picture bytes most)
  (define problem (pictures-apart-problem))
  (cond
    [problem
     (unless told? (set! told? #t) (tell! problem))
     (parameterize ([current-picture-limit most]) (decode-here bytes #:too-large cons))]
    ;; a picture-worker is a procedure of these two (rally's private/windows/picture-worker.rkt)
    [else (call-with-parameterization as-it-was (lambda () ((car known) bytes most)))]))

(define no-limit (expt 2 40))
(define (read-picture content #:scale [scale 1])
  (unless (bytes? content) (raise-argument-error 'read-picture "bytes?" content))
  (define its (decoded-picture content (or (current-picture-limit) no-limit)))
  (cond [(pair? its) #f]
        [(or (not its) (= scale 1)) its]
        [else (define-values (wide high pixels) (picture-pixels its))
              (pixels->picture wide high pixels #:scale scale)]))
