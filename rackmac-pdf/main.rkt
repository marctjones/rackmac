#lang racket/base
;; A PDF file, read by a program that is kept apart (docs/PDF.md). Nothing here reads PDF: the file's bytes go to the program, which whoever uses this starts,
;; in the system's sandbox, and its answers come back as values.
;;
;; Each file has a program of its own, so that one file cannot read another. It is started when something is first asked, ended when nothing was for a while, and
;; started again. A thread asks it one thing after another; only that thread knows it. One that ends, hangs or answers what cannot be is ended, and what
;; was asked is asked once more of a new one; what made that end too is not asked again.
(require racket/contract/base racket/list racket/match "answers.rkt" "wire.rkt")
(define count/c exact-nonnegative-integer?)
(provide
 (all-from-out "answers.rkt")
 (contract-out
  ;; What was started: the ports to it and from it, that for its complaints, an event for its end, and what ends it.
  [struct program ([to output-port?] [from input-port?] [complaints input-port?] [ended evt?] [end! (-> any)])]
  ;; start: starts one. The thread, and so the program, belongs to the custodian that is current here.
  [make-pdf-file (->* (bytes? (-> program?)) (#:idle-seconds (>/c 0) #:patience (>/c 0)) pdf-file?)]
  [pdf-file? (-> any/c boolean?)]
  ;; Waits. The size of each page in points, and what the file asks for; or why there are none.
  [pdf-file-open (->* (pdf-file?) (string?) (or/c trouble/c pdf-opened?))]
  ;; Wait too. #f: it could not be found out. A turn is in degrees clockwise, beyond the one that the file gives, and only for a file whose pdf-opened-turns? is true. The places are
  ;; those of the page as it then shows, but how far down a page a link leads is always without a turn.
  [pdf-file-words (->* (pdf-file? count/c) (turn/c) (or/c #f pdf-words?))]
  [pdf-file-links (->* (pdf-file? count/c) (turn/c) (or/c #f (listof pdf-link?)))]
  [turn/c flat-contract?]
  [pdf-file-outline (-> pdf-file? (or/c #f (listof pdf-heading?)))]
  ;; Part of a page, in pixels of the page drawn at scale, 1 for one a point.
  [pdf-area (->* (count/c (>/c 0) count/c count/c exact-positive-integer? exact-positive-integer?) (turn/c) pdf-area?)]
  ;; Waits, and leaves what is wanted for the window in peace, which goes first: the pixels of one area, for paper.
  [pdf-file-picture (-> pdf-file? pdf-area? (or/c #f bytes?))]
  [pdf-area? (-> any/c boolean?)]
  [pdf-area-page (-> pdf-area? count/c)] [pdf-area-x (-> pdf-area? count/c)]
  [pdf-area-w (-> pdf-area? exact-positive-integer?)] [pdf-area-h (-> pdf-area? exact-positive-integer?)] [pdf-area-turn (-> pdf-area? turn/c)]
  ;; These areas are wanted now, the first most, and no other that was asked for before and has not begun. drawn is called with each and its pixels, red, green, blue and
  ;; alpha, a byte each; or #f when it cannot be drawn. It is called on the file's thread, so it has to be quick.
  [pdf-file-draw! (-> pdf-file? (listof pdf-area?) (-> pdf-area? (or/c #f bytes?) any) void?)]
  [most-drawn exact-positive-integer?]))                          ; pixels of an area

(define trouble/c (or/c 'password 'damaged 'unsupported 'too-large 'failed))
(struct program (to from complaints ended end!))
(struct pdf-file (thread))
(define turn/c (or/c 0 90 180 270))
(struct pdf-area (page scale x y w h turn) #:transparent #:name area #:constructor-name area)
(define (pdf-area page scale x y w h [turn 0]) (area page scale x y w h turn))
;; What asks for a page that is turned; the program need not know the word for one that is not.
(define (turned question turn) (if (zero? turn) question (hash-set question 'turn turn)))
(define most-drawn 16000000)
(define-values (most-json most-rest) (values (* 16 1024 1024) (* 4 most-drawn)))
(define most-failures 12)            ; of a file, and then nothing more is asked

;; ---- for whoever asks -------------------------------------------------------------------------------

(define (make-pdf-file bytes start #:idle-seconds [idle 60] #:patience [patience 30])
  (pdf-file (thread (lambda () (serve (job bytes start idle patience))))))

;; A message to the thread. reply: called with what came of it.
(struct ask (what page reply))      ; what: 'open, with the password for page, 'words or 'links, with (cons page turn), 'picture, with an area, or 'outline
(struct draw (areas drawn))
(define (wait-for f what page)
  (define-values (answer there) (values (box #f) (make-semaphore)))
  (thread-send (pdf-file-thread f) (ask what page (lambda (v) (set-box! answer v) (semaphore-post there))) void)
  (sync there (thread-dead-evt (pdf-file-thread f)))
  (unbox answer))
(define (pdf-file-open f [password ""]) (or (wait-for f 'open password) 'failed))
(define (pdf-file-words f page [turn 0]) (wait-for f 'words (cons page turn)))
(define (pdf-file-links f page [turn 0]) (wait-for f 'links (cons page turn)))
(define (pdf-file-picture f area) (wait-for f 'picture area))
(define (pdf-file-outline f) (wait-for f 'outline #f))
(define (pdf-file-draw! f areas drawn) (void (thread-send (pdf-file-thread f) (draw areas drawn) void)))

;; ---- the thread -------------------------------------------------------------------------------------

(struct job (bytes start idle patience))
;; program: or #f. password: with which the file opened, or #f before that. pages: how many. asks: oldest first. draws: a draw. failures: how often the program
;; had to be ended. hopeless: what is not asked again, by what and page.
(struct state (program password pages asks draws failures hopeless))
(define nothing-wanted (draw '() void))

(define (serve j)
  (let loop ([s (state #f #f 0 '() nothing-wanted 0 '())])
    (define next (take-in s (thread-try-receive)))
    (cond
      [next (loop next)]
      [(pair? (draw-areas (state-draws s))) (loop (draw-one j s))]
      [(pair? (state-asks s)) (loop (answer-one j s))]
      [(state-program s)
       (define p (state-program s))
       (define what (sync/timeout (job-idle j) (thread-receive-evt) (wrap-evt (program-ended p) (lambda (_) 'ended))))
       (loop (if (memq what '(#f ended)) (without-program s) s))]
      ;; with nothing to wait for but a message, the thread goes when nobody has the file any more
      [else (loop (take-in s (thread-receive)))])))
(define (take-in s message)
  (match message
    [#f #f]
    [(? draw?) (struct-copy state s [draws message])]
    ;; a password was typed: what is shown waits for it
    [(ask 'open _ _) (struct-copy state s [asks (cons message (state-asks s))])]
    [(? ask?) (struct-copy state s [asks (append (state-asks s) (list message))])]))

(define (draw-one j s)
  (match-define (draw (cons wanted others) drawn) (state-draws s))
  (define-values (after answer) (pixels-of j s wanted))
  (drawn wanted (and (bytes? answer) answer))
  (struct-copy state after [draws (draw others drawn)]))

(define (pixels-of j s wanted)
  (match-define (struct area (page scale x y w h turn)) wanted)
  (if (> (* w h) most-drawn)
      (values s 'too-large)
      (asked j s (cons 'draw page) (turned (hasheq 'ask "draw" 'page page 'scale (exact->inexact scale) 'x x 'y y 'width w 'height h) turn)
             (lambda (_a rest) (and (= (bytes-length rest) (* 4 w h)) rest)))))

(define (answer-one j s)
  (match-define (cons (ask what page reply) others) (state-asks s))
  (define rest-of (struct-copy state s [asks others]))
  (define-values (after answer)
    (case what
      [(open) (open-with j rest-of page)]
      [(picture) (pixels-of j rest-of page)]
      [(words) (asked j rest-of (cons what page) (turned (hasheq 'ask "words" 'page (car page)) (cdr page)) answer->words)]
      [(links) (asked j rest-of (cons what page) (turned (hasheq 'ask "links" 'page (car page)) (cdr page)) (lambda (a _rest) (answer->links a (state-pages s))))]
      [(outline) (asked j rest-of (cons what #f) (hasheq 'ask "outline") (lambda (a _rest) (answer->outline a (state-pages s))))]))
  (reply (if (or (eq? what 'open) (not (symbol? answer))) answer #f))
  after)

(define (open-with j s password)
  (define-values (after answer) (asked j (without-program s) 'open #f void #:password password))
  (values (if (pdf-opened? answer) (struct-copy state after [password password] [pages (vector-length (pdf-opened-sizes answer))]) after) answer))

;; What `check` makes of the answer, or a symbol of what went wrong. object: #f only to open the file.
(define (asked j s key object check #:password [password (state-password s)])
  (cond
    [(or (not password) (member key (state-hopeless s)) (>= (state-failures s) most-failures)) (values s 'failed)]
    [else
     (let again ([s s] [tries 2])
       (define-values (after answer) (asked-once j s object check password))
       (define worse? (> (state-failures after) (state-failures s)))
       (cond [(and worse? (eq? answer 'ended) (> tries 1) (< (state-failures after) most-failures)) (again after (sub1 tries))]
             [worse? (values (struct-copy state after [hopeless (cons key (state-hopeless after))]) 'failed)]
             [else (values after answer)]))]))
(define (asked-once j s object check password)
  (define-values (opened sizes) (if (state-program s) (values s #t) (opened-anew j s password)))
  (cond [(symbol? sizes) (values (without-program opened) sizes)]
        [(not object) (values opened sizes)]
        [else (exchanged j opened object #"" check)]))
(define (opened-anew j s password)
  (define p (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac-pdf: the program did not start: ~a" (exn-message e)) #f)]) ((job-start j))))
  (cond
    [p
     (hear-complaints! p)
     (exchanged j (struct-copy state s [program p]) (hasheq 'ask "open" 'version 1 'password password) (job-bytes j) (lambda (a _rest)
                  (define name (hash-ref a 'program #f))
                  (when (string? name) (log-info "rackmac-pdf: read by ~s" (substring name 0 (min 100 (string-length name)))))
                  (answer->opened a)))]
    [else (values (failed-once s) 'late)]))

;; Says it and takes the answer, both on a thread, since a program that hangs reads no more either.
(define (exchanged j s object rest check)
  (define p (state-program s))
  (define result (box 'late))
  (define t
    (thread (lambda ()
              (set-box! result
                        (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac-pdf: ~a" (exn-message e)) 'ended)])
                          (write-message (program-to p) object rest)
                          (define-values (a its-rest) (read-message (program-from p) #:json most-json #:rest most-rest))
                          (cond [(eof-object? a) 'ended]
                                [(hash-ref a 'error #f) => (lambda (e) (if (string? e) (list (trouble-named e)) 'wrong))]
                                [else (or (check a its-rest) 'wrong)]))))))
  (sync/timeout (job-patience j) t)
  (kill-thread t)
  (match (unbox result)
    ;; it said itself that it cannot
    [(list (? symbol? why)) (values s why)]
    [(? symbol? why) (values (failed-once s) why)]
    [answer (values s answer)]))
(define (trouble-named e) (for/first ([t (in-list '(password damaged unsupported too-large failed))] #:when (or (eq? t 'failed) (string=? (symbol->string t) e))) t))

(define (failed-once s) (struct-copy state (without-program s) [failures (add1 (state-failures s))]))
(define (without-program s)
  (define p (state-program s))
  (when p
    ((program-end! p))
    (close-input-port (program-from p))
    (with-handlers ([exn:fail? void]) (close-output-port (program-to p))))
  (struct-copy state s [program #f]))

;; It would stop when nobody read them. What it says is written to the log, the first of it.
(define (hear-complaints! p)
  (define in (program-complaints p))
  (thread (lambda ()
            (define said (make-bytes 2000))
            (define n (read-bytes-avail! said in))
            (when (exact-positive-integer? n) (log-info "rackmac-pdf: the program says: ~a" (bytes->string/utf-8 (subbytes said 0 n) #\?)))
            (let loop () (unless (eof-object? (read-bytes-avail! said in)) (loop)))
            (close-input-port in))))
