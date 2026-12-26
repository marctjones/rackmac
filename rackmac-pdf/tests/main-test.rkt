#lang racket/base
;; What is said to a program that reads PDF, and what becomes of it when it crashes, hangs or lies. The program is stand-in.rkt, and here in no sandbox:
;; rackmac-shell/tests/pdf-program-test.rkt starts it in one.
(require rackunit compiler/find-exe json racket/file racket/list racket/runtime-path "../main.rkt" "../wire.rkt" "stand-in.rkt")

(define started 0)
(define (start)
  (set! started (add1 started))
  (define-values (p out in err) (subprocess #f #f #f (find-exe) stand-in-program))
  (program in out err p (lambda () (subprocess-kill p #t))))
(define (file #:patience [patience 20] #:idle [idle 60] . said) (set! started 0) (make-pdf-file (apply stand-in-file said) start #:patience patience #:idle-seconds idle))
;; Asks for these at once, and waits for the answers in the order that they come.
(define (drawn f . areas)
  (define got (make-channel))
  (pdf-file-draw! f areas (lambda (a pixels) (thread (lambda () (channel-put got (cons a pixels))))))
  (for/list ([_ (in-list areas)]) (sync/timeout 60 got)))
(define (area page [w 4] [h 4] #:scale [scale 1]) (pdf-area page scale 0 0 w h))

;; The answers that docs/PDF.md gives as examples, under the name of the question: whoever writes the program goes by them.
(define-runtime-path document "../../docs/PDF.md")
(define (example name)
  (define after (cadr (regexp-match (pregexp (format "(?s:question  \\{\"ask\":\"~a\".*?\nanswer    (.*))" name)) (file->string document))))
  (read-json (open-input-string after)))
(test-case "the examples of the document are taken as it says"
  (check-equal? (answer->opened (example "open")) (pdf-opened (vector-immutable '(612 . 792) '(792 . 612)) '(copy print)))
  (check-equal? (answer->opened (hash-set* (example "open") 'labels '("i" "") 'turns #t)) (answer->opened (example "open")) "what 2.7 adds is passed over")
  (define text (hash-ref (example "words") 'text))
  (check-equal? (pdf-words-text (answer->words (example "words") (make-bytes (* 16 (string-length text))))) "Hello\nworld")
  (check-equal? (answer->links (example "links") 5)
                (list (pdf-link '((72 100 180 114)) '(place 4 320.5)) (pdf-link '((72 130 200 144) (72 146 110 160)) '(address "https://example.com/")) (pdf-link '((72 170 90 184)) 'other)))
  (check-equal? (answer->outline (example "outline") 5) (list (pdf-heading 1 "Summary" 0 #f) (pdf-heading 2 "Costs" 3 96)))
  (check-equal? (answer->outline (hasheq 'outline '()) 5) '()))
(test-case "what the document says of what is left out, too long or not whole"
  (define (links . l) (answer->links (hasheq 'links l) 5))
  (define (outline . l) (answer->outline (hasheq 'outline l) 5))
  (define box '((1 2 3 4)))
  (check-equal? (links (hasheq 'boxes box 'page 4 'top (json-null))) (links (hasheq 'boxes box 'page 4)))
  (check-equal? (links (hasheq 'boxes box 'page 5)) (list (pdf-link box 'other)))
  (check-equal? (links (hasheq 'boxes box 'address (make-string 4001 #\a))) (list (pdf-link box 'other)))
  (check-false (links (hasheq 'boxes (make-list 1001 '(1 2 3 4)))))
  (check-equal? (outline (hasheq 'level 1 'title "Nowhere") (hasheq 'level 2 'title "Costs" 'page 3)) (list (pdf-heading 2 "Costs" 3 #f)))
  (check-equal? (string-length (pdf-heading-title (first (outline (hasheq 'level 1 'title (make-string 501 #\a) 'page 0))))) 500)
  (check-false (outline (hasheq 'level 1.0 'title "Not whole" 'page 0)))
  (check-false (answer->pages (hasheq 'pages '())))
  (define (asks-not said) (let ([o (answer->opened (hasheq 'pages '((1 2)) 'restricted said))]) (and o (pdf-opened-asks-not o))))
  (check-equal? (map asks-not (list '() (json-null) '("print") '("fill" "copy"))) '(() () (print) (copy)))
  (check-equal? (pdf-opened-asks-not (answer->opened (hasheq 'pages '((1 2))))) '())
  (check-equal? (map asks-not '("copy" (1))) '(#f #f))
  (check-exn exn:fail? (lambda () (read-message (let ([json #"{\"text\":\"\\ud800\"}"]) (open-input-bytes (bytes-append (bytes (bytes-length json) 0 0 0 0 0 0 0) json))) #:json 100 #:rest 0))))

(test-case "messages"
  (define-values (in out) (make-pipe))
  (write-message out (hasheq 'a "é") #"xyz")
  (define-values (object rest) (read-message in #:json 100 #:rest 3))
  (check-equal? (list object rest) (list (hasheq 'a "é") #"xyz"))
  (write-message out (hasheq) #"wxyz")
  (check-exn #rx"too long" (lambda () (read-message in #:json 100 #:rest 3)))
  (check-exn #rx"broken off" (lambda () (read-message (open-input-bytes #"\5\0\0\0\0\0\0\0{}") #:json 100 #:rest 3)))
  (check-exn #rx"broken off" (lambda () (read-message (open-input-bytes #"\5\0") #:json 100 #:rest 3)))
  (check-exn exn:fail? (lambda () (read-message (open-input-bytes #"\2\0\0\0\0\0\0\0[]") #:json 100 #:rest 3)))
  (check-equal? (bytes->reals (reals->bytes '(1 2.5))) #(1.0 2.5))
  (check-false (bytes->reals (reals->bytes '(+nan.0))))
  (check-false (bytes->reals #"abc")))

(test-case "answers that cannot be are none"
  (check-equal? (answer->pages (hasheq 'pages '((612 792) (10.5 20)))) #((612 . 792) (10.5 . 20)))
  (for ([bad (list 1 '() '((1 2) (0 5)) '((1)) '((1 "2")) '((1 +inf.0)) '((1 1e300)))]) (check-false (answer->pages (hasheq 'pages bad)) (format "~s" bad)))
  (check-false (answer->words (hasheq 'text "ab") (make-bytes 16)))
  (check-false (answer->links (hasheq 'links '(1)) 3))
  (check-equal? (answer->links (hasheq 'links (list (hasheq 'boxes '((0 0 1 1)) 'page 7))) 3) (list (pdf-link '((0 0 1 1)) 'other)))
  (check-equal? (answer->outline (hasheq 'outline (list (hasheq 'level 1 'title "A\n b" 'page 0 'top 'null) (hasheq 'level 2 'title "" 'page 9))) 3)
                (list (pdf-heading 1 "A b" 0 #f)))
  (check-false (answer->outline (hasheq 'outline (list (hasheq 'level 0 'title "A" 'page 0))) 3)))

(define two '((outline (1 "One" 0 #f) (2 "Two" 1 30)) (page 100 50 (words "Hi there" 10 20) (words "you" 10 30) (link (1 2 3 4) 1 5)) (page 30 40 (color 255 0 0) (link (0 0 9 9) "https://a.b/") (link (0 0 5 5)))))
(test-case "pages, words, links, the outline and pixels"
  (define f (apply file two))
  (check-equal? (pdf-opened-sizes (pdf-file-open f)) #((100 . 50) (30 . 40)))
  (define w (pdf-file-words f 0))
  (check-equal? (pdf-words-text w) "Hi there\nyou")
  (check-equal? (for/list ([i 4]) (vector-ref (pdf-words-places w) (+ 4 i))) '(16.0 20.0 22.0 30.0))
  (check-equal? (pdf-file-links f 0) (list (pdf-link '((1 2 3 4)) '(place 1 5))))
  (check-equal? (map pdf-link-target (pdf-file-links f 1)) '((address "https://a.b/") other))
  (check-equal? (pdf-file-outline f) (list (pdf-heading 1 "One" 0 #f) (pdf-heading 2 "Two" 1 30)))
  (check-equal? (drawn f (area 1 1 2) (area 0 1 1)) (list (cons (area 1 1 2) (bytes 255 0 0 255 255 0 0 255)) (cons (area 0 1 1) (bytes 255 255 255 255))))
  (check-equal? started 1))

(test-case "a password: without it, with a wrong one, and with it, also in a program that was started again"
  (define f (file #:idle 0.2 '(password "secret") '(page 10 10 (words "x" 0 0))))
  (check-equal? (pdf-file-open f) 'password)
  (check-false (pdf-file-words f 0))
  (check-equal? (pdf-file-open f "wrong") 'password)
  (check-equal? (pdf-opened-sizes (pdf-file-open f "secret")) #((10 . 10)))
  (define before started)
  (sleep 1)
  (check-equal? (pdf-words-text (pdf-file-words f 0)) "x")
  (check-equal? started (add1 before) "it had been idle"))

(test-case "a damaged file"
  (check-equal? (pdf-file-open (make-pdf-file #"%PDF-1.7 no" start)) 'damaged))

(test-case "a page that ends the program each time is given up, and the others show"
  (define f (file '(page 10 10 (crash)) '(page 10 10)))
  (check-equal? (vector-length (pdf-opened-sizes (pdf-file-open f))) 2)
  (check-equal? (map (lambda (r) (and (cdr r) #t)) (drawn f (area 0) (area 1))) '(#f #t))
  (check-equal? started 3)
  (check-equal? (map cdr (drawn f (area 0))) '(#f))
  (check-equal? started 3 "it is not tried again"))

(test-case "a page that ends the program once is drawn by the next"
  (define mark (build-path (make-temporary-directory) "crashed"))
  (define f (file `(page 10 10 (crash-once ,(path->string mark)))))
  (void (pdf-file-open f))
  (check-pred bytes? (cdr (car (drawn f (area 0)))))
  (check-equal? started 2)
  (delete-directory/files (let-values ([(folder _n _d) (split-path mark)]) folder)))

(test-case "one that hangs, and one that answers what cannot be, are ended"
  (define f (file #:patience 2 '(page 10 10 (hang)) '(page 10 10 (lie)) '(page 10 10)))
  (void (pdf-file-open f))
  (check-equal? (map (lambda (r) (and (cdr r) #t)) (drawn f (area 0) (area 1) (area 2))) '(#f #f #t))
  (check-equal? started 3))

(test-case "what is no longer wanted is not drawn"
  (define f (file '(page 2000 2000)))
  (void (pdf-file-open f))
  (define drawn '())
  (define done (make-semaphore))
  (define (note a _p) (set! drawn (cons (pdf-area-x a) drawn)) (when (= (pdf-area-x a) 99) (semaphore-post done)))
  (pdf-file-draw! f (for/list ([i 50]) (pdf-area 0 1 i 0 1500 1500)) note)
  (pdf-file-draw! f (list (pdf-area 0 1 99 0 10 10)) note)
  (check-not-false (sync/timeout 60 done))
  (check-true (< (length drawn) 5)))

(test-case "a program that cannot be started"
  (define f (make-pdf-file #"" (lambda () (error "none"))))
  (check-equal? (pdf-file-open f) 'failed))
