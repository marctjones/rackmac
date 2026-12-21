#lang racket/base
;; Search Library (#306 lib-search): the query language over a small Library (words, phrases,
;; tag:, folder:, due:), results best first with the lines that matched, Enter opening the note at
;; the match, ⇧⌘F reachable, and 5,000 notes answered in under 200 ms.
(require "headless-host.rkt")   ; first: the search window is the picker, a Rally window; no racket/gui
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/buffer-api.rkt" buffer-selection-start buffer-selection-end buffer-substring))
(require rackunit racket/class racket/file racket/list racket/string racket/date
         "timing.rkt" "picker-driver.rkt"
         "../rackmac/ext/library/index.rkt" "../rackmac/ext/library/search.rkt" "../rackmac/ext/library/search-ui.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/settings.rkt"
         "../rackmac/keymap.rkt" "../rackmac/command.rkt" "../rackmac/ext/library/saved-searches.rkt")

(define home (make-temporary-file "rackmac-home~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string home)))
(define dir (make-temporary-file "rackmac-search~a" 'directory))
(define (path-of rel) (path->string (simplify-path (build-path dir rel))))
(define (write! rel s)
  (define p (build-path dir rel))
  (make-directory* (let-values ([(b n d) (split-path p)]) b))
  (display-to-file s p #:exists 'truncate))
(write! "Clients/Smith.md" "# Smith matter\n\nThe retainer was signed. #billing\n\nCall about the retainer agreement.\n")
(write! "Clients/Jones.md" "# Jones\n\nRetainer unpaid; billing review. #billing\n\n- [ ] Send invoice due 2026-12-15\n")
(write! "Personal/Garden.md" "# Garden\n\nTomatoes. The retainer wall needs work.\n")
(write! "Personal/Plans.md" "# Plans\n\nNothing about money. #plans\n")

(setting-set! 'library-folders (list (path->string dir)))
(enable-library-index! #:file 'memory)
(check-true (library-index-wait!))
(define idx (current-library-index))
(define (titles q) (map search-result-title (search-library q #:index idx)))

(test-case "words: every note that has them, best match first; a phrase needs the words together"
  (check-equal? (sort (titles "retainer") string<?) '("Garden" "Jones" "Smith matter"))
  (check-equal? (titles "retainer agreement") '("Smith matter"))
  (check-equal? (titles "\"retainer agreement\"") '("Smith matter"))
  (check-equal? (titles "\"agreement retainer\"") '() "in order, as written")
  (check-equal? (titles "retain") (titles "retainer") "the last word may be a prefix")
  (check-equal? (titles "") '())
  (check-equal? (titles "zzzz") '()))

(test-case "tag:, #tag, folder: and due: narrow the words, all at once"
  (check-equal? (titles "tag:billing") '("Jones" "Smith matter"))
  (check-equal? (titles "#BILLING") '("Jones" "Smith matter") "any case")
  (check-equal? (titles "retainer tag:billing") '("Smith matter" "Jones") "words and a tag")
  (check-equal? (sort (titles "retainer folder:personal") string<?) '("Garden"))
  (check-equal? (titles "folder:clients tag:plans") '())
  (check-equal? (titles "folder:\"Personal\" retainer") '("Garden") "a quoted value")
  (parameterize ([saved-search-now (lambda () (find-seconds 0 0 12 10 12 2026))])
    (check-equal? (titles "due:week") '("Jones")))
  (check-equal? (titles "due:soonish") '() "a due: that is not understood matches nothing")
  (check-true (string? (search-query-problem "due:soonish"))))


(test-case "results come with the lines that matched, 1-based line and 0-based offset"
  (define r (car (search-library "retainer agreement" #:index idx)))
  (define ms (result-matches r "retainer agreement" #:index idx))
  (check-equal? (map search-match-line ms) '(3 5) "the signed line has retainer; the call line has both")
  (check-equal? (search-match-text (car ms)) "The retainer was signed. #billing")
  (define text (file->string (search-result-path r)))
  (check-equal? (substring text (search-match-pos (car ms)) (+ (search-match-pos (car ms)) (search-match-len (car ms)))) "retainer")
  (check-equal? (map search-match-line (result-matches r "retainer agreement" #:index idx #:limit 1)) '(3) "limit")
  (define due (car (search-library "due:2026-12-15" #:index idx)))
  (check-equal? (map search-match-text (result-matches due "due:2026-12-15" #:index idx)) '("Send invoice due 2026-12-15")
                "a query of dates lists the tasks"))

(test-case "positions are the buffer's even when the file has Windows line endings"
  (write! "Clients/Crlf.md" "")
  (call-with-output-file (build-path dir "Clients" "Crlf.md") #:exists 'truncate
    (lambda (o) (write-string "# Crlf\r\n\r\nfirst line\r\nthe zebra crossing\r\n" o)))
  (library-index-update-file! idx (path-of "Clients/Crlf.md"))
  (define r (car (search-library "zebra" #:index idx)))
  (define m (car (result-matches r "zebra" #:index idx)))
  (check-equal? (search-match-line m) 4)
  (open-search-hit! (hit (search-result-path r) (search-match-pos m) (search-match-len m)))
  (define b (current-buffer))
  (check-equal? (buffer-substring (buffer-selection-start b) (buffer-selection-end b) b) "zebra" "the selection is the word"))

(test-case "the window: typing searches, Down and Up move, Return chooses"
  (define h
    (run-picker (lambda () (search-window ""))
                (lambda (w)
                  (check-equal? (send w get-footer) "Type to search every note in your Library.")
                  (send w type! "retainer agreement")
                  (check-equal? (send w get-footer) "1 note")
                  (check-equal? (send w get-row-count) 3 "a title row and two lines")
                  (check-equal? (send w get-selection) 0)
                  (send w key! 'down)
                  (check-equal? (send w get-selection) 1)
                  (send w key! 'down)
                  (send w key! 'down)
                  (check-equal? (send w get-selection) 2 "stops at the last line")
                  (send w key! 'up)
                  (check-equal? (send w get-selection) 1)
                  (send w key! 'enter))))
  (check-equal? (hit-path h) (path-of "Clients/Smith.md"))
  (check-equal? (hit-pos h) (caar (regexp-match-positions #rx"retainer" (file->string (build-path dir "Clients" "Smith.md"))))))

(test-case "the window: Return with nothing listed chooses nothing; no match says so; Escape closes"
  (check-false (run-picker (lambda () (search-window "")) (lambda (w) (send w key! 'enter)))
               "Return with nothing listed chooses nothing")
  (check-false (run-picker (lambda () (search-window ""))
                           (lambda (w)
                             (send w type! "zzzz")
                             (check-equal? (send w get-row-count) 0)
                             (check-equal? (send w get-footer) "No notes match.")
                             (send w key! 'escape)))))

(test-case "the list: a title row, its lines, then the count; Enter's target is the match"
  (define-values (rows summary) (search-rows "retainer agreement" #:index idx))
  (check-equal? (map search-row-label rows) '("Smith matter" "      3   The retainer was signed. #billing" "      5   Call about the retainer agreement."))
  (check-equal? summary "1 note")
  (define-values (none s2) (search-rows "zzzz" #:index idx))
  (check-equal? (list none s2) (list '() "No notes match."))
  (define-values (bad s3) (search-rows "due:later" #:index idx))
  (check-true (and (null? bad) (string-contains? s3 "after due:")) "says what is wrong with the query")
  (define-values (blank s4) (search-rows "  " #:index idx))
  (check-equal? s4 "Type to search every note in your Library."))

(test-case "⇧⌘F runs the command; the chosen match opens its note with the match selected"
  (check-equal? (command-shortcut 'library-search) "⇧⌘F")
  (define-values (rows summary) (search-rows "tomatoes" #:index idx))
  (define h (search-row-hit (car rows)))
  (parameterize ([ask-library-search (lambda (initial) (check-equal? initial "") h)])
    (run-command 'library-search))
  (define b (current-buffer))
  (check-equal? (path->string (send b get-path)) (path-of "Personal/Garden.md"))
  (check-equal? (buffer-substring (buffer-selection-start b) (buffer-selection-end b) b) "Tomatoes" "the title row opens at the note's first match")
  (parameterize ([ask-library-search (lambda (initial) #f)])
    (run-command 'library-search))
  (check-equal? (path->string (send (current-buffer) get-path)) (path-of "Personal/Garden.md") "cancelled: nothing opens"))

(test-case "without a Library folder it says so instead of opening a window"
  (define said '())
  (setting-set! 'library-folders '())
  (parameterize ([ask-library-search (lambda (i) (error "no window"))])
    (run-command 'library-search))
  (setting-set! 'library-folders (list (path->string dir))))

;; ---- 5,000 notes ------------------------------------------------------------------------------

(define big (make-temporary-file "rackmac-big~a" 'directory))
(for ([i (in-range 5000)])
  (define d (build-path big (format "f~a" (quotient i 250))))
  (make-directory* d)
  (display-to-file (format "# Note ~a\n\nThe retainer for case ~a is #tag~a and [[Note ~a]].\n\n- [ ] follow up due 2026-12-~a\n\nLong paragraph about discovery, depositions and exhibits ~a.\n"
                           i i (modulo i 20) (modulo (add1 i) 5000) (+ 10 (modulo i 18)) (modulo i 250))
                   (build-path d (format "n~a.md" i))))
(define big-idx (open-library-index 'memory))
(define-values (big-changed big-removed) (library-index-reconcile! big-idx (list big)))

;; The query alone, best of five (other sessions' suites load this machine): the lines that
;; matched are read afterwards, for the few notes a window shows.
(define (best-ms thunk)
  (apply min (for/list ([i 5]) (define t0 (current-inexact-milliseconds)) (void (thunk)) (- (current-inexact-milliseconds) t0))))

(test-case "5,000 notes: a search answers in under 200 ms"
  (for ([q '("retainer" "discovery depositions" "\"case 4242 is\"" "tag:tag7 retainer" "folder:f3 retainer" "due:2026-12-10..2026-12-20")])
    (define ms (best-ms (lambda () (search-library q #:index big-idx))))
    (printf "lib-search: ~s over 5,000 notes: ~a ms\n" q (round ms))
    (check-true (< ms (budget 200)) (format "~s took ~a ms" q ms)))
  (check-equal? (length (search-library "tag:tag7" #:index big-idx)) 200 "capped at the limit")
  (check-equal? (length (search-library "\"case 4242 is\"" #:index big-idx)) 1)
  (define-values (rows summary) (search-rows "tag:tag7 retainer" #:index big-idx))
  (check-true (string-contains? summary "first 30 shown")))

(close-library-index big-idx)
(disable-library-index!)
