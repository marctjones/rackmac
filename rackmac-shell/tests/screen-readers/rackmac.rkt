#lang racket/base
;; Rackmac as a person starts it, with one document, read by a screen reader that runs already (orca.sh, voiceover.sh and nvda.ps1 start it): presses
;; the keys of steps.rkt and writes what the reader says after each. It is no test by itself: somebody reads what was said.
;;   racket rackmac.rkt READER HEARD OUT DOCUMENT      reader: orca, voiceover or nvda; heard: the file in which what is spoken arrives
(module+ main
  (require "../real-window/only-on-github.rkt" (only-in "../real-window/person.rkt" person) racket/list racket/match racket/runtime-path racket/string
           (only-in "../../../rally/rally/platform/paths.rkt" app-dirs-data) (only-in "../../../rally/rally/main.rkt" call-now)
           "../../parts.rkt" (only-in "../../window.rkt" open-shell!) "../real-window/asker.rkt" "../real-window/documents.rkt" "../real-window/hands.rkt" "steps.rkt")
  (define-runtime-path main.rkt "../../main.rkt")
  (define-values (reader heard out document) (apply values (vector->list (current-command-line-arguments))))
  (define its (hash-ref steps (string->symbol document)))

  ;; ---- what was said, from the beginning, a list of phrases. The log grows by megabytes, so only what is new in it is read
  (define phrases '())         ; the newest first
  (define-values (place rest) (values 0 ""))
  (define phrase
    (case reader
      [("orca") #px"SPEECH OUTPUT: '(.*?)' (?:\\{|\n)"]          ; it may have several lines
      [("voiceover") #px"([^\n]+)\n"]                         ; voiceover.sh writes a line for each new last phrase
      [else #px"Speaking (\\[[^\n]*\\])\r?\n"]))             ; NVDA's log
  ;; NVDA says texts, and commands to the voice, which are left out
  (define (texts s)
    (cond [(equal? reader "nvda")
           (string-join (map (lambda (m) (or (second m) (third m))) (regexp-match* #px"'((?:[^'\\\\]|\\\\.)*)'|\"((?:[^\"\\\\]|\\\\.)*)\"" s #:match-select values)) " | ")]
          [else (string-trim s)]))
  (define (said)
    (when (file-exists? heard)
      (define new (call-with-input-file heard (lambda (in) (file-position in place) (let ([b (read-bytes (max 1 (- (file-size heard) place)) in)]) (if (eof-object? b) #"" b)))))
      (define whole (let ([ends (regexp-match-positions #rx#".*\n" new)]) (if ends (cdar ends) 0)))     ; no half a line, nor half a letter
      (set! place (+ place whole))
      (let loop ([text (string-append rest (bytes->string/utf-8 (subbytes new 0 whole) #\?))])
        (match (regexp-match-positions phrase text)
          [(list (cons _ end) (cons a b)) (set! phrases (cons (texts (substring text a b)) phrases)) (loop (substring text end))]
          [_ (set! rest (match (regexp-match-positions #rx"SPEECH OUTPUT: '" text) [(list (cons from _)) (substring text from)] [_ ""]))])))
    (reverse phrases))
  ;; Until nothing new was said for so many seconds.
  (define (quiet! seconds most)
    (define end (+ (current-inexact-monotonic-milliseconds) (* 1000 most)))
    (let loop ([n (length (said))] [since (current-inexact-monotonic-milliseconds)])
      (sleep 0.1)
      (define now (current-inexact-monotonic-milliseconds))
      (define m (length (said)))
      (cond [(> now end) (void)]
            [(> m n) (loop m now)]
            [(< (- now since) (* 1000 seconds)) (loop m since)])))
  (define (write! what phrases)
    (define text (string-append what "\n" (string-append* (for/list ([p (in-list phrases)]) (format "    ~a\n" p)))))
    (call-with-output-file out #:exists 'append (lambda (o) (write-string text o)))
    (write-string text)
    (flush-output))

  ;; ---- the keys. VoiceOver is told of the system's own keys only, so there the system presses them and not AppKit's queue.
  (define codes (hasheq 'enter 36 'escape 53 'tab 48 'left 123 'right 124 'up 126 'down 125 'home 115 'end 119 'f6 97))
  ;; voiceover.sh presses them, in the order of their numbers, which go on from one document to the next.
  (define (system-events! . what)
    (define presses (getenv "RACKMAC_PRESSES"))
    (define n (for/first ([n (in-naturals)] #:unless (file-exists? (build-path presses (format "~a.scpt" n)))) n))
    (define made (build-path presses "next"))
    (call-with-output-file made (lambda (o) (write-string (format "tell application \"System Events\" to ~a\n" (string-append* what)) o)))
    (rename-file-or-directory made (build-path presses (format "~a.scpt" n)))
    (define done (build-path presses (format "~a.done" n)))
    (let loop ([tries 600])
      (cond [(file-exists? done) (void)]
            [(zero? tries) (error 'system-events! "it was not pressed: ~a" (string-append* what))]
            [else (sleep 0.05) (loop (sub1 tries))])))
  (define (press! key)
    (define-values (k mods) (if (pair? key) (values (last key) (drop-right key 1)) (values key '())))
    (define typed? (and (string? k) (> (string-length k) 1)))
    (cond [(and (equal? reader "voiceover") typed?) (system-events! (format "keystroke ~s" k))]
          [(equal? reader "voiceover")
           ;; a Mac has other keys for the ends of a line and of a text
           (define-values (its-k its-mods)
             (case k [(home) (if (memq 'command mods) (values 'up mods) (values 'left (cons 'command mods)))]
                     [(end) (if (memq 'command mods) (values 'down mods) (values 'right (cons 'command mods)))]
                     [else (values k mods)]))
           (system-events! (if (string? its-k) (format "keystroke ~s" its-k) (format "key code ~a" (hash-ref codes its-k)))
                           (if (null? its-mods) ""
                               (format " using {~a}" (string-join (for/list ([m (in-list its-mods)]) (format "~a down" (if (eq? m 'alt) 'option m))) ", "))))]
          [typed? (type! k)]
          [else (key! k #:mods mods)]))

  (define (read-it!)
    (define mark (build-path (app-dirs-data (folders)) "starting"))
    (define (wait ok?) (let loop ([tries 2400]) (unless (or (ok?) (zero? tries)) (sleep 0.1) (loop (sub1 tries)))))
    (define before (length (said)))
    (wait (lambda () (file-exists? mark)))
    (wait (lambda () (not (file-exists? mark))))
    (if (equal? reader "voiceover")
        (system-events! "set frontmost of (first process whose unix id is " (number->string (getpid)) ") to true")
        (front! (call-now open-shell!)))
    (when (equal? document "permission") (call-now make-asker!))
    (quiet! 3 20)
    (write! (format "\n==== ~a\nIt opens" (car its)) (drop (said) before))
    (for ([step (in-list (cdr its))])
      (define before (length (said)))
      (for ([k (in-list (cdr step))]) (press! k) (quiet! 0.6 4))
      (quiet! 1 12)
      (write! (format "~a  [~a]" (car step) (string-join (for/list ([k (in-list (cdr step))]) (format "~a" k)) " ")) (drop (said) before)))
    (exit 0))
  (define (getpid) ((dynamic-require 'racket/os 'getpid)))

  (define documents (build-path person "documents"))
  (define path (findf (lambda (p) (string-suffix? (path->string p) (car its))) (write-documents! documents)))
  (void (thread (lambda () (with-handlers ([void (lambda (e) (write! (format "FAILED: ~a" (if (exn? e) (exn-message e) e)) '()) (exit 1))]) (read-it!)))))
  (parameterize ([current-command-line-arguments (vector (path->string path))])
    (dynamic-require `(submod ,(simplify-path main.rkt) main) #f)))
