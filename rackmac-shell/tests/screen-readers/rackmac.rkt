#lang racket/base
;; Rackmac as a person starts it, with one document, read by a screen reader that runs already (orca.sh, voiceover.sh and nvda.ps1 start it): presses
;; the keys of steps.rkt and writes what the reader says after each. It is no test by itself: somebody reads what was said.
;;   racket rackmac.rkt READER HEARD OUT DOCUMENT      reader: orca, voiceover or nvda; heard: the file in which what is spoken arrives
(module+ main
  (require "../real-window/only-on-github.rkt" (only-in "../real-window/person.rkt" person) racket/file racket/list racket/runtime-path racket/string (only-in racket/system system*)
           (only-in "../../../rally/rally/platform/paths.rkt" app-dirs-data) (only-in "../../../rally/rally/main.rkt" call-now)
           "../../parts.rkt" (only-in "../../window.rkt" open-shell!) "../real-window/documents.rkt" "../real-window/hands.rkt" "steps.rkt")
  (define-runtime-path main.rkt "../../main.rkt")
  (define-values (reader heard out document) (apply values (vector->list (current-command-line-arguments))))
  (define its (hash-ref steps (string->symbol document)))

  ;; ---- what was said, from the beginning, a list of phrases
  (define (log) (if (file-exists? heard) (bytes->string/utf-8 (file->bytes heard) #\?) ""))
  (define (said)
    (case reader
      [("orca") (regexp-match* #px"(?m:SPEECH OUTPUT: '(.*?)' (?:\\{|$))" (log) #:match-select cadr)]
      [("voiceover") (filter non-empty-string? (map string-trim (string-split (log) "\n")))]      ; voiceover.sh writes a line for each new last phrase
      ;; NVDA's log says "Speaking [...]": texts, and commands to the voice, which are left out
      [else (for/list ([l (in-list (regexp-match* #px"(?m:^Speaking (\\[.*\\])\r?$)" (log) #:match-select cadr))])
              (string-join (map (lambda (m) (or (second m) (third m)))
                                (regexp-match* #px"'((?:[^'\\\\]|\\\\.)*)'|\"((?:[^\"\\\\]|\\\\.)*)\"" l #:match-select values))
                           " | "))]))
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
  (define (system-events! . what)
    (void (system* "/usr/bin/osascript" "-e" (format "tell application \"System Events\" to ~a" (string-append* what)))))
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
