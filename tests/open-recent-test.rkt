#lang racket/base
;; File > Open Recent… (#275): the recent-files store (#274) as the choice the palette asks for, most
;; recent first, files gone from disk left out, two files of one name told apart by their folder; the
;; command opens the chosen file; Clear Recent Files empties the store; both are disabled with nothing
;; to show. (A submenu waits for Rally's menu bar to have them: rally#79, tech-debt rackmac#797.)
(require "headless-host.rkt")   ; first: Rally's host is the headless one; no racket/gui
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/file
         "../rackmac/ext/base/commands.rkt"
         (only-in "../rackmac/command.rkt" run-command find-command command-enabled?)
         (only-in "../rackmac/editor.rkt" current-buffer)
         "../rackmac/ext/library/recents.rkt" "../rackmac/ext/library/open-recent.rkt")

(define dir (make-temporary-file "rackmac-openrecent~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define (labels) (map car (open-recent-items)))
(define (enabled? name) (command-enabled? (find-command name)))

(define (touch! name)
  (define p (build-path dir name))
  (display-to-file (symbol->string (gensym)) p #:exists 'truncate)
  (record-recent-open! (path->string p) 0)
  p)

(test-case "an empty store offers nothing, and both commands are disabled"
  (clear-recent-files!)
  (check-equal? (labels) '())
  (check-false (enabled? 'open-recent))
  (check-false (enabled? 'clear-recent-files-command)))

(test-case "it lists recent files, most recent first, each with its folder and path"
  (clear-recent-files!)
  (define a (touch! "a.md"))
  (define b (touch! "b.md"))
  (check-equal? (labels) '("b.md" "a.md"))
  (check-equal? (caddr (car (open-recent-items))) (path->string b))
  (check-true (enabled? 'open-recent)))

(test-case "a file gone from disk is left out"
  (clear-recent-files!)
  (define gone (touch! "gone.md"))
  (touch! "here.md")
  (delete-file gone)
  (check-equal? (labels) '("here.md")))

(test-case "Open Recent opens the chosen file"
  (clear-recent-files!)
  (define p (touch! "click.md"))
  (run-command 'open-recent (path->string p))
  (check-equal? (send (current-buffer) get-name) "click.md"))

(test-case "Clear Recent Files empties the store"
  (clear-recent-files!)
  (touch! "c.md")
  (run-command 'clear-recent-files-command)
  (check-equal? (labels) '())
  (check-false (enabled? 'open-recent)))

(test-case "two recent files with the same name are disambiguated by their folder"
  (clear-recent-files!)
  (make-directory* (build-path dir "one"))
  (make-directory* (build-path dir "two"))
  (touch! "one/Notes.md")
  (touch! "two/Notes.md")
  (check-equal? (labels) (list "Notes.md  (two)" "Notes.md  (one)")))
