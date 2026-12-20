#lang racket/base
;; The Library's three enables are launch functions (fast path rule 5, Library's cut 4a), not direct calls in
;; app.rkt's main: recents tracking, the folder watchers and the index start when the real launch runs
;; 'launch-enable, and not before. Tests run no launch point, so this runs it by hand.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; before any rackmac module: settings are read while they load
(require rackunit racket/file racket/class
         "../rackmac/ext/library/recents.rkt" "../rackmac/ext/library/watch.rkt" "../rackmac/ext/library/index.rkt"
         "../rackmac/ext/library/folders.rkt"                   ; defines the library-folders setting
         "../rackmac/editor.rkt" "../rackmac/hook.rkt" "../rackmac/settings.rkt" "../rackmac/owner.rkt")

(define dir (make-temporary-directory "rackmac-lib-launch~a"))
(define lib (build-path dir "notes"))
(make-directory* lib)
(define (note name)
  (define p (build-path lib name))
  (display-to-file "# Title\n\nwords\n" p #:exists 'truncate)
  p)
(define (open-and-close! p) (define b (open-file! p)) (send b set-modified #f) (kill-buffer! b))
(setting-set! 'library-folders (list (path->string lib)))

(test-case "before the launch, nothing is tracked, watched or indexed"
  (define p (note "before.md"))
  (open-and-close! p)
  (check-false (find-recent p) "no recents tracking before 'launch-enable")
  (check-equal? (library-watched-folders) '() "no watcher before 'launch-enable")
  (check-false (current-library-index) "no index before 'launch-enable"))

(test-case "'launch-enable turns on recents tracking, the folder watchers and the index"
  (run-hook 'launch-enable)
  (define p (note "after.md"))
  (open-and-close! p)
  (check-not-false (find-recent p) "an opened file is a recent")
  (check-equal? (library-watched-folders) (list (path->string (simplify-path lib))) "the Library folder is watched")
  (check-not-false (current-library-index) "the index is open")
  (library-index-wait!)
  (check-true (library-index-ready?) "the index's first pass finished"))

(test-case "run as an extension's launch functions, unloading it stops tracking, the watchers and the index (4c)"
  ;; As hook.rkt's run-launch-entry runs an extension's launch functions: with its extension current. Until Library's
  ;; move its entries are the core's (a launch point runs each entry as its own extension, here #f), so the three
  ;; enables are called directly. The index's worker must be stopped by an undo, not killed by the custodian (a killed
  ;; worker can leave the database locked).
  (disable-library-index!)
  (disable-library-watching!)
  (define e (make-extension "library-launch-test"))
  (parameterize ([current-extension e])
    (enable-recent-tracking!)
    (enable-library-watching!)
    (enable-library-index!))
  (check-not-false (current-library-index) "enabled again under the extension")
  (check-not-false (pair? (library-watched-folders)) "watching again under the extension")
  (unload-extension! e)
  (check-false (current-library-index) "unloading closed the index")
  (check-equal? (library-watched-folders) '() "unloading stopped every watcher")
  (define p (note "unloaded.md"))
  (open-and-close! p)
  (check-false (find-recent p) "unloading took recents tracking off"))
