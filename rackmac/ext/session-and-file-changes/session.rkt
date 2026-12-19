#lang racket/base
;; Session restore (#89, epic E3 "Never lose work"): the documents that were open when Rackmac
;; last closed, in tab order, each with where its cursor was and which tab was in front, written
;; to <config dir>/session.rktd (the same preference-file store as recents.rktd) and opened
;; again on the next launch. Documents that have never been saved are not part of it; they come
;; back through crash recovery (recovery.rkt) if they matter. A file that is gone is skipped
;; and said so once. The Restore Previous Session setting turns the whole thing off.
;;
;; Saving waits until launch has finished restoring (`session-ready`): the first hook run at
;; startup sees no documents at all, and must not overwrite the very list about to be read.
(require racket/class racket/list racket/path
         "../../hook.rkt" "../../editor.rkt" "../../settings.rkt" "../../platform.rkt" "../../store.rkt"
         (only-in "../../recovery.rkt" add-hooks-or-none!)   ; also instantiated first: recovery's launch functions come first
         (only-in "../../buffer-caret.rkt" buffer-selection-or-false text-model-document))
(provide save-session! load-session restore-session! restore-session-on-launch!
         enable-session-saving! (struct-out restored))

(define-setting restore-session
  #:contract boolean?
  #:default #t
  #:doc "Reopen the documents that were open, and where you were in each, when Rackmac starts."
  #:category "Files")

(define (session-file-path) (build-path (config-dir) "session.rktd"))

;; The Library folders as they are now (library/folders.rkt owns the setting; read by name so
;; this module does not depend on it).
(define (current-library-folders)
  ;; asked first: with Library left out the setting does not exist, and setting-ref would log "unknown setting"
  (define v (if (find-setting 'library-folders)
                (with-handlers ([exn:fail? (lambda (e) '())]) (setting-ref 'library-folders))
                '()))
  (if (and (list? v) (andmap string? v)) v '()))

;; ---- saving ---------------------------------------------------------------------------------

;; Plain data, as recents.rkt keeps it (put-preferences prints without print-struct):
;;   (list (list path-string cursor) ...), the active path or #f, the Library folders.
(define (documents-with-files)
  (for/list ([b (in-list (visible-buffers))]
             #:when (and (send b get-path) (not (messages-buffer? b)) (not (placeholder-buffer? b))))
    b))

(define (save-session!)
  (define bs (documents-with-files))
  ;; never ask for the current buffer of an empty window: that makes the hidden placeholder, whose
  ;; 'buffers-changed would land back here
  (define cur (and (pair? bs) (current-buffer)))
  (store-set! (session-file-path) 'session
              (list (for/list ([b (in-list bs)])
                      (list (path->string (send b get-path)) (caret-of b)))
                    (and (memq cur bs) (path->string (send cur get-path)))
                    (current-library-folders))))

;; (values entries active folders), tolerating anything unreadable by returning no session.
(define (load-session)
  (define v (store-ref (session-file-path) 'session #f))
  (cond
    [(and (list? v) (= (length v) 3)
          (list? (car v))
          (andmap (lambda (e) (and (list? e) (= (length e) 2) (string? (car e)) (exact-nonnegative-integer? (cadr e))))
                  (car v))
          (or (not (cadr v)) (string? (cadr v)))
          (list? (caddr v)) (andmap string? (caddr v)))
     (values (car v) (cadr v) (caddr v))]
    [else (values '() #f '())]))

;; ---- restoring ------------------------------------------------------------------------------

;; opened: the documents reopened, in order; missing: the paths (strings) that were not there;
;; folders-changed?: the Library folders differ from the ones the session was saved with.
(struct restored (opened missing folders-changed?) #:transparent)

;; The caret of any tab, and putting it back, through its document (buffer-caret.rkt); a tab a model
;; owns reads as 0 and keeps its own.
(define (caret-of b) (let ([sel (buffer-selection-or-false b)]) (if sel (car sel) 0)))
(define (restore-caret! b pos)
  (define d (text-model-document b))
  (when d (send d set-position (min pos (send d text-length)))))

(define (restore-session!)
  (define-values (entries active folders) (load-session))
  (define opened '())
  (define missing '())
  (for ([e (in-list entries)])
    (define p (string->path (car e)))
    (cond
      [(not (file-exists? p)) (set! missing (cons (car e) missing))]
      [else
       (with-handlers ([exn:fail? (lambda (x) (set! missing (cons (car e) missing)) (report-error! 'session x))])
         (define b (open-file! p))           ; #f: Rackmac can't open it (a binary file), and said so
         (when b
           (restore-caret! b (cadr e))
           (set! opened (cons b opened))))]))
  (set! opened (reverse opened))
  (define front (and active (for/first ([b (in-list opened)]
                                        #:when (equal? (path->string (send b get-path)) active))
                              b)))
  (when (or front (pair? opened)) (set-current-buffer! (or front (last opened))))
  (define changed? (not (equal? folders (current-library-folders))))
  (when (pair? missing)
    (message "~a from your last session could not be found: ~a~a"
             (if (= 1 (length missing)) "1 document" (format "~a documents" (length missing)))
             (string-append* (add-between (for/list ([m (in-list (reverse missing))])
                                            (path->string (file-name-from-path (string->path m))))
                                          ", "))
             (if changed? ". Your Library folders have changed since then." ".")))
  (restored opened (reverse missing) changed?))

(define (string-append* l) (apply string-append l))

;; Called once at startup, after crash recovery. Documents named on the command line mean "open
;; these", so they replace the session instead of joining it. Always turns saving on.
;; Only at the real launch: a re-run of the extension's launch functions (a reload, a late load, F6) finds
;; (launch-finished?) set by app.rkt's main and only turns saving on, so the last session is not restored twice.
(define (restore-session-on-launch! args)
  (when (and (not (launch-finished?)) (setting-ref 'restore-session) (null? args))
    (with-handlers ([exn:fail? (lambda (e) (report-error! 'session e))])
      (restore-session!)))
  (set! session-ready? #t))

;; ---- hooks ----------------------------------------------------------------------------------

(define session-ready? #f)
(define (on-session-changed . _)
  (when session-ready?
    (with-handlers ([exn:fail? (lambda (e) (report-error! 'session e))]) (save-session!))))

;; Launch points (fast-path rule 5): saving starts before the window; the restore follows recovery's offer (core
;; functions run first on a point).
(add-hook! 'launch-enable (lambda () (enable-session-saving!)))
(add-hook! 'launch-documents-opened (lambda (args) (restore-session-on-launch! args)))

(define (enable-session-saving!)
  (add-hooks-or-none! (list (list 'buffers-changed on-session-changed)
                            (list 'current-buffer-changed on-session-changed)
                            (list 'before-quit on-session-changed))))   ; the cursors as they are when Rackmac closes
