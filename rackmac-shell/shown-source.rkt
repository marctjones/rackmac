#lang racket/base
;; Programs that are shown to be read and are not the person's to change: those of libraries, and of the parts that Rackmac is made of. Each opens once.
(require racket/contract/base racket/file racket/path
         (only-in "../rally/rally/main.rkt" signal-peek) (only-in "../rally/rally/editor.rkt" selection-single)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-sheets/encoding.rkt" utf-8->text) "files.rkt" "start.rkt" "window.rkt" "workspace.rkt")
(provide
 (contract-out
  [path-shown (-> view-id? (or/c #f path?))]                          ; the file whose text the view shows, the person's own or one of these
  [shown-to-read? (-> view-id? boolean?)]                             ; it is one of these
  [source-view! (->* (path?) (string?) (or/c #f view-id?))]           ; opens it, without showing it; the text when that was read already
  ;; Shows it with the text from one place to the other selected.
  [show-source-at! (-> path? exact-nonnegative-integer? exact-nonnegative-integer? void?)]
  [shipped-module (-> path? (or/c #f (cons/c symbol? string?)))]))    ; for a module of one of Rackmac's own parts: the part and the module's name

;; view -> its file. Only the window's thread changes it.
(define shown (hasheqv))
(define (path-shown view)
  (define record (view-record (signal-peek workspace-signal) view))
  (define source (and record (document-record-source record)))
  (if (path? source) source (hash-ref shown view #f)))
(define (shown-to-read? view) (hash-has-key? shown view))

(define (source-view! path [text (utf-8->text (file->bytes path))])
  (define w (signal-peek workspace-signal))
  (set! shown (for/hasheqv ([(v p) (in-hash shown)] #:when (view-record w v)) (values v p)))
  (or (for/first ([(v p) (in-hash shown)] #:when (equal? p path)) v)
      (let ([view (open-copy! (path->string (file-name-from-path path)) (string->bytes/utf-8 text) #:to-read? #t)])
        (when view (set! shown (hash-set shown view path)))
        view)))
(define (show-source-at! path from to)
  (define view (source-view! path))
  (when view
    (show-view! view)
    (update-view! view #:selection (selection-single from to)))
  (void (open-shell!)))

(define (shipped-module path)
  (define-values (folder name _dir?) (split-path path))
  (define-values (above id _dir2?) (if (path? folder) (split-path folder) (values #f #f #f)))
  (and (path? above) (path? id) (equal? (path->directory-path above) (path->directory-path shipped-folder)) (path-has-extension? name #".rkt")
       (cons (string->symbol (path->string id)) (path->string name))))
