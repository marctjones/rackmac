#lang racket/base
;; Help with names while a person writes a Racket program or a part (rackmac #681, #683): the names that fit are offered while they type; Show Documentation says how the
;; name at the caret is used and what it does; and Show Definition goes to where it is defined. The names are those that the forms round the caret bind, those that the
;; file defines, and those of its language and of what it requires, a library or a file beside it.
;;
;; Everything is read and nothing is run: the files as text (rackmac-code/racket-text.rkt), and the libraries from what Rackmac knows of them (names/known.rkt).
(require racket/contract/base racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" button call-soon column open-window row scroll-area signal signal-peek signal-set! signal-view text window-close! window-closed? window-to-front! window?)
         (only-in "../rally/rally/editor.rkt" rope->string rope-length sel-range-head selection-main selection-single text-document text-style text-view)
         (only-in "../rally/rally/platform/files.rkt" cloud-only?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" file-that-defines) (only-in "../rackmac-kernel/part/text.rkt" document-text [document? text?])
         (only-in "../rackmac-sheets/encoding.rkt" utf-8->text)
         "code-language.rkt" (only-in "completing.rkt") "entries.rkt" "files.rkt" "jumps.rkt" "late.rkt" "look.rkt" (only-in "menus.rkt") "names/known.rkt" "parts.rkt" "shown-source.rkt" "start.rkt" "stop.rkt" "window.rkt" "workspace.rkt")
(require-late "../rackmac-code/racket-text.rkt"
              defined-names definition-from definition-header definition-name definition-to definition-words definitions import-module import-names imports name-at name-use-from
              name-use-name name-use-to names-around provided-names)
(provide show-documentation show-definition
         (contract-out
          ;; What the name at a place of a view's text is, or #f.
          ;; place: 'here in this text, the path of another file, or the name of a library. its-name: what it is called there. range: from and to in this text, or #f.
          [struct meaning ([name string?] [place (or/c 'here path? symbol?)] [its-name string?] [range (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]
                           [use string?] [words string?])]
          [meaning-at (-> view-id? string? exact-nonnegative-integer? (or/c #f meaning?))]
          [documentation-window (-> (or/c #f window?))]))

(define here (in-kind 'code))
(define longest-text 1000000)      ; characters; in a longer text no name is looked for

(define (racket-record view)
  (define record (view-record (signal-peek workspace-signal) view))
  (and record (text? (document-record-value record)) (eq? (language-of record) 'racket) record))

;; ---- the files round this one -----------------------------------------------------------------------

;; The file that a program names, or #f. Only one below or beside the program's folder, by names of plain letters: what a file says must not make Rackmac
;; ask another computer for something.
(define (file-named said path)
  (and path (regexp-match? #px"^(?:[.][.]/)*(?:[\\w-][\\w.-]*/)*[\\w-][\\w.+-]*[.]rkt$" said)
       (let ([file (simplify-path (apply build-path (path-only path) (map (lambda (s) (if (string=? s "..") 'up s)) (string-split said "/"))))])
         (and (file-exists? file) (not (cloud-only? file)) (<= (file-size file) longest-text) file))))
;; As it is in the window, or else on the disk.
(define (text-of-file file)
  (define open (for/first ([d (in-hash-values (workspace-documents (signal-peek workspace-signal)))] #:when (and (equal? (document-record-source d) file) (text? (document-record-value d)))) d))
  (if open
      (rope->string (document-text (document-record-value open)))
      (with-handlers ([exn:fail? (lambda (_) "")]) (utf-8->text (file->bytes file)))))
;; What a file provides, kept for as long as the file stays as it was. An immutable hash, since whoever asks while a person types can be stopped at any moment.
(define provided (hash))
(define (names-in-file file)
  (define words (text-of-file file))
  (define had (hash-ref provided file #f))
  (cond [(and had (string=? (car had) words)) (cdr had)]
        [else (define names (provided-names words)) (set! provided (hash-set provided file (cons words names))) names]))

;; For a file with the person's version of a definition of Rackmac's own (own-definitions.rkt), the module that it goes into; else #f. Kept for as long as the
;; manifest beside it stays as it was, as above.
(define modules (hash))
(define (module-round file)
  (define folder (and file (part-of-file file)))
  (define manifest (and folder (build-path folder "part.rktd")))
  (define written (and manifest (file-or-directory-modify-seconds manifest #f (lambda () #f))))
  (define had (hash-ref modules file #f))
  (cond [(not written) #f]
        [(and had (eqv? (car had) written)) (cdr had)]
        [else
         (define its (with-handlers ([exn:fail? (lambda (_) #f)]) (patches-of folder)))
         (define name (path->string (file-name-from-path file)))
         (define p (and its (findf (lambda (p) (string=? (patch-file p) name)) (map car (cdr its)))))
         (define module (and p (build-path shipped-folder (symbol->string (car its)) (patch-module p))))
         (set! modules (hash-set modules file (cons written module)))
         module]))

;; What the text gets from elsewhere: (list place name-here name-there ...) for each thing it requires, the language last, since what is required goes before it.
;; What goes into a module of Rackmac's own has all names of that.
(define (imported text path)
  (define round (module-round path))
  (define its (required text path))
  (cond [round (define words (text-of-file round))
               (append its (list (cons round (map (lambda (n) (cons (name-use-name n) (name-use-name n))) (defined-names words)))) (required words round))]
        [else its]))
(define (required text path)
  (define all (imports text))
  (for*/list ([i (in-list (if (pair? all) (append (rest all) (list (first all))) '()))]
              [place (in-value (if (symbol? (import-module i)) (import-module i) (file-named (import-module i) path)))] #:when place)
    (cons place ((import-names i) (if (symbol? place) (library-names place) (names-in-file place))))))

;; ---- what is offered --------------------------------------------------------------------------------

(define most 60)
;; before: what is before the caret, or the end of it. It is asked after each letter, so what can say no at once comes first.
(define (offered view before rope at)
  (define m (regexp-match-positions #px"[^\\s()\\[\\]{}\"',`;|#]{2,}$" before))
  (define typed (and m (substring before (caar m))))
  (and typed (not (char-numeric? (string-ref typed 0))) (<= (rope-length rope) longest-text) (racket-record view)
       (let* ([text (rope->string rope)] [use (name-at text at)])
         (and use (= (name-use-to use) at) (string=? (name-use-name use) typed)
              (let ([found (fitting typed text at (path-shown view))]) (and found (cons (caar m) found)))))))

;; A word that is a name already offers nothing, so that Return after it begins a line. Nor does a name that is being given.
(define (fitting typed text at path)
  (define-values (round own) (values (names-around text at) (defined-names text)))
  (define given? (or (for/or ([n (in-list round)]) (= (name-use-to n) at)) (for/or ([n (in-list own)]) (= (name-use-to n) at))))
  (define all
    (if given? '()
        (append (map (lambda (n) (cons (name-use-name n) "here")) round) (map (lambda (n) (cons (name-use-name n) "this file")) own)
                (append* (for/list ([i (in-list (imported text path))])
                           (define from (if (symbol? (car i)) (symbol->string (car i)) (path->string (file-name-from-path (car i)))))
                           (map (lambda (n) (cons (car n) from)) (cdr i)))))))
  (define inside (string-append "-" typed))
  (define-values (first-ones others)
    (for/fold ([a '()] [b '()]) ([n (in-list all)])
      (cond [(string-prefix? (car n) typed) (values (cons n a) b)] [(string-contains? (car n) inside) (values a (cons n b))] [else (values a b)])))
  (define (in-order l) (sort (remove-duplicates (reverse l) string=? #:key car) shorter? #:key car))
  (define found (append (in-order first-ones) (in-order others)))
  (and (pair? found) (not (string=? (car (first found)) typed))
       (for/list ([n (in-list (remove-duplicates found string=? #:key car))] [_ (in-range most)]) (cons (format "~a  \u2013 ~a" (car n) (cdr n)) (car n)))))
(define (shorter? a b) (or (< (string-length a) (string-length b)) (and (= (string-length a) (string-length b)) (string<? a b))))
(void (register! 'text-completions 'racket-names offered #:scope here))

;; ---- what a name is ---------------------------------------------------------------------------------

(struct meaning (name place its-name range use words) #:transparent)

(define (meaning-at view text at)
  (define use (name-at text at))
  (define name (and use (name-use-name use)))
  (define round (and use (findf (lambda (n) (string=? (name-use-name n) name)) (names-around text at))))
  (define own (and use (findf (lambda (d) (string=? (definition-name d) name)) (definitions text))))
  (cond
    [(not use) #f]
    [(and round (not (and own (= (definition-from own) (name-use-from round))))) (meaning name 'here name (cons (name-use-from round) (name-use-to round)) name "It is bound by a form round this place.")]
    [own (meaning name 'here name (cons (definition-from own) (definition-to own)) (definition-header own) (or (definition-words own) ""))]
    [else (for*/first ([i (in-list (imported text (path-shown view)))] [n (in-value (assoc name (cdr i)))] #:when n) (from-elsewhere name (car i) (cdr n)))]))

;; What the manuals say; or else the definition itself with the comment above it.
(define (from-elsewhere name place its-name)
  (define entry (and (symbol? place) (name-entry place its-name)))
  (define-values (use words)
    (cond [entry (values (car entry) (cdr entry))]
          [else (define source (source-of place its-name))
                (define its (and source (definition-in (text-of-file (car source)) (cdr source))))
                (if its (values (definition-header its) (or (definition-words its) "")) (values its-name ""))]))
  (meaning name place its-name #f use words))
(define (definition-in text name) (findf (lambda (d) (string=? (definition-name d) name)) (definitions text)))
;; The file that has the definition, and the name there; or #f.
(define (source-of place its-name)
  (cond [(path? place) (cons place its-name)]
        [else (define its (file-that-defines place (string->symbol its-name)))
              (and its (file-exists? (car its)) (cons (car its) (symbol->string (cdr its))))]))

(define (caret-in ctx)
  (define its (view-of (context-workspace ctx) (context-view ctx)))
  (define selection (and its (view-state-selection its)))
  (if selection (sel-range-head (selection-main selection)) 0))
(define (racket-here? ctx) (and (context-view ctx) (racket-record (context-view ctx)) #t))
(define (meaning-here ctx)
  (define text (rope->string (document-text (context-value ctx))))
  (when (> (string-length text) longest-text) (raise-user-error "This file is too long for Rackmac to look for names in it."))
  (define at (min (caret-in ctx) (string-length text)))
  (define use (name-at text at))
  (unless use (raise-user-error "There is no name at the caret."))
  (or (meaning-at (context-view ctx) text at)
      (raise-user-error (format "\u201C~a\u201D is not defined in this file, and Rackmac found it in nothing that the file requires." (name-use-name use)))))

;; ---- Show Definition --------------------------------------------------------------------------------

(define-command (show-definition)
  #:title "Show De&finition" #:repeatable? #f #:applies racket-here? #:scope here
  #:help "Goes to where the name at the caret is defined: in this file, in a file that it requires, or in the source of a library, which opens to be read. Go Back returns."
  (let ([m (meaning-here ctx)] [view (context-view ctx)]) (go-to-definition! view m)))

(define (go-to-definition! view m)
  (define place (meaning-place m))
  (define source (and (not (eq? place 'here)) (source-of place (meaning-its-name m))))
  (unless (or (eq? place 'here) source)
    (raise-user-error (format "\u201C~a\u201D of ~a is part of Racket itself, or its source is not on this computer. Show Documentation says how it is used." (meaning-name m) place)))
  ;; read here, and not on the window's thread
  (define text (and source (text-of-file (car source))))
  (define at (if source (place-in text (cdr source)) (place-here view m)))
  (call-soon
   (lambda ()
     (leaving!)
     (define its (cond [(not source) view]
                       ;; a library's is not the person's to change, and neither is what it requires
                       [(or (symbol? place) (shown-to-read? view) (shipped-module (car source))) (source-view! (car source) text)]
                       [else (open-file! (car source))]))
     (when its
       (show-view! its)
       (update-view! its #:selection (selection-single (car at) (cdr at)))))))
;; The text may be another since the window about the name was shown.
(define (place-here view m)
  (define record (racket-record view))
  (unless record (raise-user-error "The file is no longer open."))
  (define text (rope->string (document-text (document-record-value record))))
  (define its (meaning-range m))
  (if (and (<= (cdr its) (string-length text)) (string=? (substring text (car its) (cdr its)) (meaning-name m))) its (place-in text (meaning-name m))))

;; From and to: of the definition, however it is written; or else of the first time that the name is there.
(define (place-in text name)
  (define d (definition-in text name))
  (define quoted (regexp-quote name))
  (define found
    (and (not d)
         (or (regexp-match-positions (pregexp (string-append "\\((?:define|struct)[^\\s()]*\\s+\\(*(" quoted ")(?=[\\s()\\]])")) text)
             (regexp-match-positions (pregexp (string-append "(?<=[\\s(\\[])(" quoted ")(?=[\\s()\\]])")) text))))
  (cond [d (cons (definition-from d) (definition-to d))] [found (second found)] [else (cons 0 0)]))

;; ---- Show Documentation -----------------------------------------------------------------------------

(define-command (show-documentation)
  #:title "Show &Documentation" #:repeatable? #f #:applies racket-here? #:scope here
  #:help "Shows how the name at the caret is used and what it does."
  (let ([m (meaning-here ctx)] [view (context-view ctx)]) (call-soon (lambda () (show! view m)))))

(define shown #f)
(define about (signal #f))
(define (documentation-window) (and shown (not (window-closed? shown)) shown))
(define (show! view m)
  (signal-set! about (cons view m))
  (if (documentation-window)
      (window-to-front! shown)
      (set! shown (open-window (hear-stop! (signal-view about page #:grow 1)) #:title "Documentation" #:width 600 #:height 420 #:min-width 360 #:min-height 240
                               #:menu-bar? #f #:follow-appearance window-theme #:owner (open-shell!)))))

(define (page view+m)
  (define-values (view m) (values (car view+m) (cdr view+m)))
  (define place (meaning-place m))
  (define words (meaning-words m))
  (column #:align 'stretch #:grow 1
          (column #:padding 20 #:gap 4 #:align 'stretch
                  (text (meaning-name m) #:style-class 'heading #:wrap? #t)
                  (text (cond [(eq? place 'here) "In this file"] [(path? place) (format "In ~a" (file-name-from-path place))] [else (format "In the library ~a" place)])
                        #:font 'caption #:foreground 'text-2))
          (column #:padding 12 #:grow 1 #:align 'stretch      ; so that its words begin below the heading's
                  (text-view (text-document (string-append (meaning-use m) (if (string=? words "") "" (string-append "\n\n" words))))
                             #:grow 1 #:name "Documentation" #:read-only? #t #:font (text-style #:family 'code)))
          (row #:padding 12 #:gap 8
               (button "Show Definition" #:action (lambda ()
                                                     (with-handlers ([exn:fail:user? (lambda (e) (change-workspace! (message-change (make-message (exn-message e) #:level 'warning))))])
                                                       (go-to-definition! view m)
                                                       (void (open-shell!)))))
               (button "Close" #:action (lambda () (when (documentation-window) (window-close! shown)))))))

(void (register! 'menu-item 'show-documentation (menu-item 'show-documentation 'format 6 10) #:scope here)
      (register! 'menu-item 'show-definition (menu-item 'show-definition 'format 6 20) #:scope here)
      (register! 'menu-item 'context-show-documentation (menu-item (list 'when-it-applies 'show-documentation) 'context 6 10) #:scope here)
      (register! 'menu-item 'context-show-definition (menu-item (list 'when-it-applies 'show-definition) 'context 6 20) #:scope here)
      (register! 'key-binding (key-chord "F1") (invocation-template 'show-documentation '()) #:scope here)
      (register! 'key-binding (key-chord "F12") (invocation-template 'show-definition '()) #:scope here))
