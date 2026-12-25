#lang rackmac/part
;; Changing the drawing in an SVG file (docs/SVG.md, "Changing one"): the commands, which are about the thing that is chosen in the pane, and what the pane does when a person
;; chooses, drags or deletes one. Each change is a piece of the file's bytes put in the place of another, so everything else in the file stays as it was written.
(require racket/list rackmac/documents rackmac/elements rackmac/pictures rackmac/shell)
(provide add-drawing-commands! drawing-commands drawing-hearers drawing-change? apply-drawing-change changeable?)

(define (drawing-change? c) (and (list? c) (= (length c) 3) (exact-nonnegative-integer? (first c)) (bytes? (second c)) (bytes? (third c))))
(define (apply-drawing-change c data) (let-values ([(bytes back) (bytes-with-difference (first data) c)]) (values (cons bytes (rest data)) back)))

(define (bytes-of value) (and (kind-value? value) (first (kind-value-data value))))
;; By its beginning alone, for what is asked at every turn.
(define (changeable? value) (let ([bytes (bytes-of value)]) (and bytes (eq? (picture-format bytes) 'svg))))

;; change: of the things in the file as it is -> the file's new bytes, or a string that says why not.
(define (commit! ctx label change)
  (define s (call-service 'documents 'read (context-document ctx)))
  (define bytes (bytes-of (snapshot-value s)))
  (define things (drawing-things bytes))
  (unless things (error "This drawing can only be looked at. Rackmac cannot follow how its file is written."))
  (define new (change things))
  (cond
    [(string? new) (error new)]
    [(equal? new bytes) (void)]
    [else (unless (call-service 'documents 'commit-one (context-document ctx) (snapshot-version s) (kind-change 'picture (bytes-difference bytes new)) (hasheq 'label label))
            (error "The drawing has changed since. Try it again."))]))

(define about-chosen '(drawing-fill-color drawing-line-color drawing-words drawing-delete))
(define adding '(drawing-add-rectangle drawing-add-rounded drawing-add-oval drawing-add-line drawing-add-arrow drawing-add-words))
(define drawing-commands (append adding about-chosen))

(define (add-drawing-commands! here)
  (define (drawing? ctx) (changeable? (context-value ctx)))
  (define (add! name title help run applies arguments group order #:context [in-context #f])
    (register! 'command name (make-command name run #:title title #:help help #:applies applies #:arguments arguments) #:scope here)
    (register! 'menu-item name (menu-item name 'picture group order) #:scope here)
    (when in-context (register! 'menu-item (string->symbol (format "~a-here" name)) (menu-item name 'context 6 in-context) #:scope here)))
  (define (add-new! name title help label order form . asks)
    (add! name title help
          (lambda (ctx . answers) (commit! ctx label (lambda (v) (let-values ([(new _place) (things-with-added v (if (null? answers) form (cons form (car answers))))]) new))))
          drawing? asks 40 order))
  (add-new! 'drawing-add-rectangle "Add Rec&tangle" "Puts a rectangle in the middle of the drawing." "Add Rectangle" 10 'rectangle)
  (add-new! 'drawing-add-rounded "Add Rounded Rectan&gle" "Puts a rectangle with round corners in the middle of the drawing." "Add Rectangle" 20 'rounded)
  (add-new! 'drawing-add-oval "Add &Oval" "Puts an oval in the middle of the drawing." "Add Oval" 30 'oval)
  (add-new! 'drawing-add-line "Add L&ine" "Puts a line in the middle of the drawing." "Add Line" 40 'line)
  (add-new! 'drawing-add-arrow "Add &Arrow" "Puts an arrow in the middle of the drawing." "Add Arrow" 50 'arrow)
  (add-new! 'drawing-add-words "Add &Words\u2026" "Puts the words you type in the middle of the drawing." "Add Words" 60 'words (make-argument 'words string-type #:prompt "Words"))

  (define chosen (make-argument 'chosen value-type #:from-subject? #t))
  (define (of-chosen ctx) (drawing-selection-place (drawing-selection-in (context-subject ctx))))
  (define (chosen? ctx) (and (drawing? ctx) (of-chosen ctx) #t))
  (define (place-of c v)
    (unless (drawing-selection-place c) (error "Choose something in the drawing first."))
    (or (drawing-selection-place-in c v) (error "The drawing has changed since. Try it again.")))
  (define (words-here ctx) (let ([place (of-chosen ctx)] [v (and (drawing? ctx) (drawing-things (bytes-of (context-value ctx))))]) (and place v (thing-words v place))))
  (define (paint-argument) (make-argument 'color paint-type #:prompt "Color"))
  (define ((paints label which) ctx c color) (commit! ctx label (lambda (v) (things-with-color v (place-of c v) which (paint-code color)))))
  (add! 'drawing-fill-color "&Fill Color\u2026" "Fills what is chosen with the color you pick, or with none." (paints "Fill Color" 'fill) chosen? (list chosen (paint-argument)) 50 10 #:context 10)
  (add! 'drawing-line-color "Li&ne Color\u2026" "Gives the chosen line, or the line around what is chosen, the color you pick, or none." (paints "Line Color" 'stroke) chosen? (list chosen (paint-argument)) 50 20 #:context 20)
  (add! 'drawing-words "C&hange Words\u2026" "Puts other words in the place of the chosen ones." (lambda (ctx c words) (commit! ctx "Change Words" (lambda (v) (things-with-words v (place-of c v) words))))
        (lambda (ctx) (and (words-here ctx) #t)) (list chosen (make-argument 'words string-type #:prompt "Words" #:default words-here)) 50 30 #:context 30)
  (add! 'drawing-delete "&Delete from Drawing" "Takes what is chosen out of the drawing." (lambda (ctx c) (commit! ctx "Delete" (lambda (v) (things-without v (place-of c v)))))
        chosen? (list chosen) 50 40 #:context 40)
  ;; what the pane does as a person drags
  (register! 'command 'drawing-put
             (make-command 'drawing-put (lambda (ctx c put) (commit! ctx "Move" (lambda (v) (things-with-put v (place-of c v) (first put) (second put)))))
                           #:title "Move in a Drawing" #:help "Moves something in a drawing, or makes it another size." #:applies drawing?
                           #:arguments (list (make-argument 'chosen value-type #:prompt "What to move") (make-argument 'put value-type #:prompt "Where to")))
             #:scope here))

;; ---- in the pane ------------------------------------------------------------------------------------

;; What a picture-view of these things tells, what is chosen in words, the commands as the pane does them, and what takes the drawing as it is read again.
;; view: gives the element. now: the things in it.
(define (drawing-hearers p view now)
  (define said (signal ""))
  (define added? #f)
  (define (selection) (drawing-selection (now) (thing-chosen (view))))
  (define (tell!)
    (define place (thing-chosen (view)))
    (signal-set! said (if place (thing-title (now) place) ""))
    ((document-pane-chosen! p) (selection)))
  (define (run! name . arguments) (apply (document-pane-run! p) name arguments))
  (define (put! place from to)
    (unless (memq (run! 'drawing-put (drawing-selection (now) place) (list from to)) '(done running)) (thing-choose! (view) place)))
  (define ((does name))
    (thing-told! (view))
    (set! added? (and (memq name adding) #t))
    (tell!)
    (define outcome (run! name))
    (unless (memq outcome '(done running asking)) (set! added? #f))
    ;; what stands there next is not to go with a second press
    (when (and (eq? name 'drawing-delete) (memq outcome '(done running))) (thing-choose! (view) #f) (tell!)))
  (define (read-again! old shown things)      ; when the things now are these
    (picture-view-show! (view) shown things)
    (define places (things-places things))
    ;; one that was just made is on top, and is the chosen one; else, when one has come or gone, another may stand at the place of the chosen one
    (unless (same-things? old things)
      (thing-choose! (view) (and added? (pair? places) (> (length places) (length (things-places old))) (last places))))
    (set! added? #f)
    (tell!))
  (values (lambda (_place) (tell!)) put! (does 'drawing-words) (does 'drawing-delete) said
          (for/hasheq ([name (in-list drawing-commands)]) (values name (does name)))
          read-again!))
