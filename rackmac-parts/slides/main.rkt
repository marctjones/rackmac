#lang rackmac/part
;; .pptx files (docs/SLIDES.md) and OpenDocument presentations (docs/OPEN-DOCUMENT.md): shown, given as a talk, and changed.
(require racket/string rackmac/documents rackmac/elements rackmac/shell rackmac/slides "change.rkt" "note-slides.rkt" "show.rkt" "shown.rkt" "to-read.rkt")
(provide start)

(define (start _grants)
  (add-slide-files! 'pptx 'pptx ".pptx" "A .pptx presentation: slides." '("*.pptx" "*.pptm" "*.ppsx" "*.ppsm" "*.potx" "*.potm") 'pptx-slides '())
  (add-slide-files! 'open-slides 'odp ".odp" "An OpenDocument presentation, as LibreOffice writes it: slides." '("*.odp" "*.otp") 'open-slides only-pptx-commands)
  (add-slides-to-read!)
  (add-note-slides!))

;; A kind of file whose slides can be changed. format: as the library has it. computed: under which its slides are in what was worked out. without: the commands that it lacks.
(define (add-slide-files! kind format ending doc files computed without)
  (define here (in-kind kind))
  (register! 'kind-words kind (kind-words ending #f #f 0))
  (register! 'document-kind kind
             (make-document-kind kind #:files files #:doc doc
                                 #:keeps-file? #t #:round-trip 'lossy
                                 #:empty (lambda () (empty-slide-file format))
                                 #:present (lambda (p) (let ([n (slide-file-count p)]) (string-append (number->string n) (if (= n 1) " slide" " slides"))))
                                 #:apply slide-file-apply
                                 #:decode (lambda (bytes) (bytes->slide-file bytes format))
                                 #:encode (lambda (p _file) (slide-file->bytes p))))
  (register! 'reason-to-read kind (lambda (value) (slide-file-held (kind-value-data value))))
  (register! 'author-restriction kind (lambda (value) (slide-file-restriction (kind-value-data value))))
  (register! 'derived computed (derived (lambda (value) (read->shown (read-slides (kind-value-data value)))) 0) #:scope here #:doc "The slides of the file.")
  (register! 'document-view kind (lambda (p) (slides-in-pane p computed #:without without)) #:scope here #:doc "Shows the file as slides.")
  (add-show-commands! here)
  (add-search! here kind computed)
  (register! 'paper-slides kind (lambda (record) (shown-slides-as-read (hash-ref (document-record-derived record) computed #f))) #:scope here #:doc "The slides of the file.")
  (add-changes! kind here without))

;; ---- changes ----------------------------------------------------------------------------------------

;; change: the file as it is -> the new one, or a string that says why not. One that changes nothing is no step of Undo.
(define (commit-as! kind ctx label change)
  (define s (call-service 'documents 'read (context-document ctx)))
  (define old (kind-value-data (snapshot-value s)))
  (define new (change old))
  (cond
    [(string? new) (error new)]
    [(equal? new old) (void)]
    [else (unless (call-service 'documents 'commit-one (context-document ctx) (snapshot-version s) (kind-change kind (slide-file-difference old new)) (hasheq 'label label))
            (error (if (= (snapshot-version (call-service 'documents 'read (context-document ctx))) (snapshot-version s))
                       "The slides cannot be changed here."
                       "The slides have changed since. Try it again.")))]))

;; A slide is the one that shows, which is what is chosen in the pane, or the one whose name the pane gives.
(define (add-changes! kind here without)
  (define (its? name) (not (memq name without)))
  (define (commit! ctx label change) (commit-as! kind ctx label change))
  (register! 'menu 'slides (menu-title "&Slide" 26) #:scope here)
  (define slide (make-argument 'slide value-type #:from-subject? #t))
  ;; after the slide that shows, or the first one of all
  (define (add-new! name title help arguments run group order #:key [key #f])
    (when (its? name)
      (register! 'command name (make-command name run #:title title #:help help #:arguments arguments) #:scope here)
      (register! 'menu-item name (menu-item name 'slides group order) #:scope here)
      (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope here))))
  (define after (make-argument 'slide value-type #:from-subject? #t #:optional? #t))
  (define ((adds slide layout) p) (slide-file-with-added p (and slide (slide-selection-name slide)) layout))
  (add-new! 'slide-new "&New Slide" "Puts an empty slide after this one, laid out like it." (list after)
            (lambda (ctx v) (commit! ctx "New Slide" (adds v #f))) 5 10 #:key "Mod+Alt+N")
  (add-new! 'slide-new-with-layout "New Slide with &Layout\u2026" "Puts an empty slide after this one, with the layout you pick."
            (list (make-argument 'layout slide-layout-type #:prompt "Layout") after)
            (lambda (ctx layout v) (commit! ctx "New Slide" (adds v layout))) 5 20)
  (define (named v) (or (slide-selection-name v) (error "Choose a slide first.")))
  (define (add! name title help label group order change #:key [key #f])
    (when (its? name)
      (register! 'command name (make-command name (lambda (ctx v) (commit! ctx label (lambda (p) (change p (named v))))) #:title title #:help help #:arguments (list slide)) #:scope here)
      (register! 'menu-item name (menu-item name 'slides group order) #:scope here)
      (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope here))))
  (add! 'slide-duplicate "&Duplicate Slide" "Puts a copy of this slide after it, with its notes and comments." "Duplicate Slide" 10 10 slide-file-with-copied #:key "Mod+Shift+D")
  (add! 'slide-delete "D&elete Slide" "Takes this slide out, with its notes." "Delete Slide" 10 20 slide-file-without)
  (define ((moved by) p name)
    (define at (slide-file-place p name))
    (if at (slide-file-with-moved p name (max 0 (+ at by))) "The slides have changed since. Try it again."))
  (add! 'slide-move-up "Move Slide &Up" "Puts this slide before the one above it." "Move Slide" 20 10 (moved -1))
  (add! 'slide-move-down "Move Slide Do&wn" "Puts this slide after the one below it." "Move Slide" 20 20 (moved 1))

  ;; What is chosen on the slide.
  (define chosen (make-argument 'chosen value-type #:from-subject? #t))
  (define (of-chosen ctx) (slide-selection-in ctx))
  (define (picture? ctx) (let ([c (of-chosen ctx)]) (and c (slide-selection-picture? c))))
  (when (its? 'slide-replace-picture)
    (register! 'command 'slide-replace-picture
               (make-command 'slide-replace-picture (lambda (ctx c file) (commit! ctx "Replace Picture" (lambda (p) (slide-file-with-picture p c (file-read file)))))
                             #:title "Replace &Picture\u2026" #:help "Puts another picture in the place of the chosen one." #:applies picture?
                             #:arguments (list chosen (make-argument 'file file-to-read-type #:prompt "The new picture")))
               #:scope here)
    (register! 'menu-item 'slide-replace-picture (menu-item 'slide-replace-picture 'slides 30 10) #:scope here)
    (register! 'menu-item 'slide-replace-picture-here (menu-item 'slide-replace-picture 'context 6 10) #:scope here))

  ;; What is put on the slide that shows. The names are in show.rkt too.
  (register! 'menu 'slide-insert (menu-title "&Insert" 24) #:scope here)
  (define (add-thing! name title help label order change . asks)      ; change: of the file, the slide's name and the answers
    (when (its? name)
      (register! 'command name
                 (make-command name (lambda (ctx v . answers) (commit! ctx label (let ([its (apply change answers)]) (lambda (p) (its p (named v))))))
                               #:title title #:help help #:arguments (cons slide asks))
                 #:scope here)
      (register! 'menu-item name (menu-item name 'slide-insert 10 order) #:scope here)))
  (define ((adds-thing thing) p name) (slide-file-with-thing p name thing))
  (add-thing! 'slide-add-text "&Text Box" "Puts a text box on the slide, to type in." "Text Box" 10 (lambda () (adds-thing 'text-box)))
  (add-thing! 'slide-add-picture "&Picture\u2026" "Puts a picture from a file on the slide." "Picture" 20
              (lambda (file) (lambda (p name) (slide-file-with-picture-added p name (file-read file)))) (make-argument 'file file-to-read-type #:prompt "Picture"))
  (add-thing! 'slide-add-shape "&Shape\u2026" "Puts a simple shape or a line on the slide." "Shape" 30 (lambda (s) (adds-thing (slide-shape-form s))) (make-argument 'shape slide-shape-type #:prompt "Shape"))
  (add-thing! 'slide-add-table "T&able\u2026" "Puts an empty table on the slide." "Table" 40 (lambda (columns rows) (adds-thing (list 'table columns rows)))
              (make-argument 'columns number-type #:prompt "Number of columns" #:default (lambda (_ctx) 3)) (make-argument 'rows number-type #:prompt "Number of rows" #:default (lambda (_ctx) 3)))
  ;; What is chosen, whatever it is.
  (define (thing? ctx) (let ([c (of-chosen ctx)]) (and c (slide-selection-thing c) #t)))
  (define (add-to-chosen! name title help label order change #:key [key #f] #:context [in-context #f])
    (when (its? name)
      (register! 'command name (make-command name (lambda (ctx c) (commit! ctx label (lambda (p) (change p c)))) #:title title #:help help #:applies thing? #:arguments (list chosen)) #:scope here)
      (register! 'menu-item name (menu-item name 'slides 40 order) #:scope here)
      (when in-context (register! 'menu-item (string->symbol (format "~a-here" name)) (menu-item name 'context 7 in-context) #:scope here))
      (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope here))))
  (define ((ordered to) p c) (slide-file-with-thing-order p c to))
  (add-to-chosen! 'slide-to-front "Bring to &Front" "Puts what is chosen on top of everything else on the slide." "Bring to Front" 10 (ordered 'front) #:key "Mod+Shift+]" #:context 10)
  (add-to-chosen! 'slide-to-back "Send to &Back" "Puts what is chosen behind everything else on the slide." "Send to Back" 20 (ordered 'back) #:key "Mod+Shift+[" #:context 20)
  (add-to-chosen! 'slide-forward "Bring Fo&rward" "Puts what is chosen one step further to the front." "Bring Forward" 30 (ordered 'forward) #:key "Mod+Alt+Shift+]")
  (add-to-chosen! 'slide-backward "Send Bac&kward" "Puts what is chosen one step further to the back." "Send Backward" 40 (ordered 'backward) #:key "Mod+Alt+Shift+[")
  (add-to-chosen! 'slide-remove-thing "Delete from Sl&ide" "Takes what is chosen off the slide." "Delete" 50 slide-file-without-thing #:context 30)

  ;; The rows and columns of the table that the chosen cell is in. The names are in show.rkt too.
  (when (its? 'slide-row-above) (register! 'menu 'slide-table (menu-title "T&able" 27) #:scope here))
  (define (cell? ctx) (let ([c (of-chosen ctx)]) (and c (slide-selection-cell? c))))
  (define (add-to-table! name title help label group order change)
    (when (its? name)
      (register! 'command name (make-command name (lambda (ctx c) (commit! ctx label (lambda (p) (slide-file-with-table p c change)))) #:title title #:help help #:applies cell? #:arguments (list chosen)) #:scope here)
      (register! 'menu-item name (menu-item name 'slide-table group order) #:scope here)
      (register! 'menu-item (string->symbol (format "~a-here" name)) (menu-item name 'context (+ 7 (quotient group 10)) order) #:scope here)))
  (add-to-table! 'slide-row-above "Insert Row &Above" "Puts an empty row above this one." "Insert Row" 10 10 'row-above)
  (add-to-table! 'slide-row-below "Insert Row &Below" "Puts an empty row below this one." "Insert Row" 10 20 'row-below)
  (add-to-table! 'slide-column-left "Insert Column &Left" "Puts an empty column left of this one." "Insert Column" 10 30 'column-left)
  (add-to-table! 'slide-column-right "Insert Column &Right" "Puts an empty column right of this one." "Insert Column" 10 40 'column-right)
  (add-to-table! 'slide-delete-row "Delete Ro&w" "Takes away this row, with what is in it." "Delete Row" 20 10 'delete-row)
  (add-to-table! 'slide-delete-column "Delete &Column" "Takes away this column, with what is in it." "Delete Column" 20 20 'delete-column)

  ;; How the chosen words look. The names are in show.rkt too.
  (register! 'menu 'slide-format (menu-title "F&ormat" 25) #:scope here)
  (define (words? ctx) (let ([c (of-chosen ctx)]) (and c (slide-selection-words c) #t)))
  (define (add-look! name title help label change group order #:key [key #f] #:asks [asks '()])      ; change: of the answer, if it asks
    (when (its? name)
      (register! 'command name
                 (make-command name (if (null? asks)
                                        (lambda (ctx c) (commit! ctx label (lambda (p) (slide-file-with-look p c change))))
                                        (lambda (ctx c answer) (commit! ctx label (let ([its (change answer)]) (lambda (p) (slide-file-with-look p c its))))))
                               #:title title #:help help #:applies words? #:arguments (cons chosen asks))
                 #:scope here)
      (register! 'menu-item name (menu-item name 'slide-format group order) #:scope here)
      (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope here))))
  (add-look! 'slide-bold "&Bold" "Makes the chosen words bold, or no longer bold." "Bold" 'bold 10 10 #:key "Mod+B")
  (add-look! 'slide-italic "&Italic" "Makes the chosen words italic, or no longer italic." "Italic" 'italic 10 20 #:key "Mod+I")
  (add-look! 'slide-underline "&Underline" "Underlines the chosen words, or no longer." "Underline" 'underline 10 30 #:key "Mod+U")
  (add-look! 'slide-larger "&Larger Text" "Makes the chosen words one size larger." "Larger Text" 'larger 20 10 #:key "Mod+Shift+.")
  (add-look! 'slide-smaller "&Smaller Text" "Makes the chosen words one size smaller." "Smaller Text" 'smaller 20 20 #:key "Mod+Shift+,")
  (add-look! 'slide-text-size "Text Si&ze\u2026" "Gives the chosen words the size you type, in points." "Text Size"
             (lambda (n) (if (<= 1 n 4000) (cons 'size n) (error "Type a size from 1 to 4000 points."))) 20 30
             #:asks (list (make-argument 'size number-type #:prompt "Size in points")))
  (add-look! 'slide-text-color "Text &Color\u2026" "Gives the chosen words the color you pick." "Text Color" (lambda (c) (cons 'color (slide-color-code c))) 20 40
             #:asks (list (make-argument 'color slide-color-type #:prompt "Color")))
  (add-look! 'slide-align-left "Align L&eft" "Lines the chosen paragraphs up at the left." "Align Left" '(align . left) 30 10)
  (add-look! 'slide-align-center "Ce&nter" "Puts the chosen paragraphs in the middle." "Center" '(align . center) 30 20)
  (add-look! 'slide-align-right "Align &Right" "Lines the chosen paragraphs up at the right." "Align Right" '(align . right) 30 30)
  (add-look! 'slide-bullets "Bulleted Lis&t" "Makes the chosen paragraphs a list with bullets, or ordinary ones again." "Bulleted List" '(list . bullet) 40 10 #:key "Mod+Shift+8")
  (add-look! 'slide-numbering "Nu&mbered List" "Numbers the chosen paragraphs, or no longer." "Numbered List" '(list . number) 40 20 #:key "Mod+Shift+7")
  (add-look! 'slide-list-in "Increase List Le&vel" "Moves the chosen paragraphs one level in." "List Level" '(level . 1) 40 30 #:key "Mod+]")
  (add-look! 'slide-list-out "&Decrease List Level" "Moves the chosen paragraphs one level out." "List Level" '(level . -1) 40 40 #:key "Mod+[")
  ;; Links on words, and the colors of what is chosen, whatever it is.
  (define (add-format! name title help label applies? arguments group order change #:key [key #f])      ; change: of the file, what is chosen and the answers
    (when (its? name)
      (register! 'command name
                 (make-command name (lambda (ctx c . answers) (commit! ctx label (lambda (p) (apply change p c answers)))) #:title title #:help help #:applies applies? #:arguments (cons chosen arguments))
                 #:scope here)
      (register! 'menu-item name (menu-item name 'slide-format group order) #:scope here)
      (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope here))))
  (define (link-here ctx) (let ([c (of-chosen ctx)]) (and c (slide-selection-link c))))
  (add-format! 'slide-link "Lin&k\u2026" "Makes the chosen words a link, or gives the link here another address." "Link" words?
               (list (make-argument 'address string-type #:prompt "Address of a web page or an email address" #:default link-here)) 50 10 slide-file-with-link #:key "Mod+K")
  (define (target-here ctx) (let ([c (of-chosen ctx)]) (and c (slide-selection-target c))))
  (register! 'command 'slide-open-link
             (make-command 'slide-open-link (lambda (ctx c)
                                              (define to (slide-selection-target c))
                                              (unless to (error "There is no link here."))
                                              (define view (context-view ctx))
                                              (call-soon (lambda () (follow-link-in! view (car to) (cdr to)))))
                           #:title "&Open Link" #:help "Opens what the link here leads to." #:repeatable? #f #:applies (lambda (ctx) (and (target-here ctx) #t)) #:arguments (list chosen))
             #:scope here)
  (register! 'menu-item 'slide-open-link (menu-item 'slide-open-link 'slide-format 50 15) #:scope here)
  (register! 'menu-item 'slide-open-link-here (menu-item 'slide-open-link 'context 5 10) #:scope here)
  (add-format! 'slide-remove-link "Remo&ve Link" "Makes the link here ordinary words again." "Remove Link" (lambda (ctx) (and (link-here ctx) #t)) '() 50 20 (lambda (p c) (slide-file-with-link p c #f)))
  (define (paint-argument) (make-argument 'color slide-paint-type #:prompt "Color"))
  (add-format! 'slide-fill-color "&Fill Color\u2026" "Fills the chosen shape or cell with the color you pick, or with none." "Fill Color" thing? (list (paint-argument)) 60 10
               (lambda (p c color) (slide-file-with-paint p c (cons 'fill (slide-paint-code color)))))
  (add-format! 'slide-line-color "Line Colo&r\u2026" "Gives the chosen line, or the line around what is chosen, the color you pick, or none." "Line Color" thing? (list (paint-argument)) 60 20
               (lambda (p c color) (slide-file-with-paint p c (cons 'line (slide-paint-code color)))))
  (add-format! 'slide-line-width "Line &Width\u2026" "Makes the chosen line, or the line around what is chosen, as wide as you type, in points." "Line Width" thing?
               (list (make-argument 'width number-type #:prompt "Width in points")) 60 30 (lambda (p c n) (slide-file-with-paint p c (cons 'line-width n))))
  (register! 'toolbar-item 'slide-bold (toolbar-item 'slide-bold 'text-bold 30 10) #:scope here)
  (register! 'toolbar-item 'slide-italic (toolbar-item 'slide-italic 'text-italic 30 20) #:scope here)
  (when (its? 'slide-bullets) (register! 'toolbar-item 'slide-bullets (toolbar-item 'slide-bullets 'text-bullet-list 30 30) #:scope here))

  ;; Paste is the pane's, which knows what is on the clipboard.
  (register! 'command 'slide-paste
             (make-command 'slide-paste (lambda (ctx v pasted) (commit! ctx "Paste" (lambda (p) (slide-file-with-pasted p (named v) pasted))))
                           #:title "Paste on a Slide" #:help "Puts what was copied on the slide." #:arguments (list slide (make-argument 'pasted value-type #:prompt "What to paste")))
             #:scope here)
  ;; What the pane does as a person drags a slide or types.
  (define (from-pane! name title help arguments run) (register! 'command name (make-command name run #:title title #:help help #:arguments arguments) #:scope here))
  (define (string-argument name prompt) (make-argument name string-type #:prompt prompt))
  (from-pane! 'slide-move-to "Move Slide to a Place" "Puts a slide at another place." (list (string-argument 'slide "Slide") (make-argument 'to number-type #:prompt "Place"))
              (lambda (ctx name to) (commit! ctx "Move Slide" (lambda (p) (slide-file-with-moved p name to)))))
  (from-pane! 'slide-put-in-box "Move on a Slide" "Moves something on a slide, or makes it another size."
              (list (string-argument 'slide "Slide") (make-argument 'moved value-type #:prompt "Where to"))
              (lambda (ctx name moved) (commit! ctx "Move" (lambda (p) (slide-file-with-box p name moved)))))
  (from-pane! 'slide-cut "Cut from a Slide" "Takes what was copied off the slide." (list (make-argument 'chosen value-type #:prompt "What to cut"))
              (lambda (ctx chosen) (commit! ctx "Cut" (lambda (p) (slide-file-with-cut p chosen)))))
  (from-pane! 'slide-words "Change Words on a Slide" "Puts other words in a shape on a slide, or in its notes."
              (list (string-argument 'slide "Slide") (string-argument 'place "Shape") (string-argument 'old "Words that are there") (string-argument 'new "New words")
                    (make-argument 'above number-type #:prompt "Where a line begins that was moved down" #:optional? #t))
              (lambda (ctx name place old new above)
                (define at (and (not (string=? place "notes")) (map string->number (string-split place))))
                (commit! ctx (if at "Typing" "Typing in Notes") (lambda (p) (slide-file-with-words p name at old new #:above above))))))
