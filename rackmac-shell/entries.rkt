#lang racket/base
;; What parts and the window tell each other in, as data: `(require rackmac/shell)` in a part, which takes no grant. Nothing here
;; requires Rally. What a part adds to the window with is here too: a kind of entry that a part declared would go with that part.
(require racket/contract/base racket/path (only-in racket/treelist list->treelist) (only-in "../rackmac-elements/handed.rkt" hand) (only-in "../rackmac-elements/kinds.rkt" view?)
         (only-in "../rackmac-kernel/command.rkt" context?) (only-in "../rackmac-kernel/part/text.rkt" document?) "../rackmac-kernel/presentation.rkt" (only-in "../rackmac-kernel/presentation-type.rkt" define-presentation-type presentation-type?)
         (only-in "../rackmac-kernel/value.rkt" document-record-derived document-record-kind document-record-source document-record-value document-record?) "chosen.rkt" "derive-again.rkt" (only-in "margin-places.rkt" margin-of) "small-forms.rkt" "time-words.rkt")

(define standard-command/c (or/c 'cut 'copy 'paste 'select-all))
;; What a menu item shows: a command by name, the documents' own entries, the documents that are open, every panel, or editing commands that Rally has.
(define menu-content/c (or/c symbol? (list/c 'choices symbol?) (list/c 'when-it-applies symbol?) (list/c 'documents) (list/c 'open-documents) (list/c 'panels) (cons/c 'standard (listof standard-command/c))))
;; A toolbar button: a command by name, or one of the documents' actions.
(define toolbar-content/c (or/c symbol? (list/c 'document (or/c 'new 'open 'save 'save-as 'close))))
;; How a setting is changed: on or off, words of the person's, a whole number in a range, one of some values with their names, or of those that a
;; procedure gives when the Settings window opens, or a picture of each theme, whose value is the theme's id, or a button of its own, which is
;; given the Settings window.
(define control/c
  (or/c 'switch 'text 'themes
        (list/c 'number exact-integer? exact-integer?)
        (cons/c 'choice (non-empty-listof (cons/c any/c string?)))
        (list/c 'choice-of (-> (non-empty-listof (cons/c any/c string?))))
        (list/c 'button string? (-> any/c any))))
(define side/c (or/c 'sidebar 'right 'bottom))
(define day/c #px"^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
(define minutes/c (or/c #f (integer-in 0 1439)))
(define columns/c (listof (list/c string? (or/c #f (>/c 0)))))

(provide
 time-in-words
 chosen-value chosen-value? chosen-value-data chosen-value-in tell-person!      ; chosen.rkt
 margin-of      ; margin-places.rkt
 before-saving! mark-pattern!      ; small-forms.rkt
 document-record-kind document-record-value document-record-derived
 (contract-out
  ;; The file's name, without its folder, or #f when the document is in no file. A part sees the name and not the path.
  [document-name (-> document-record? (or/c #f string?))]
  [struct candidate ([key exact-nonnegative-integer?] [title string?] [detail (or/c #f string?)] [help (or/c #f string?)])]
  [struct pick-request ([title string?] [prompt string?] [problem (or/c #f string?)] [candidates (listof candidate?)] [typed? boolean?]
                         [initial string?])]
  [struct (picking pick-request)
    ([title string?] [prompt string?] [problem (or/c #f string?)] [candidates (listof candidate?)] [typed? boolean?] [initial string?]
     [find (-> string? (listof candidate?))] [at! (-> (or/c #f candidate?) any)])]
  [struct matcher ([title string?] [rank (-> string? (listof string?) (listof (or/c #f real?)))])]
  [struct key-row ([keys (non-empty-listof string?)] [shown (listof string?)] [title string?])]
  [struct key-step ([state any/c] [keys (or/c #f (non-empty-listof string?))] [hint (or/c #f string?)])]
  [struct menu-heading ([name symbol?] [title string?])]
  [struct offered ([key exact-nonnegative-integer?] [kind (or/c 'command 'document 'edit 'panel)] [name symbol?] [title string?] [menu (or/c #f symbol?)]
                   [group real?])]
  [struct menu-section ([title string?] [entries list?])]
  [struct offered-segment ([name symbol?] [clicks? boolean?])]
  [rename make-derived derived (->* ((-> any/c any/c) exact-nonnegative-integer?) (#:of (or/c 'value 'record) #:when (or/c #f symbol?) #:paper? boolean?) derived?)]
  [derived? (-> any/c boolean?)]
  [derived-compute (-> derived? (-> any/c any/c))]
  [derived-pause (-> derived? exact-nonnegative-integer?)]
  [derive-again! (-> symbol? void?)]
  ;; What a part is expected to do (part-checks.rkt).
  [part-check (-> (-> any) (-> (or/c #f string?)))]
  [expect (-> any/c any/c void?)]
  [not-as-expected (-> any/c any/c (or/c #f string?))]
  [rename make-command-check command-check
          (->* (symbol? string? string?) (#:select (or/c #f (list/c exact-nonnegative-integer? exact-nonnegative-integer?)) #:kind symbol? #:arguments list?) command-check?)]
  [command-check? (-> any/c boolean?)]
  [command-check-command (-> command-check? symbol?)] [command-check-before (-> command-check? string?)] [command-check-after (-> command-check? string?)]
  [command-check-select (-> command-check? (or/c #f list?))] [command-check-kind (-> command-check? symbol?)] [command-check-arguments (-> command-check? list?)]
  [derived-of (-> derived? (or/c 'value 'record))]
  [derived-when (-> derived? (or/c #f symbol?))]
  [derived-paper? (-> derived? boolean?)]
  ;; What the window says of a kind of document (`kind-words`, files.rkt).
  [struct kind-words ([name (or/c string? (-> (listof symbol?) string?))] [several (or/c #f string?)] [new (or/c #f string?)] [order real?])]
  ;; What an entry of the kind `text-pages` gives for a document, to have it shown on paper (paper.rkt).
  [struct paper-look
    ([width (and/c real? positive?)] [height (and/c real? positive?)] [margins (list/c (>=/c 0) (>=/c 0) (>=/c 0) (>=/c 0))] [line-spacing (real-in 1 3)]
     [first-number (or/c #f exact-nonnegative-integer?)] [first-page? boolean?] [even-pages? boolean?] [edges (listof page-edge?)] [paragraph-space (or/c 'both 'larger)]
     [sections (hash/c exact-nonnegative-integer? paper-look? #:immutable #t)])]
  [struct paper-section ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [start (or/c 'next 'even 'odd)] [number (or/c #f exact-nonnegative-integer?)] [look paper-look?])]
  [struct page-edge ([side (or/c 'header 'footer)] [on (or/c 'default 'first 'even)] [text document?] [numbers (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? (or/c 'page 'pages)))]
                      [distance (or/c #f (>=/c 0))]
                      ;; what its document calls it when it is edited in the page (margins.rkt), or #f for one that cannot be. Those with the same name are one.
                      [name (or/c #f string?)])]
  [struct pane
    ([view any/c] [text any/c] [selection any/c] [decorations any/c] [font any/c] [wrap? any/c] [line-spacing any/c] [paragraph-space any/c] [pages any/c] [zoom any/c] [gutter any/c] [keys any/c] [read-only? any/c]
     [scroll (-> any/c)] [edit! (-> list? any)] [replace! (-> list? any)] [find-apart! procedure?] [found! (-> any/c any)] [list! (-> string? (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)) any)] [selected! (-> any/c any)] [scrolled! (-> any/c any)]
     [counted! (-> exact-positive-integer? any)] [margin! (-> any/c any)] [zoom! (-> real? any)] [attach! (-> any/c any)] [key-did! (-> symbol? boolean? any)])]
  [struct beside-view ([when symbol?] [off symbol?] [alone (or/c #f symbol?)] [make (-> document-pane? any/c (->* (exact-nonnegative-integer?) (exact-nonnegative-integer?) any) boolean? any/c)])]
  [struct document-pane
    ([view any/c] [value any/c] [derived any/c] [chosen! (-> any/c any)] [commands! (-> (hash/c symbol? procedure? #:immutable #t) any)]
     [attach! (-> any/c any)] [run! (->* (symbol?) () #:rest list? any)] [goes! (-> (-> any/c any) any)]
     [place-left (-> any/c)] [keep-place! (-> (listof (or/c symbol? string? exact-integer? #f)) any)] [leaving! (-> any)] [follow-link! (-> string? string? any)])]
  [struct place
    ([view exact-positive-integer?] [path string?] [ranges (non-empty-listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]
     [main exact-nonnegative-integer?] [scroll any/c])]
  [struct margin-note ([title string?] [words string?] [position exact-nonnegative-integer?] [name (or/c #f string?)])]
  [margin-note-type presentation-type?]
  [struct kept-version ([id exact-positive-integer?] [time exact-integer?] [size exact-nonnegative-integer?] [name (or/c #f string?)] [original? boolean?])]
  [kept-version-type presentation-type?]
  ;; What an entry of the kind `text-arrivals` is told of a file that was put in a text (brought-in.rkt). name: the file's. target: what a link to it says, from the text's folder.
  ;; beside?: whether it is in that folder itself. picture?: whether it can show in the text.
  [struct arrived-file ([name string?] [target string?] [beside? boolean?] [picture? boolean?])]
  [struct outline-entry ([level exact-positive-integer?] [title string?] [position exact-nonnegative-integer?])]
  [struct document-link ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [target string?] [words string?])]
  [struct (command-link document-link)
    ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [target string?] [words string?] [command symbol?] [arguments list?])]
  [struct (pressed-link command-link)
    ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [target string?] [words string?] [command symbol?] [arguments list?])]
  [struct panel-item ([key any/c] [cells (listof string?)] [value any/c] [children list?] [open? boolean?])]
  [struct open-task
    ([text string?] [note string?] [due (or/c #f string?)] [days (or/c #f exact-integer?)] [warn (or/c #f exact-nonnegative-integer?)] [starts (or/c #f exact-integer?)]
     [priority (or/c #f 'highest 'high 'medium 'low 'lowest)] [state (or/c 'open 'in-progress)] [waits (listof string?)])]
  ;; What an entry of the kind `text-tasks` gives (text-tasks.rkt). place: where its line starts, or a place in that line. days are "2027-01-08". warn: days before it is due that it wants
  ;; to be seen. find gives the open ones. change is given the text, the place of one, and what is to become of it: done, in progress, cancelled, or due on a day or none. It
  ;; gives the edits, in order, or words that say why it cannot be. add is given the text, which can be empty, and a task that is not in it, whose place is 0, and gives the edits that
  ;; put it there; #f when tasks cannot be captured into such a file. dates is given the text, and gives what has a day in it and is not done, for reminders and for a calendar file;
  ;; #f for a kind that has no such thing.
  [struct text-task
    ([place exact-nonnegative-integer?] [title string?] [due (or/c #f day/c)] [start (or/c #f day/c)] [warn (or/c #f exact-nonnegative-integer?)]
     [priority (or/c #f 'highest 'high 'medium 'low 'lowest)] [state (or/c 'open 'in-progress)])]
  [struct task-format
    ([find (-> string? (listof text-task?))]
     [change (-> string? exact-nonnegative-integer? (or/c 'done 'in-progress 'cancelled (list/c 'due (or/c #f day/c)))
                 (or/c string? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))))]
     [add (or/c #f (-> string? text-task? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))))]
     [dates (or/c #f (-> string? (listof text-date?)))])]
  ;; what: 'on for the day that something happens, 'due for a deadline. task?: whether it is one that is left to do; else it is an event, and comes back by itself when it repeats.
  ;; time, end-time: minutes after midnight. repeats: every so many of these. lead: how many minutes before its time the text itself asks for the reminder.
  [struct text-date
    ([place exact-nonnegative-integer?] [title string?] [what (or/c 'on 'due)] [task? boolean?] [day day/c] [time minutes/c] [end-time minutes/c]
     [repeats (or/c #f (list/c exact-positive-integer? (or/c 'day 'week 'month 'year)))] [lead (or/c #f exact-nonnegative-integer?)])]
  ;; What an entry of the kind `line-break` gives (commands.rkt): edits, each (list from to words), in place of the line break; where the caret goes, in the text after them; and what Undo calls it.
  [struct line-break ([edits (non-empty-listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))] [caret exact-nonnegative-integer?] [label string?])]
  ;; What an entry of the kind `text-sections` gives (section-moves.rkt). find: the section that a place is in, with its heading and all under it, as (list from to title). headings: those
  ;; of the text, in order. move is given a text, the place of a section in it, and the text and the place of the heading that it goes under, or #f for the top level. It gives
  ;; where in that text it goes and what is put there, or words that say why it cannot be.
  ;; What an entry of the kind `text-archives` gives (section-archive.rkt). finished: the sections of a text that are done, in order, as section-format's find gives one. archive is given a text, the
  ;; places of the sections that go, and the file's name. It gives the name of the file beside it that they go to, or #f for the same one; what is in that file when it is made; and what is
  ;; asked with its text, without the sections, where they go and what is put there. Or words that say why it cannot be.
  [struct archive-format
    ([finished (-> string? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]
     [archive (-> string? (non-empty-listof exact-nonnegative-integer?) string?
                  (or/c string? (list/c (or/c #f string?) string? (-> string? (list/c exact-nonnegative-integer? string?)))))])]
  [struct section-format
    ([find (-> string? exact-nonnegative-integer? (or/c #f (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]
     [headings (-> string? (listof outline-entry?))]
     [move (-> string? exact-nonnegative-integer? string? (or/c #f exact-nonnegative-integer?) (or/c string? (list/c exact-nonnegative-integer? string?)))])]
  [struct panel-row ([key any/c] [cells (listof string?)] [children list?] [open? boolean?] [opens? boolean?] [box? boolean?])]
  [struct panel-request
    ([title string?] [columns (or/c #f list?)] [activate-on (or/c 'double 'click)] [empty string?]
     [rows any/c] [source any/c] [at any/c] [chosen any/c] [finding? any/c] [open (-> any/c any)] [ticked any/c] [tick! (or/c #f (-> any/c any))])]
  [struct calendar-request ([month any/c] [marks any/c] [today any/c] [chosen any/c] [turn! (-> exact-integer? (integer-in 1 12) any)] [choose! (-> string? any)] [in-words (-> string? string?)])]
  ;; what a part, and the window itself, registers
  [struct menu-title ([label string?] [order exact-integer?])]
  [struct menu-item ([what menu-content/c] [menu symbol?] [group exact-integer?] [order exact-integer?])]
  [struct toolbar-item ([what toolbar-content/c] [icon (or/c #f symbol?)] [group exact-integer?] [order exact-integer?])]
  [struct note-template ([name string?] [text string?])]
  [struct command-group ([title string?] [commands (listof symbol?)])]
  [struct status-segment ([text (-> context? (or/c #f string?))] [command (or/c #f symbol?)] [order exact-integer?])]
  [struct settings-item ([label string?] [help (or/c #f string?)] [section string?] [order exact-integer?] [control control/c])]
  [rename make-panel panel
          (->* (string? side/c (or/c view? (-> context? presentable?)))
               (#:type (or/c #f symbol? (-> any/c (or/c #f symbol?))) #:current (or/c #f (-> context? any/c)) #:activate-on (or/c 'double 'click)
                #:columns (or/c #f columns/c) #:empty string? #:renames (or/c #f symbol? (listof symbol?)) #:ticks (or/c #f symbol?))
               panel?)]
  [panel? (-> any/c boolean?)]
  [panel-title (-> panel? string?)]
  [panel-place (-> panel? side/c)]
  [panel-content (-> panel? (or/c view? procedure?))]
  [panel-type (-> panel? (or/c #f symbol? procedure?))]
  [panel-current (-> panel? (or/c #f procedure?))]
  [panel-activate-on (-> panel? (or/c 'double 'click))]
  [panel-columns (-> panel? (or/c #f columns/c))]
  [panel-empty (-> panel? string?)]
  [panel-renames (-> panel? (or/c #f symbol? (listof symbol?)))]
  [panel-ticks (-> panel? (or/c #f symbol?))]))

;; ---- what a part adds to the window ------------------------------------------------------------------

;; Each of these is the value of an entry, and goes when its part does. A command that one names is run as if the person had chosen it, so
;; a part names its own, registered before, or one that it was given to call.
;;
;;   (register! 'menu-item 'sort-lines (menu-item 'sort-lines 'edit 30 10))
;;   (register! 'toolbar-item 'sort-lines (toolbar-item 'sort-lines 'arrow-sort 30 10))
;;   (register! 'panel 'counter (panel "Counter" 'right counter))                              ; a view (rackmac/views)
;;   (register! 'panel 'lines (panel "Long Lines" 'bottom (lambda (ctx) (long-lines ctx))))     ; or rows
;;
;; Items with one group stand together, by their order. menus.rkt, status.rkt, settings.rkt and panel.rkt say the rest.

;; A menu of the menu bar, which the entry names. label: with & before its letter.
(struct menu-title (label order) #:transparent)
;; menu: the name of one, or 'context for what a right click in a document shows. what: a command's name. There, where it is asked at the click, it can
;; also be (list 'choices name), which shows an item for each value that the command's first argument could have, and
;; (list 'when-it-applies name), which shows the command only then, and does not leave it grey. In a menu of the menu bar it is grey.
(struct menu-item (what menu group order) #:transparent)
(struct toolbar-item (what icon group order) #:transparent)
;; text: asked after each change, with the context of the document in front; #f shows nothing. command: what a click runs, or #f.
(struct status-segment (text command order) #:transparent)
;; Commands that one key shows together, each with a letter, and with the choices that they declare (command-group.rkt).
(struct command-group (title commands) #:transparent)
;; A type of note, an entry of the kind `note-type` (note-types.rkt): what New from Template calls it, and the note that new ones begin as, whose front matter says what is
;; asked for (docs/OUTLINE-FORMAT.md, section 16). It is data: nothing in it is run. A template of the person's own with the same name goes before it.
(struct note-template (name text) #:transparent)
;; A line of the Settings window, for the setting of the same name.
(struct settings-item (label help section order control) #:transparent)

;; Something beside the documents, which the View menu lists. content: a view, or a procedure that gives a value, whose parts are the rows. It is
;; asked with the context of the document in front, after each change while the panel shows. The rest is for rows. type: their presentation type,
;; whose default command opens one, or a procedure that gives it for a row's value, which only the window's own panels may have. current: gives
;; the value whose row is the current one, such as the heading the caret is under, or #f. activate-on: whether one click opens a row, or two.
;; renames: the command that gives what a row stands for another name, or #f. F2 runs it, and the name that it asks for is typed in the row.
;; ticks: the command that the box of a row runs, or #f. A row whose value it takes has a box.
(struct panel (title place content type current activate-on columns empty renames ticks) #:transparent)
(define (make-panel title place content #:type [type #f] #:current [current #f] #:activate-on [activate-on 'double]
                    #:columns [columns #f] #:empty [empty "Nothing to show"] #:renames [renames #f] #:ticks [ticks #f])
  (panel title place content type current activate-on columns empty renames ticks))

;; Something to pick. key: tells it from the others of the same request, and nothing more. detail: a few words beside it, or #f. help:
;; a sentence that says what it is or does, shown while it is chosen, or #f.
(struct candidate (key title detail help) #:transparent)

;; What the service `picker` is asked. title: what is picked, for a heading. prompt: for the field that is typed in. problem: what was
;; wrong with the answer before, or #f. typed?: whether what is typed is an answer too, and not only a way to find a candidate. initial: what
;; the field has at first.
(struct pick-request (title prompt problem candidates typed? initial) #:transparent)
;; What the provider is given: that, with find, which gives the candidates for what is typed, the best first, as the person has chosen to have them
;; matched; and at!, to tell which one is highlighted, so that the window can offer what else can be done with it.
(struct picking pick-request (find at!) #:transparent)

;; A way to match what is typed with the titles of what can be picked, an entry of the kind `matcher`. title: for the Settings window. rank: from what is
;; typed and all the titles, a number for each, the best the highest, or #f for one that does not match.
(struct matcher (title rank) #:transparent)

;; What the service `status` is given, a list of these, in the order they were registered to have. clicks?: whether a click runs something. It gives
;; the names of those to show, in the order from the start of the line, and is not told what they say. 'message has the room that is left, and has to be
;; among them.
(struct offered-segment (name clicks?) #:transparent)

;; ---- keys -------------------------------------------------------------------------------------------

;; The service `keys` is a procedure of a state and the rows that are bound where the person is. It gives what each key does from that
;; state, as a hash from a key, such as "Mod+K", to a key-step. 'other stands for each key that types or moves and is not in the hash;
;; without it those do what they always do. It is asked when the state or the rows change, and not at each key: so a key that is
;; pressed waits for no part. The state is #f at the start, and else whatever the provider said, which has to be plain data; one that it
;; does not know, as after another provider, it takes for #f.

;; keys: one key, or several in a row. shown: the same, as this system writes keys. title: of the command they run.
(struct key-row (keys shown title) #:transparent)
;; state: the one after this key. keys: those of the row that is run, or #f. hint: what the status line says then, or #f.
(struct key-step (state keys hint) #:transparent)

;; ---- menus and the toolbar --------------------------------------------------------------------------

;; The service `menus` has two operations. `menu-bar` takes the menu-headings and everything offered in them, and gives a list of
;; menu-sections. `context-menu` takes what is offered at a click and gives a list of entries. The service `toolbar` is a procedure that
;; takes what is offered and gives a list of entries, without menus. An entry is the key of something offered, 'separator, or a
;; menu-section, which is a menu inside the menu. All that is offered comes in order: by menu, group and place.

;; A menu that the registry names. title: with & before its letter.
(struct menu-heading (name title) #:transparent)
;; key: tells it from the others offered at the same time, and nothing more. name: of the command, the documents' action, the editing
;; command or the panel. menu: the name of the menu it asks to be in, or #f. group: those with the same number belong together.
(struct offered (key kind name title menu group) #:transparent)
(struct menu-section (title entries) #:transparent)

;; ---- the editor ---------------------------------------------------------------------------------------

;; What the service `editor` is given: one view of a document that is a text, and what a person can do there. It gives an element-view.
;; The document, the caret and what is undone are not in it: it shows what the signals say, and says what the person did. So one can
;; take the place of another at any time. All of it is for the window's thread.
;;
;; view: its name, which a command finds as context-view. The next twelve are signals: text, an editor state without a history; selection, or #f;
;; decorations, a list; font; wrap?; line-spacing; paragraph-space; pages, a page-setup (rackmac/editor) or #f; zoom, how much larger the pages are; gutter, the columns beside the text; keys, a hash from a key to the text command it runs here instead of its own; read-only?, for a document that can only be shown. scroll: gives the place kept, or #f.
;; edit!: what was typed, as (list from to new) each. replace!: the same, as one step of undo of its own. find-apart!: looks for a
;; pattern without holding the window up (pattern-search.rkt). found!: the decoration source that marks what Find looks for, or #f, so that what stands in
;; the text, such as a table, can mark it too. list!: what was looked for, and the places that have it, to be listed in a panel. selected!: a selection.
;; scrolled!: a place. counted!: how many pages there are. margin!: the text view
;; of a header, a footer or a note that is edited in the page now, or #f. zoom!: a factor. attach!: is given the element that has the text, once, for the keys and the menu there.
;; key-did!: a key moved the caret or deleted something, by the name of the text command, and whether it selected; for a recording.
;; Opaque, so that what is in it goes to the part as it is.
;; The pages of a text, as plain data and in pixels at the usual size, 96 to the inch. margins: at the top, the right, the bottom and the left. first-number: the
;; number of the first page, or #f, for 1, and in a section for the one after the page before. first-page?, even-pages?: whether the first page and the even ones have edges of their own, or none.
;; paragraph-space: whether both the space after a paragraph and the one before the next are left between them, or the larger one alone, also where the text is not on pages.
;; sections: the pages of the parts that differ, by number. One starts a page with the paragraph whose break has its number as the property 'section, and goes on to the next one
;; that does; a number that is not here starts nothing. Their own line-spacing, paragraph-space and sections have no say.
(struct paper-look (width height margins line-spacing first-number first-page? even-pages? edges paragraph-space sections) #:transparent)
;; For print (printing.rkt), where each part of a text can have paper of its own: from..to is on this one. start: on the next page, or the next with an even or an odd number.
;; number: what its first page has, #f where they go on.
(struct paper-section (from to start number look) #:transparent)
;; A header or a footer. on: which pages it is on, 'default for all the others. text: a document. numbers: which of its words are the page's number or how many pages there are, (list from to which)
;; each. distance: how far it is from the edge of the paper, and one that needs more than its margin then moves the text of its page away; #f for the middle of the margin.
(struct page-edge (side on text numbers distance name) #:transparent)
;; name: what the status line says, or a procedure of the view's modes that gives it. several: such documents, where settings can be for them alone. new: the title of the File
;; menu's entry that makes an empty one, or #f; order: its place among those.
(struct kind-words (name several new order) #:transparent)
(struct pane (view text selection decorations font wrap? line-spacing paragraph-space pages zoom gutter keys read-only? scroll edit! replace! find-apart! found! list! selected! scrolled! counted! margin! zoom! attach! key-did!))

;; What a part's own view of a document is given (document-pane.rkt), all of it for the window's thread. view: its name. value and derived: signals
;; of the document's value and of what was computed from it, a hash by name. chosen!: is told what is selected, a chosen-value, whose text Copy
;; takes, or #f. commands!: the commands that the view does itself while it has the focus, such as find-in-text, by name. attach!: is given each
;; element that has the keyboard, once, for the keys and the menu there. Copy, cut and paste can be among the commands too, and paste is given
;; the clipboard's text, or with 'paste-forms, which gives the forms that are wanted, best first, the form that there is and what is in it. 'finish-typing among them is called
;; before the document is saved or closed: it puts what is still being typed in the document, and gives whether that was done. run!: runs a command that the same part registered as the person's own act, such as a change that was typed in a cell, with
;; what is chosen there; gives 'done, 'running when it takes longer, what became of it, or in words why it failed, which the person is told too.
;; goes!: takes what the view does to go to a place of the document, which is one that the kind's entry of `searched-places` named.
;; keep-place!: is told where the person is, such as a slide, in words and numbers of the view's own, in the form that goes! takes. place-left: gives that again when the file is opened
;; the next time, or #f. The file may have changed since, and what is given may be of an older version of the part: look at it before using it.
;; leaving!: right before the view goes elsewhere in the document by a link of its own, so that Go Back leads here. follow-link!: opens the target of a link that the person clicked or
;; pressed, beside the words that show for it, by the rules for all links (links.rkt): the person is asked first when the words name another address.
(struct document-pane (view value derived chosen! commands! attach! run! goes! place-left keep-place! leaving! follow-link!))

;; What an entry of the kind `text-beside` gives (document-pane.rkt). when: the name of an entry of `derived`: it shows for a document of which that gives something. off: a mode of the view
;; in which it does not. alone: a mode in which it shows in place of the text, or #f. make: gives an element-view, from a document-pane, of which only the value, what is derived, commands!, attach!,
;; run! and follow-link! do something here, a signal of where the caret is, what puts the caret somewhere, or with a second place selects what is between them, and whether it shows alone.
(struct beside-view (when off alone make) #:guard (lambda (when off alone make _name) (values when off alone (hand make))))

;; ---- what is computed from a document -----------------------------------------------------------------

;; An entry of the kind `derived` (derived.rkt), for a part with (documents read). compute: from the document's value, in the background,
;; once nothing has changed it for `pause` milliseconds. An entry of `text-decorations` is given the document's record, and finds
;; what was computed in its document-record-derived, under the entry's name.
;; of: 'record for one that is given the document's record instead, which also says its kind and its file. when: a setting that is on or off, and
;; where it is off nothing is computed or kept. paper?: whether what is printed can show it. Print waits for all that can, so say #f for what only marks something on the screen.
(struct derived (compute pause of when paper?) #:transparent)
;; derive-again!: for one that rests on something beside the document, such as a dictionary, when that is another. What the entries of this name
;; give is worked out again in every document.
(define (make-derived compute pause #:of [of 'value] #:when [when #f] #:paper? [paper? #t]) (derived compute pause of when paper?))

;; ---- the checks of a part ------------------------------------------------------------------------------

;; What went wrong is given and not raised, since a part that fails too often is turned off.
(define ((part-check proc)) (with-handlers ([exn:fail? exn-message]) (proc) #f))
(define (expect is wanted) (let ([problem (not-as-expected is wanted)]) (when problem (raise-user-error problem))))
(define (not-as-expected is wanted) (and (not (equal? is wanted)) (format "It is ~s and should be ~s." is wanted)))
;; before: the text of a document of that kind. select: what is selected in it, from and to, or #f for the caret at the start. after: its text when the command has run.
(struct command-check (command before after select kind arguments) #:transparent)
(define (make-command-check command before after #:select [select #f] #:kind [kind 'text] #:arguments [arguments '()])
  (when (and select (not (<= (car select) (cadr select) (string-length before)))) (raise-argument-error 'command-check "a place in the text" select))
  (command-check command before after select kind arguments))

;; ---- the session --------------------------------------------------------------------------------------

;; What the service `session` is asked about: a file that is open in a view. ranges: what is selected, each from where to where;
;; main: which of them is the main one. scroll: how far down, as the view keeps it. Prefab, since the session is written as it is.
(struct place (view path ranges main scroll) #:prefab)

;; ---- panels (docs/SERVICES.md §7.7) ------------------------------------------------------------------

;; A heading of a document, and the value of its row in the outline: a command takes it, and as text it is its title.
(struct outline-entry (level title position)
  #:transparent
  #:methods gen:presentable [(define (present-text e) (outline-entry-title e))])

;; A file that was put in a text (brought-in.rkt).
(struct arrived-file (name target beside? picture?) #:transparent)
;; A link in a text (links.rkt): where it stands, where it goes, written as in Markdown, and the words that show for it.
(struct document-link (from to target words) #:transparent)
;; One that runs a command of the part that found it, such as opening what is attached to a message. target: what a pointer that rests on it is told.
(struct command-link document-link (command arguments) #:transparent)
;; One that a click without a key presses, such as the box of a task. The pointer is told nothing about it.
(struct pressed-link command-link () #:transparent)

;; Something said about a place of a document, beside its text: a comment, or a footnote's words. title: who said it and when, or which
;; note it is. name: what its part knows it by, so that a command of the part's can tell which one it was given, or #f. The value of its rows in the
;; panel Comments: a command takes it, and as text it is all of it.
(struct margin-note (title words position name)
  #:transparent
  #:methods gen:presentable [(define (present-text n) (string-append (margin-note-title n) ": " (margin-note-words n)))])
(define-presentation-type margin-note
  #:contract margin-note? #:noun "comment" #:default 'go-to-note #:examples (list (margin-note "A. Doe" "Is this realistic?" 0 #f))
  #:doc "A comment or a footnote of the document in front.")

;; An earlier version of the document in front, as the service `versions` lists it (version-commands.rkt). id: what the service knows it by. time: when it was saved,
;; in seconds. name: what the person called it. original?: what the file was before Rackmac first wrote it.
(struct kept-version (id time size name original?)
  #:transparent
  #:methods gen:presentable
  [(define (present-title v) (time-in-words (kept-version-time v)))
   (define (present-text v) (string-append (present-title v) (if (string=? (called v) "") "" (string-append ": " (called v)))))
   (define (present-key v) (kept-version-id v))
   (define (present-cells v) (list (present-title v) (called v)))])
(define (called v) (or (kept-version-name v) (if (kept-version-original? v) "Before Rackmac changed it" "")))
(define-presentation-type kept-version
  #:contract kept-version? #:noun "version" #:default 'open-version #:examples (list (kept-version 1 1790000000 12 "Sent to the client" #f))
  #:doc "An earlier version of the document in front.")

;; A row that is not simply the value it stands for: what the services `outline` and `folders` answer with, and what the value of any
;; panel may have among its parts. cells: its words, the title first. value: what commands are given for it, or #f for the row itself.
;; children: the rows below it. open?: whether those show at first.
(struct panel-item (key cells value children open?)
  #:transparent
  #:methods gen:presentable
  [(define (present-title i) (if (null? (panel-item-cells i)) "" (car (panel-item-cells i))))
   (define (present-text i) (present-title i))
   (define (present-key i) (panel-item-key i))
   (define (present-cells i) (panel-item-cells i))
   (define (present-parts i) (list->treelist (panel-item-children i)))])

;; A task in one of the person's notes, as the service `today` is given it. note: the note's name. due: its day in words, such as "Friday", or #f. days: from today
;; until then, less than 0 when it is late, or #f. warn: how many days before that it wants to be seen, or #f. starts: the days until it can be begun, or #f.
;; waits: the names of the tasks that have to be done before.
(struct open-task (text note due days warn starts priority state waits) #:transparent)
(struct text-task (place title due start warn priority state) #:transparent)
(struct task-format (find change add dates) #:transparent)
(struct text-date (place title what task? day time end-time repeats lead) #:transparent)
(struct line-break (edits caret label))
(struct section-format (find headings move) #:transparent)
(struct archive-format (finished archive) #:transparent)

;; What the service `panels` is asked to draw. It is given the words of the rows, and not what they stand for.
;; rows: a signal of the panel-rows that show; source: a signal of the same as the source of a list-view, whose items they are.
;; at: a signal of the key of the row the keyboard is at, or #f, and chosen: one of the set of the chosen rows' keys. The view sets both.
;; finding?: a signal, whether only rows with some words show. open: does what opening the row with this key does.
;; tick!: does what the box of the row with this key does, or #f in a panel without boxes; ticked: a signal of the set of the keys whose box was just ticked.
(struct panel-request (title columns activate-on empty rows source at chosen finding? open ticked tick!) #:transparent)
;; opens?: whether opening it does something; otherwise the view may show or hide the rows below it. box?: whether it has a box to tick.
(struct panel-row (key cells children open? opens? box?) #:transparent)

;; What the service `calendar` is asked to draw. Signals: month, the year and the month that show, as a pair; marks, a hash from each day of it on which something is due or happens, such as
;; "2027-01-08", to how many things; today; and chosen, the day that the panel Today shows, or #f. turn! shows another month, and choose! shows a day in Today.
;; in-words: gives the whole of a day as this computer writes it.
(struct calendar-request (month marks today chosen turn! choose! in-words) #:transparent)

(define (document-name record)
  (define source (document-record-source record))
  (and source
       (let-values ([(_folder name _dir?) (split-path source)])
         (and (path? name) (path->string name)))))
