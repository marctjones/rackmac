#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base racket/treelist rackmac-kernel rackmac-kernel/window))

@(define ev (make-base-eval))
@; What a program with a window does before anything here: loads the shipped parts, opens a document, and says what is on screen.
@(ev '(begin
        (require rackmac-kernel rackmac-kernel/part/documents rackmac-kernel/part/text
                 racket/contract/base racket/treelist racket/list racket/file)
        (define home-folder (make-temporary-directory))
        (define shipped (build-path (collection-path "rackmac-kernel") 'up "rackmac-parts"))
        (set-kernel-home! #:file (build-path home-folder "kernel.rktd") #:shipped shipped)
        (define-values (shipped-parts _questions)
          (load-parts! (for/list ([name '("documents" "history" "settings" "text")]) (build-path shipped name))))
        (define (text string) (make-document (string->rope string)))
        (void (register! 'document-kind 'text
                         (make-document-kind 'text #:value/c document?
                                             #:decode (lambda (bytes #:source [source #f]) (make-document (bytes->rope bytes)))
                                             #:encode (lambda (v) (rope->bytes (document-text v)))
                                             #:empty (lambda () (text "")) #:examples (list (text "a")) #:doc "Text.")))
        (call-service 'settings 'open #f)
        (define note (call-service 'documents 'open 'text (text "hello")))
        (define (on-screen)
          (define documents
            (for/hasheqv ([(number r) (in-hash (open-documents))] #:when (record? r))
              (values number (new-document-record number (record-kind r) (record-value r) #f #:version (record-version r)))))
          (workspace documents (list->treelist (sort (hash-keys documents) <)) #f 'main (hash 'main (make-view-state note)) (treelist)
                     (for/sum ([r (in-hash-values documents)]) (add1 (document-record-version r)))))
        (void (register! 'workspace-source 'manual on-screen))))

@title{rackmac-kernel: the kernel of Rackmac}
@author["marctjones"]

@defmodule[rackmac-kernel]

The kernel is what every part of Rackmac is built on: a @tech{registry} that holds everything
parts add, @tech{services} that can be replaced while their values stay, @tech{commands} with typed arguments,
one rule that says which entry applies where, owners that do no more than they were given, and a loop that keeps
typing fast. Documents, undo, text and settings are not in it: they are shipped parts, which provide the services
@racketidfont{documents}, @racketidfont{history} and @racketidfont{settings}. The kernel has no GUI and needs only
@racketmodname[racket/base] and the text package.

Everything below but the last section is provided by @racketmodname[rackmac-kernel], and each section names a smaller
module that provides its part. The examples have the shipped parts loaded, and a document @racketidfont{note} on
screen, in a view named @racketidfont{main}. @racketidfont{text-change}, @racketidfont{snapshot-value} and the like are
what parts have as @tt{rackmac/text} and @tt{rackmac/documents}.

A first look: a command that puts a sign at the start of a note, run as a menu would run it, and
undone.

@examples[#:eval ev #:label #f
(define-command (shout [sign string-type])
  #:title "Shout"
  #:help "Puts a sign at the start of the note."
  (define now (call-service 'documents 'read (context-document ctx)))
  (call-service 'documents 'commit-one (context-document ctx) (snapshot-version now)
                (text-change (snapshot-value now) (list (list 0 0 sign)))
                (hasheq 'label "Shouting"))
  (void))
(define (here) (make-context (current-workspace) #:view 'main))
(run-command 'shout (here) #:arguments '("! "))
(define (words) (presented-text->string (present-text (workspace-ref (current-workspace) note))))
(words)
(call-service 'history 'undo note)
(words)
]

@table-of-contents[]

@; ===================================================================================================
@section[#:tag "values"]{Documents and the workspace}

@defmodule[rackmac-kernel/value]

A @deftech{document} is any value of a @deftech{document kind}, which says how such values are read from a file and
written to one. The open documents are kept by the service @racketidfont{documents}, and each is named by its number. The
@deftech{workspace} is one value that says what is open and how it is arranged at one moment: every document, the
views on them and the messages shown to the person.

@defproc[(make-document-kind [name symbol?]
                             [#:value/c value/c flat-contract?]
                             [#:decode decode (->* (bytes?) (#:source (or/c #f path?)) any/c)]
                             [#:encode encode procedure?]
                             [#:empty empty (-> any/c)]
                             [#:examples samples list?]
                             [#:doc doc string?]
                             [#:parent parent (or/c #f symbol?) #f]
                             [#:files files (listof string?) '()]
                             [#:round-trip round-trip (or/c 'exact 'lossy) 'exact]
                             [#:keeps-file? keeps-file? boolean? #f]
                             [#:read-only? read-only? boolean? #f]
                             [#:late? late? boolean? #f])
         document-kind?]{
A kind of document. The empty value and every example are shown, encoded and decoded again here, so a kind that cannot
show or keep its own examples is refused at once: what is decoded must show the same text and, unless
@racket[round-trip] is @racket['lossy], encode to the same bytes.
@racket[files] are the names of its files, as patterns. @racket[parent] is the kind this one is a special case of: what
is registered for the parent applies to the child.

@racket[encode] takes a value and gives bytes. With @racket[keeps-file?], for a kind whose values do not say all that is in their
files, it also takes the bytes that the document was read from, or @racket[#f]. @racket[decode] may give a string instead of a
value: why the file cannot be shown. A kind that is @racket[read-only?] can be shown and not changed.

With @racket[late?] the empty value is not made and checked here, but each time one is asked for.

@examples[#:eval ev
(struct tally (count)
  #:transparent
  #:methods gen:presentable
  [(define (present-text t) (number->string (tally-count t)))])
(define (tally->bytes t) (string->bytes/utf-8 (number->string (tally-count t))))
(define tally-kind
  (make-document-kind 'tally
    #:value/c tally?
    #:decode (lambda (bytes #:source [source #f])
               (tally (string->number (bytes->string/utf-8 bytes))))
    #:encode tally->bytes
    #:empty (lambda () (tally 0))
    #:examples (list (tally 12))
    #:files '("*.tally")
    #:doc "A number that is counted up."))
(register! 'document-kind 'tally tally-kind)
(eval:error
 (make-document-kind 'forgetful
   #:value/c tally?
   #:decode (lambda (bytes #:source [source #f]) (tally 0))
   #:encode tally->bytes
   #:empty (lambda () (tally 0))
   #:examples (list (tally 12))
   #:doc "Forgets."))
]}

@defstruct*[document-kind ([name symbol?] [parent (or/c #f symbol?)] [value/c flat-contract?]
                           [decode procedure?] [encode procedure?] [empty (-> any/c)] [files (listof string?)]
                           [examples (non-empty-listof any/c)] [doc string?]
                           [round-trip (or/c 'exact 'lossy)] [methods (or/c #f hash?)]
                           [keeps-file? boolean?] [read-only? boolean?])
            #:omit-constructor]{
What @racket[make-document-kind] makes. @racket[methods] is for the kinds that parts define.

@examples[#:eval ev
(document-kind-files tally-kind)
((document-kind-decode tally-kind) #"7")
((document-kind-encode tally-kind) (tally 8))
]}

@deftogether[(
@defproc[(document-number? [v any/c]) boolean?]
@defproc[(root? [v any/c]) boolean?]
)]{
Whether a value can name an open document: the number that the service @racketidfont{documents} gave when it was opened,
which no other gets while Rackmac runs. A @deftech{root} is what an @racket[address] starts from: a document's number, or
@racket['workspace].

@examples[#:eval ev
(document-number? note)
(root? 'workspace)
]}

@deftogether[(
@defstruct*[document-record ([ref document-number?] [kind symbol?] [value any/c]
                             [version exact-nonnegative-integer?] [source (or/c #f path?)]
                             [content-version exact-nonnegative-integer?]
                             [saved-version (or/c #f exact-nonnegative-integer?)]
                             [modes (listof symbol?)] [derived (and/c hash? immutable?)]
                             [origin (or/c #f origin?)])]
@defstruct*[origin ([bytes bytes?] [value any/c])]
@defproc[(new-document-record [ref document-number?] [kind symbol?] [value any/c] [source (or/c #f path?)]
                              [#:version version exact-nonnegative-integer? 0]
                              [#:origin origin (or/c #f origin?) #f])
         document-record?]
)]{
What is known of an open document. @racket[kind], @racket[value] and @racket[version], which counts its changes, are as the
service @racketidfont{documents} has them. The rest is known by whoever has the window: the file; the
version of the last change that was somebody's work, not made in the background; the content version that needs no saving,
or @racket[#f] when the content is on no disk; the modes that are on; what was computed from the document, by name; and,
for a kind that keeps its file, the @racket[origin]: the bytes that were read and the value they gave.
@racket[new-document-record] makes one that is saved, with no modes.

@examples[#:eval ev
(define record (workspace-document (current-workspace) note))
(document-record-kind record)
(document-record-version record)
(document-record-derived (new-document-record 7 'tally (tally 1) #f))
]}

@defproc[(same-value? [a any/c] [b any/c]) boolean?]{Whether two values of a document are the same content, however each came to be.

@examples[#:eval ev
(same-value? (tally 7) (tally 7))
(same-value? (tally 7) (tally 8))
]}

@deftogether[(
@defproc[(read-document [kind document-kind?] [bytes bytes?] [path (or/c #f path?)]) (values any/c (or/c #f origin?))]
@defproc[(document->bytes [kind document-kind?] [value any/c] [origin (or/c #f origin?)]) bytes?]
)]{
From a file's bytes to a value and back. A document that is as it was read gives its file's own bytes. When the kind says why a file
cannot be shown, @racket[read-document] raises an error with those words, for the person.

@examples[#:eval ev
(define-values (count from) (read-document tally-kind #"7" #f))
(document->bytes tally-kind count from)
]}

@defproc[(document-modified? [record document-record?]) boolean?]{
Whether there is something to save: the content version is not the saved one.

@examples[#:eval ev
(document-modified? record)
(document-modified? (struct-copy document-record record [saved-version #f]))
]}

@deftogether[(
@defstruct*[workspace ([documents (and/c hash? immutable?)] [order treelist?] [layout any/c]
                       [focus (or/c #f view-id?)] [views (and/c hash? immutable?)] [messages treelist?]
                       [version exact-nonnegative-integer?])]
@defthing[empty-workspace workspace?]
)]{
What is open. @racket[documents] maps numbers to records, @racket[order] has the numbers of those with a tab,
@racket[views] maps view ids to @racket[view-state]s, and @racket[layout] is the window's own data. Two workspaces that
differ have different versions. Nothing is open in the empty one.

@examples[#:eval ev
(define w (current-workspace))
(treelist-length (workspace-order w))
(hash-keys (workspace-views w))
(workspace-focus empty-workspace)
]}

@deftogether[(
@defproc[(current-workspace) workspace?]
@defproc[(open-documents) (and/c hash? immutable?)]
)]{
The workspace as it is now: what the newest entry of the kind @racket['workspace-source] answers, a procedure that only
the program with the window may register, or without one the documents alone. It is a value: what is read from it stays as
it was. @racket[open-documents] is what the provider of the service @racketidfont{documents} keeps, read without calling
it: a hash from each number to its record, with the next number at @racket['next]. While it is @racket[eq?] to what it was,
no document has changed.

@examples[#:eval ev
(workspace? (current-workspace))
(define before-that (open-documents))
(run-command 'shout (here) #:arguments '("? "))
(eq? (open-documents) before-that)
(document-record-version (workspace-document w note))
]}

@deftogether[(
@defproc[(workspace-document [w workspace?] [ref document-number?]) (or/c #f document-record?)]
@defproc[(workspace-ref [w workspace?] [root root?]) any/c]
)]{
A document's record, or @racket[#f] when it is not open; and the value of a root, which must be open.

@examples[#:eval ev
(workspace-document w 1000)
(presented-text->string (present-text (workspace-ref w note)))
(eq? (workspace-ref w 'workspace) w)
]}

@deftogether[(
@defstruct*[view-state ([ref document-number?] [presentation symbol?] [selection any/c] [scroll any/c]
                        [modes (listof symbol?)] [folds list?])
            #:omit-constructor]
@defproc[(make-view-state [ref document-number?] [#:presentation presentation symbol? 'text]
                          [#:selection selection any/c #f] [#:scroll scroll any/c #f]
                          [#:modes modes (listof symbol?) '()] [#:folds folds list? '()])
         view-state?]
@defproc[(view-id? [v any/c]) boolean?]
)]{
One view of a document: how it is shown, what is selected, which modes are on in it and what it folds, which the
shell keeps there as it likes. A view id is a symbol or a number.

@examples[#:eval ev
(view-state-presentation (make-view-state note))
(view-state-modes (make-view-state note #:modes '(focus)))
(view-state-folds (make-view-state note))
(view-id? 'main)
]}

@deftogether[(
@defstruct*[message ([text string?] [level (or/c 'info 'warning 'error)] [owner owner?])
            #:omit-constructor]
@defproc[(make-message [text string?] [#:level level (or/c 'info 'warning 'error) 'info]) message?]
@defthing[message-limit exact-nonnegative-integer?]
)]{
Words for the person. The owner is whoever's code makes the message; it cannot be given. A workspace keeps the newest
@racket[message-limit] of them.

@examples[#:eval ev
(define m (make-message "Saved." #:level 'info))
(message-text m)
(message-owner m)
message-limit
]}

@; ===================================================================================================
@section[#:tag "presentation"]{Showing values as text}

@defmodule[rackmac-kernel/presentation]

Every value that a person may meet can be shown as text. That text is enough to read it, search it,
copy it and hear it; richer views are added beside it.

@defidform[gen:presentable]{
The generic interface of values that can be shown. Any of its methods is enough: the others are worked
out from it. Racket's own strings, symbols, numbers, booleans, characters, paths, lists, vectors,
treelists and hashes can be shown already.

@examples[#:eval ev
(struct todo (title done? parts)
  #:transparent
  #:methods gen:presentable
  [(define (present-title t) (todo-title t))
   (define (present-cells t) (list (if (todo-done? t) "[x]" "[ ]") (todo-title t)))
   (define (present-parts t) (list->treelist (todo-parts t)))])
(define move (todo "Move" #f (list (todo "Pack" #t '()) (todo "Call" #f '()))))
(display (presented-text->string (present-text move)))
]}

@deftogether[(
@defproc[(presentable? [v any/c]) boolean?]
@defproc[(presentable-implements? [v presentable?] [method symbol?] ...) boolean?]
@defproc[(present-text [v presentable?]) presented-text/c]
@defproc[(present-title [v presentable?]) string?]
@defproc[(present-parts [v presentable?]) treelist?]
@defproc[(present-key [v presentable?]) any/c]
@defproc[(present-cells [v presentable?]) (listof string?)]
@defproc[(present-part-ref [v presentable?] [key any/c]) any/c]
)]{
The whole value as text; one line of at most 80 characters; its parts, in order; what names it among
its siblings; its columns, in a table; and the part with a key, or @racket[#f]. The first two never
raise: a value whose method fails is shown as a stand-in (see @racket[stand-in-text]).

@examples[#:eval ev
(present-title move)
(present-cells move)
(treelist-length (present-parts move))
(present-key "a string is its own key")
(present-part-ref (hash 'size 3) 'size)
(present-text (hash 'size 3 'colour "red"))
(presentable-implements? move 'present-parts)
(presentable-implements? move 'text->value)
(presentable? (box 1))
]}

@deftogether[(
@defthing[presented-text/c flat-contract?]
@defproc[(presented-text->string [t presented-text/c]) string?]
)]{
What @racket[present-text] gives: a string, or a rope for a value that is long; and either as a string.

@examples[#:eval ev
(presented-text->string (present-text (text "a rope")))
((flat-contract-predicate presented-text/c) "a string")
]}

@defproc[(parts->text [parts (sequence/c presentable?)]) string?]{
The text of several values, a line for each, with a value's own parts indented below it.

@examples[#:eval ev
(display (parts->text (list move (todo "Rest" #f '()))))
]}

@deftogether[(
@defproc[(text->value [v presentable?] [text string?])
         (or/c presentable? (non-empty-listof text-problem?))]
@defstruct*[text-problem ([start exact-nonnegative-integer?] [end exact-nonnegative-integer?]
                          [message string?])]
)]{
For a value that can be edited as text: the value that @racket[text], an edited form of its text, stands
for, or what is wrong with it and where.

@examples[#:eval ev
(struct age (years)
  #:transparent
  #:methods gen:presentable
  [(define (present-text a) (number->string (age-years a)))
   (define (text->value a text)
     (define n (string->number text))
     (if n (age n) (list (text-problem 0 (string-length text) "not a number"))))])
(text->value (age 3) "4")
(map text-problem-message (text->value (age 3) "four"))
(text-problem 0 4 "not a number")
]}

@deftogether[(
@defproc[(stand-in-text [v any/c]) string?]
@defproc[(stand-in-text? [v any/c]) boolean?]
)]{
What is shown for a value that cannot show itself, and whether a text is that. A test of a kind should
check that none of its examples is shown so.

@examples[#:eval ev
(struct broken () #:methods gen:presentable [(define (present-text b) (error "oops"))])
(stand-in-text? (present-text (broken)))
(equal? (present-text (broken)) (stand-in-text (broken)))
]}

@subsection{Values on screen}

@defmodule[rackmac-kernel/presented]

@deftogether[(
@defstruct*[presented ([value presentable?] [address address?] [version exact-nonnegative-integer?]
                       [type (or/c #f symbol?)])]
@defstruct*[address ([root root?] [path list?])]
)]{
A value as it is on screen, with where it lives. An address is a root and the keys of the parts on the
way down from it, as @racket[present-key] gives them.

@examples[#:eval ev
(define row (presented move (address 'workspace '(tasks 1)) 0 'todo))
(present-title row)
(address-path (presented-address row))
]}

@deftogether[(
@defproc[(present-root [w workspace?] [ref document-number?] [#:type type (or/c #f symbol?) 'document])
         (or/c #f presented?)]
@defproc[(resolve-address [w workspace?] [a address?]) any/c]
@defproc[(refresh-presented [w workspace?] [p presented?]) (or/c #f presented?)]
@defproc[(root-version [w workspace?] [root root?]) (or/c #f exact-nonnegative-integer?)]
)]{
An open document as something on screen; the value that is at an address now, or @racket[#f]; and a
presented value brought up to date, or @racket[#f] when it is gone. A value whose address no document
holds, such as a search result, stays as it is. The version of a document that is not open is @racket[#f].

@examples[#:eval ev
(define shown (present-root (current-workspace) note))
(presented-type shown)
(run-command 'shout (here) #:arguments '("# "))
(define now (refresh-presented (current-workspace) shown))
(presented-text->string (present-text (document-record-value (presented-value now))))
(document-record? (resolve-address (current-workspace) (address note '())))
(root-version (current-workspace) note)
(root-version (current-workspace) 1000)
]}

@deftogether[(
@defstruct*[subject ([focus (or/c #f presented?)] [selection (listof presented?)]
                     [range (or/c #f text-range?)])]
@defthing[no-subject subject?]
@defstruct*[text-range ([ref document-number?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])]
)]{
What a command is about: the thing in focus, the things selected, and the text selected, any of which
may be missing.

@examples[#:eval ev
(subject-focus (subject row '() #f))
(subject-selection no-subject)
(present-text (text-range note 0 4))
]}

@subsection{Presentation types}

@defmodule[rackmac-kernel/presentation-type]

A @deftech{presentation type} is a named contract that says what an argument of a command must be, and
so which things on screen a command can be used on.

@defform[(define-presentation-type name #:contract contract #:noun noun option ...)
         #:grammar [(option (code:line #:parent parent) (code:line #:read read)
                            (code:line #:candidates candidates) (code:line #:default command)
                            (code:line #:reference reference) (code:line #:dereference dereference)
                            (code:line #:examples samples) (code:line #:doc doc))]
         #:contracts ([contract flat-contract?] [noun string?] [parent (or/c #f symbol?)]
                      [read (-> string? any/c)] [candidates (-> context? any/c)]
                      [command symbol?] [reference (-> any/c workspace? any/c)]
                      [dereference (-> any/c workspace? any/c)] [samples list?] [doc string?])]{
Registers a type and binds @racketidfont{name-type}. @racket[noun] is what a person calls such a thing.
@racket[read] turns what was typed into a value or @racket[#f]; @racket[candidates] lists values to
choose from; @racket[command] is what Enter or a double click does. @racket[reference] and
@racket[dereference] write a value in a recording and find it again. The type and its parent must
accept every one of the examples.

@examples[#:eval ev
(define-presentation-type todo
  #:contract todo? #:noun "task" #:examples (list move) #:default 'finish)
(presentation-type-accepts? todo-type move)
(eval:error
 (let () (define-presentation-type odd #:contract odd? #:noun "odd number" #:examples '(2)) odd-type))
]}

@deftogether[(
@defstruct*[presentation-type ([name symbol?] [contract flat-contract?] [parent (or/c #f symbol?)]
                               [noun string?] [read (or/c #f procedure?)]
                               [candidates (or/c #f procedure?)] [default (or/c #f symbol?)]
                               [reference (or/c #f procedure?)] [dereference (or/c #f procedure?)]
                               [examples list?] [doc (or/c #f string?)])
            #:omit-constructor]
@defproc[(presentation-type-accepts? [t presentation-type?] [v any/c]) boolean?]
@defproc[(presentation-type-ancestors [t presentation-type?] [r registry?]) (listof symbol?)]
)]{
A type, whether it takes a value, and the names of its parents, nearest first.

@examples[#:eval ev
(presentation-type-noun todo-type)
((presentation-type-read number-type) "12")
(presentation-type-ancestors string-type (current-registry))
]}

@deftogether[(
@defthing[value-type presentation-type?]
@defthing[text-type presentation-type?]
@defthing[string-type presentation-type?]
@defthing[symbol-type presentation-type?]
@defthing[number-type presentation-type?]
@defthing[boolean-type presentation-type?]
@defthing[document-type presentation-type?]
@defthing[text-range-type presentation-type?]
@defthing[file-to-read-type presentation-type?]
@defthing[file-to-write-type presentation-type?]
@defthing[folder-to-read-type presentation-type?]
@defthing[folder-to-write-type presentation-type?]
)]{
The types the kernel has: anything that can be shown, a string or a rope, a string, a name, a number,
yes or no, an open document (its @racket[document-record]), a @racket[text-range], and a file or a folder, which is
a @tech{grant} and never a path.

@examples[#:eval ev
(for/list ([t (list value-type text-type string-type symbol-type
                    number-type boolean-type document-type text-range-type
                    file-to-read-type file-to-write-type folder-to-read-type folder-to-write-type)])
  (cons (presentation-type-name t) (presentation-type-noun t)))
]}

@defproc[(one-of-type [noun string?] [texts (or/c (non-empty-listof string?) (-> context? (listof string?)))]) presentation-type?]{
A type for an argument whose value is one of a few texts. It is not registered: to others the value is a string. A procedure gives the texts that there
are when a person is asked, and then the type accepts any string.

@examples[#:eval ev
(define order-type (one-of-type "order" '("A to Z" "Z to A")))
(presentation-type-accepts? order-type "Z to A")
(presentation-type-accepts? order-type "By length")
]}

@subsection{Richer presentations}

@defmodule[rackmac-kernel/presentations]

@deftogether[(
@defform[(define-presentation name #:for type #:title title #:view view maybe-priority)
         #:grammar [(maybe-priority code:blank (code:line #:priority priority))]]
@defstruct*[presentation ([name symbol?] [for symbol?] [title string?] [view any/c] [priority real?])
            #:omit-constructor]
@defproc[(presentations-for [p presented?] [chain scope-chain?]) (listof presentation?)]
)]{
Another way to show values of a type, which the person can switch to. The kernel keeps the view and
never calls it; the shell does. @racket[presentations-for] gives those for a value, best first.

@examples[#:eval ev
(define-presentation board
  #:for 'todo #:title "Board" #:view (lambda (p) (list 'board (present-title p))))
(presentation-priority board)
(map presentation-title (presentations-for row (context-scope (here))))
]}

@deftogether[(
@defform[(define-inline-presentation name #:for type #:size size #:draw draw maybe-replace)
         #:grammar [(maybe-replace code:blank (code:line #:replace? replace?))]
         #:contracts ([size (-> any/c any/c (values real? real?))]
                      [draw (-> any/c any/c real? real? any/c any)])]
@defstruct*[inline-presentation ([name symbol?] [for symbol?] [size procedure?] [draw procedure?]
                                 [replace? boolean?])
            #:omit-constructor]
)]{
Something drawn for a value inside a text view, in place of its text or beside it.

@examples[#:eval ev
(define-inline-presentation checkbox
  #:for 'todo #:size (lambda (v context) (values 12 12)) #:draw void)
(inline-presentation-replace? checkbox)
]}

@; ===================================================================================================
@section[#:tag "registry"]{The registry}

@defmodule[rackmac-kernel/registry]

The @deftech{registry} is one immutable value that holds everything parts add: commands, keys,
settings, document kinds and the rest. Each entry knows its owner, so ending a part leaves
the registry as it was.

@defform[(register! kind key value maybe-scope maybe-doc)
         #:grammar [(maybe-scope code:blank (code:line #:scope scope))
                    (maybe-doc code:blank (code:line #:doc doc))]
         #:contracts ([kind symbol?] [key any/c] [value any/c] [scope scope?] [doc string?])]{
Adds an entry of a kind, for whoever's code is running, and gives its id. The key and the value are
checked against the kind's contracts. Every procedure in the value will run as its owner, whoever
calls it. The options may come anywhere, and used as an expression @racket[register!] is a procedure
with the same arguments.

@examples[#:eval ev
(define id (register! 'key-binding (key-chord "Mod+E") (invocation-template 'shout '("! "))
                      #:doc "Shouts."))
(eval:error (register! 'key-binding "Mod+E" 'shout))
(eval:error (register! 'no-such-kind 'a 1))
]}

@defproc[(unregister! [id entry-id?]) void?]{
Takes out an entry. A part may take out only its own.

@examples[#:eval ev
(unregister! id)
(registry-lookup 'key-binding (key-chord "Mod+E"))
]}

@defproc[(register-in-place! [kind symbol?] [key any/c] [value any/c] [#:scope scope scope? 'global]) void?]{
Registers an entry in the place of the one that the same owner has under that kind, key and scope. So a form that is run again, as a definition that was changed is, leaves one entry.

@examples[#:eval ev
(register-in-place! 'key-binding (key-chord "Mod+Shift+E") (invocation-template 'shout '("?")))
(register-in-place! 'key-binding (key-chord "Mod+Shift+E") (invocation-template 'shout '("! ")))
(length (registry-entries 'key-binding (key-chord "Mod+Shift+E")))
]}

@defproc[(entry-id? [v any/c]) boolean?]{
Whether a value is the id of an entry, as @racket[register!] gives.

@examples[#:eval ev
(entry-id? id)
]}

@defstruct*[entry ([id entry-id?] [kind symbol?] [key any/c] [value any/c] [scope scope?]
                   [owner owner?] [site (or/c #f srcloc?)] [doc (or/c #f string?)])
            #:omit-constructor]{
An entry. @racket[site] is where in the source it was registered.

@examples[#:eval ev
(define e (registry-lookup 'command 'shout))
(entry-doc e)
(entry-owner e)
]}

@deftogether[(
@defproc[(registry-entries [kind symbol?] [key any/c]) (listof entry?)]
@defproc[(registry-lookup [kind symbol?] [key any/c]) (or/c #f entry?)]
)]{
The entries of a kind now, or of one key of it when @racket[key] is given, newest first; and the
newest one, whatever its scope. To find the one that applies somewhere, use @racket[resolve].

@examples[#:eval ev
(map entry-key (registry-entries 'service-slot))
(length (registry-entries 'command 'shout))
]}

@deftogether[(
@defproc[(current-registry) registry?]
@defproc[(registry? [v any/c]) boolean?]
@defproc[(registry-generation [r registry?]) exact-nonnegative-integer?]
@defproc[(registry-evt [generation exact-nonnegative-integer?]) evt?]
)]{
The registry as it is now, the number of changes it has seen, and an event that is ready when there
have been more, for rebuilding a menu.

@examples[#:eval ev
(define r (current-registry))
(registry? r)
(define more (registry-evt (registry-generation r)))
(sync/timeout 0 more)
(define extra (register! 'undo-action 'nothing void))
(registry? (sync/timeout 0 (registry-evt (registry-generation r))))
(unregister! extra)
(equal? r (current-registry))
]}

@deftogether[(
@defform[(define-registry-kind name #:key key/c #:value value/c #:doc doc option ...)
         #:grammar [(option (code:line #:combine combine) (code:line #:role role)
                            (code:line #:prepare prepare) (code:line #:access access)
                            (code:line #:shared? shared?) (code:line #:taken taken))]]
@defstruct*[registry-kind ([name symbol?] [key/c contract?] [value/c contract?]
                           [combine (or/c 'resolve 'all)] [doc string?]
                           [role (or/c 'callback 'command 'service 'data 'task)]
                           [prepare (or/c #f procedure?)]
                           [access (or/c 'anyone 'kernel request? procedure?)] [shared? boolean?]
                           [taken (or/c 'refuse 'leave-out)])
            #:omit-constructor]
)]{
A new extension point, which others can then @racket[register!] for. Binds @racketidfont{name-kind}.
@racket[combine] says whether the entry that applies best is used or all are. @racket[role] chooses the
limits a part's procedures get. @racket[prepare] is given the registry and the entry, and
gives the value to store or raises. When the kind's owner is unloaded, its entries go with it.

@racket[access] is what a part must have been given to add an entry: nothing for @racket['anyone], a
request, or a procedure that gives one of these for a registry and an entry; for @racket['kernel] no part
may. Whoever has a name first has it: a part that registers it too, in any scope, needs the grant
@racket[(replace (_kind _name))], unless the kind is @racket[shared?] or all its entries apply.
Without it @racket[register!] raises; where @racket[taken] is @racket['leave-out], as for a key, it adds no entry, tells the reporter
and gives @racket[#f].

@examples[#:eval ev
(define-registry-kind greeting #:key symbol? #:value string? #:doc "Words to start a letter with.")
(register! 'greeting 'formal "Dear")
(entry-value (registry-lookup 'greeting 'formal))
(registry-kind-combine greeting-kind)
]}

@defstruct*[left-out ([entry entry?] [for entry?]) #:omit-constructor]{
The detail of a report about an entry that the registry does not have, since the name belongs to the entry @racket[for]:
one that was left out when it was registered, or that was removed when the kernel registered the name.

@examples[#:eval ev
(left-out? (registry-lookup 'greeting 'formal))
]}

@defproc[(entry-wraps [e entry?]) (listof entry?)]{
The wraps around an entry, oldest first. An entry of the kind @racket['wrap] goes around the procedure
of another entry, which its key names; its value is given the procedure and gives another.

@examples[#:eval ev
(define wrap-id
  (register! 'wrap '(command . shout)
             (lambda (shout) (lambda (ctx sign) (shout ctx (string-append sign sign))))))
(length (entry-wraps e))
(run-command 'shout (here) #:arguments '("*"))
(words)
(unregister! wrap-id)
]}

@subsection{Services and reports}

@deftogether[(
@defstruct*[service-slot ([name symbol?] [contract contract?] [default any/c]
                          [deadline (and/c real? positive?)] [scopes (listof symbol?)] [doc string?]
                          [operations (hash/c symbol? operation?)] [cell any/c]
                          [follows (or/c #f symbol?)] [provider-needs (listof request?)])
            #:omit-constructor]
@defproc[(make-service-slot [name symbol?] [contract contract?] [default any/c] [#:doc doc string?]
                            [#:deadline deadline (and/c real? positive?) 20]
                            [#:scopes scopes (listof symbol?) '(everywhere)]
                            [#:operations operations (hash/c symbol? operation?) (hasheq)]
                            [#:cell-form form (or/c #f 'any 'list 'vector 'treelist 'hash 'string 'symbol 'number 'boolean) #f]
                            [#:cell-value value any/c #f]
                            [#:follows follows (or/c #f symbol?) #f]
                            [#:provider-needs provider-needs (listof request?) '()])
         service-slot?]
@defstruct*[operation ([needs (or/c #f 'anyone request?)] [kept? boolean?])]
@defstruct*[provider ([name symbol?] [implementation any/c] [title string?] [cell-grant any/c])
            #:omit-constructor]
@defproc[(make-provider [name symbol?] [implementation any/c] [title string?]) provider?]
@defproc[(service-ref [name symbol?] [chain scope-chain?]) any/c]
@defproc[(set-provider-aside! [name symbol?] [chain scope-chain?] [why string?]) void?]
@defproc[(call-service [name symbol?] [operation symbol?] [argument any/c] ...) any]
)]{
A @deftech{service} is one procedure, or a hash of them by operation, that can be replaced as a whole. A slot declares it, with a
contract and the provider that is always there; others are offered as entries of the kind
@racket['service], and the person's setting @racketidfont{services.name} chooses. A provider that
raises, breaks the contract or takes longer than the deadline, in milliseconds, is passed over for the
default, and after three failures it is set aside. A part offers a provider only with the grant
@racket[(provide _name)], and only the kernel declares a slot.

An @racket[operation] says what a part must have been given to call it: @racket[(call (service _name))] when
@racket[needs] is @racket[#f]. @racket[kept?] is false for an operation that only reads.

@racket[service-ref] gives the implementation that applies in a chain. @racket[call-service] asks a service that is the same
everywhere for one of its operations.

A part must hold each of @racket[provider-needs] to offer itself: they are for what the service hands its provider without asking.
@racket[set-provider-aside!] is for a program that cannot use what a provider gave, such as a view that could not be made: the provider that
applies there is passed over until the next start.

@examples[#:eval ev
(register! 'service-slot 'spell
           (make-service-slot 'spell (-> string? boolean?) (lambda (word) #t) #:deadline 100
                              #:doc "Says whether a word is spelt well."))
(register! 'setting 'services.spell
           (make-setting-spec 'services.spell symbol? 'default #:doc "The speller."))
(register! 'service 'spell
           (make-provider 'strict (lambda (word) (equal? word "word")) "Strict"))
((service-ref 'spell (context-scope (here))) "wrod")
(call-service 'settings 'set 'services.spell 'strict #f)
((service-ref 'spell (context-scope (here))) "wrod")
(service-slot-doc (entry-value (registry-lookup 'service-slot 'clock)))
(operation-kept? (operation 'anyone #f))
(snapshot-kind (call-service 'documents 'read note))
]}

@deftogether[(
@defproc[(appoint-provider! [o owner?] [service symbol?] [#:on-trial? on-trial? boolean? #t]) void?]
@defproc[(appointed-provider [service symbol?]) (or/c #f owner?)]
@defproc[(provider-on-trial? [service symbol?]) boolean?]
@defproc[(accept-provider! [service symbol?]) void?]
@defproc[(restore-provider! [o owner?] [service symbol?]) (listof refused-call?)]
@defproc[(ship-provider! [service symbol?] [part symbol?] [load (-> owner?)]) void?]
@defstruct*[refused-call ([call any/c] [reason exn?]) #:omit-constructor]
)]{
A service with a @racket[_cell-form] keeps its value in the kernel, so the value stays while the part that
provides the service is replaced. It has one provider, which the kernel appoints; there is no default, and a
failure goes to the caller. The part must offer the service and hold the grant to provide it. On trial, the
value from before and the calls from then on, those of operations that are @racket[kept?], are kept: @racket[accept-provider!] drops them, and
@racket[restore-provider!] gives the service back to an earlier provider, which plays the calls again from the
value of before. It gives the calls that no longer fit; the trial goes on until @racket[accept-provider!].

A service that @racket[follows] another was made from the other's value, as the undo steps were from the documents: when the
other goes back to an earlier value, this one does too.

@racket[ship-provider!] says how Rackmac's own provider is loaded: @racket[load] gives its owner, and @racket[part] is its name.
When a service is called and nobody provides it, because the part was ended or none was loaded yet, that provider is loaded and
given the value: after a trial the one from before, with the calls played again, and else the one that is there.

@examples[#:eval ev
(define shelf-home (make-temporary-directory))
(define (write-shelf! id)
  (define folder (build-path shelf-home (symbol->string id)))
  (make-directory folder)
  (with-output-to-file (build-path folder "part.rktd")
    (lambda () (write `(part 1 (id ,id) (provides (service shelf))))))
  (with-output-to-file (build-path folder "main.rkt")
    (lambda ()
      (displayln "#lang rackmac/part")
      (for-each writeln
                '((provide start)
                  (define (start granted)
                    (define cell
                      (provide-service! 'shelf
                                        #:add (lambda (n) (cell-swap! cell (cell-ref cell) (cons n (cell-ref cell))))
                                        #:all (lambda () (cell-ref cell))))
                    (void))))))
  folder)
(register! 'service-slot 'shelf
           (make-service-slot 'shelf hash? #f #:deadline 200 #:doc "Keeps numbers."
                              #:operations (hasheq 'all (operation #f #f))
                              #:cell-form 'list #:cell-value '()))
(define (load-shelf id)
  (define folder (write-shelf! id))
  (define-values (manifest hash) (read-part-manifest folder))
  (load-part! folder #:approval (make-approval hash id '((provide shelf)))))
(define old-shelf (load-shelf 'old-shelf))
(define new-shelf (load-shelf 'new-shelf))
(define (shelf operation . arguments)
  (apply (hash-ref (service-ref 'shelf (context-scope (here))) operation) arguments))
(appoint-provider! (part-owner old-shelf) 'shelf #:on-trial? #f)
(shelf 'add 1)
(appoint-provider! (part-owner new-shelf) 'shelf)
(shelf 'add 2)
(owner-id (appointed-provider 'shelf))
(map refused-call-reason (restore-provider! (part-owner old-shelf) 'shelf))
(accept-provider! 'shelf)
(shelf 'all)
(for-each end-part! (list old-shelf new-shelf))
(ship-provider! 'shelf 'old-shelf (lambda () (delete-directory/files (build-path shelf-home "old-shelf")) (part-owner (load-shelf 'old-shelf))))
(shelf 'all)
(unload-owner! (appointed-provider 'shelf))
(delete-directory/files shelf-home)
]}

@deftogether[(
@defstruct*[report ([level (or/c 'error 'refused 'slow 'stopped 'load-failed 'info)] [owner owner?]
                    [subject any/c] [message string?] [detail any/c])
            #:omit-constructor]
@defproc[(recent-reports [n exact-nonnegative-integer?]) (listof report?)]
)]{
What went wrong, and in whose code, newest first. The service @racketidfont{reporter} is told of each. It is also told of what a part writes to the log itself, which is not here: the level is @racket['info], and the detail @racket['logged-info], @racket['logged-warning] or @racket['logged-error].

@examples[#:eval ev
(define failing (register! 'change-listener 'failing (lambda (commit) (error "no idea"))))
(run-command 'shout (here) #:arguments '("+"))
(define latest-report (first (recent-reports 1)))
(report-level latest-report)
(report-message latest-report)
(unregister! failing)
]}

@; ===================================================================================================
@section[#:tag "scope"]{Scope, settings and keys}

@defmodule[rackmac-kernel/scope]

A @deftech{scope} says where an entry applies. One rule finds the entry to use anywhere: the narrowest
scope wins; in the same scope, what the person set, then the person's own parts, then installed ones, then
shipped ones and the kernel; and then the newest.

@deftogether[(
@defstruct*[scope ([level (or/c 'region 'document 'mode 'kind 'folder 'everywhere)] [value any/c]
                   [kind (or/c #f symbol?)])
            #:omit-constructor]
@defthing[everywhere scope?]
@defproc[(in-folder [folder path-string?] [#:kind kind (or/c #f symbol?) #f]) scope?]
@defproc[(in-kind [kind symbol?]) scope?]
@defproc[(in-mode [mode symbol?] [#:kind kind (or/c #f symbol?) #f]) scope?]
@defproc[(in-document [ref document-number?]) scope?]
@defproc[(in-region [region symbol?] [#:kind kind (or/c #f symbol?) #f]) scope?]
)]{
The scopes, widest first. With @racket[#:kind] a scope is limited to documents of that kind, and wins
over the same scope without.

@examples[#:eval ev
(scope-level everywhere)
(scope-level (in-kind 'text))
(scope-value (in-mode 'focus))
(scope-kind (in-region 'list-item #:kind 'markdown))
(scope-value (in-folder "/tmp/notes"))
(scope-level (in-document note))
]}

@deftogether[(
@defproc[(scope-chain [w workspace?] [r registry?] [view (or/c #f view-id?)]) scope-chain?]
@defproc[(root-scope-chain [w workspace?] [r registry?] [root root?]) scope-chain?]
@defproc[(scope-chain? [v any/c]) boolean?]
@defproc[(scope-chain-levels [chain scope-chain?]) (listof scope?)]
)]{
The scopes that hold at a view's caret, or for a document seen in no view, narrowest first. A chain is
a snapshot: everything resolved in it is resolved in the same workspace and registry.

@examples[#:eval ev
(define chain (scope-chain (current-workspace) (current-registry) 'main))
(map scope-level (scope-chain-levels chain))
(map scope-level (scope-chain-levels (root-scope-chain (current-workspace) (current-registry) 'workspace)))
(scope-chain? chain)
]}

@deftogether[(
@defproc[(resolve [kind symbol?] [key any/c] [chain scope-chain?]) (or/c #f entry?)]
@defproc[(resolve-all [kind symbol?] [key any/c] [chain scope-chain?]) (listof entry?)]
@defproc[(resolve-every [kind symbol?] [chain scope-chain?]) (listof entry?)]
)]{
The entry that applies; every entry of the key that applies, best first; and every entry of the kind
that applies, whatever its key.

@examples[#:eval ev
(register! 'key-binding (key-chord "F5") (invocation-template 'shout '("?")))
(register! 'key-binding (key-chord "F5") (invocation-template 'shout '("!")) #:scope (in-kind 'text))
(code:comment "made before these were registered, the chain does not know them")
(resolve 'key-binding (key-chord "F5") chain)
(define chain-now (context-scope (here)))
(invocation-template-command (entry-value (resolve 'key-binding (key-chord "F5") chain-now)))
(length (resolve-all 'key-binding (key-chord "F5") chain-now))
(length (resolve-every 'key-binding chain-now))
]}

@deftogether[(
@defproc[(kind-ancestors [kind symbol?] [r registry?]) (listof symbol?)]
@defproc[(kind-is-a? [kind symbol?] [ancestor symbol?] [r registry?]) boolean?]
)]{
A document kind with its parents, and whether one is a case of another.

@examples[#:eval ev
(kind-ancestors 'text (current-registry))
(kind-is-a? 'text 'tally (current-registry))
]}

@defstruct*[mode-spec ([name symbol?] [title string?] [doc string?] [applies-to (listof symbol?)])]{
A mode: a named bundle of entries that apply while it is on. Register it under its name, and give the
entries the scope @racket[(in-mode name)].

@examples[#:eval ev
(register! 'mode 'focus (mode-spec 'focus "Focus" "Hides all but the text." '(text)))
(mode-spec-title (entry-value (registry-lookup 'mode 'focus)))
]}

@subsection{Settings}

@deftogether[(
@defproc[(make-setting-spec [name symbol?] [contract flat-contract?] [default any/c] [#:doc doc string?]
                            [#:scopes scopes (listof symbol?) _all])
         setting-spec?]
@defstruct*[setting-spec ([name symbol?] [contract flat-contract?] [default any/c] [doc string?]
                          [scopes (listof symbol?)])
            #:omit-constructor]
@defproc[(setting-ref [name symbol?] [chain scope-chain?]) any/c]
)]{
Something a person can set, registered as a @racket['setting], and its value in a chain. Values come
from the lines of the service @racketidfont{settings}, which keeps what the person has set; then from entries of the kind
@racket['setting-value]; and last the default. A line of the person's that the contract refuses is reported and passed
over.

@examples[#:eval ev
(define width (make-setting-spec 'width exact-positive-integer? 80 #:doc "Characters in a line."))
(register! 'setting 'width width)
(register! 'setting-value 'width 72 #:scope (in-kind 'text))
(setting-ref 'width (context-scope (here)))
(setting-ref 'width (root-scope-chain (current-workspace) (current-registry) 'workspace))
(setting-spec-default width)
(call-service 'settings 'set 'width 60 '(kind text))
(setting-ref 'width (context-scope (here)))
(call-service 'settings 'remove 'width '(kind text))
(setting-ref 'width (context-scope (here)))
]}

@subsection{Keys}

@deftogether[(
@defproc[(key-chord [name string?]) key-chord?]
@defproc[(key-chord? [v any/c]) boolean?]
@defproc[(key-chord->string [k key-chord?]) string?]
@defproc[(key-chord-modifiers [k key-chord?]) (listof string?)]
@defproc[(key-chord-key [k key-chord?]) string?]
)]{
A key with its modifiers, read from a name such as @racket["Mod+Shift+S"]. @litchar{Mod} is Command on
a Mac and Control elsewhere. Two spellings of one chord are equal.

@examples[#:eval ev
(define chord (key-chord "shift+mod+s"))
(key-chord->string chord)
(key-chord-modifiers chord)
(key-chord-key chord)
(equal? chord (key-chord "Mod+Shift+S"))
(key-chord? "Mod+S")
(eval:error (key-chord "Hyper+S"))
]}

@; ===================================================================================================
@section[#:tag "commands"]{Commands}

@defmodule[rackmac-kernel/command]

A @deftech{command} is something a person can do. It declares what it needs, by
@tech{presentation type}, so that a menu, a palette, a key and a script all run it in the same way, and
it changes documents through the service @racketidfont{documents}.

@defform[(define-command (name argument ...) #:title title #:help help option ... body ...+)
         #:grammar [(argument [arg-id type argument-option ...])
                    (argument-option (code:line #:prompt prompt) (code:line #:default default)
                                     #:optional #:from-subject #:many)
                    (option (code:line #:applies applies) (code:line #:repeatable? repeatable?)
                            (code:line #:scope scope))]
         #:contracts ([title string?] [help string?] [type presentation-type?] [prompt string?]
                      [default (-> context? any/c)] [applies (-> context? any/c)]
                      [repeatable? boolean?] [scope scope?])]{
Registers a command and binds @racket[name] to a procedure that runs its body inside a running command:
@racket[(name ctx arg ...)]. In the body, @racketidfont{ctx} is the @racket[context]. The body gives an
invocation to run next, a list of them, or nothing.

An argument marked @racket[#:from-subject] is taken from what is selected or in focus, when that fits.
@racket[#:many] takes a list. An argument that is not given, not optional and not in the subject is
asked for; @racket[default] is the answer to propose. While @racket[applies] is false the command is
greyed out.

@examples[#:eval ev
(define-command (cut-range [range text-range-type #:from-subject])
  #:title "Cut out" #:help "Removes the selected text."
  #:applies (lambda (ctx) (document? (context-value ctx)))
  (call-service 'documents 'commit-one (text-range-ref range) (document-record-version (context-record ctx))
                (text-change (context-value ctx) (list (list (text-range-from range) (text-range-to range) "")))
                (hasheq 'label "Cut out"))
  (void))
(words)
(run-command 'cut-range
             (make-context (current-workspace) #:view 'main
                           #:subject (subject #f '() (text-range note 0 3))))
(words)
(eval:error (define-command (untyped thing) #:title "T" #:help "H" (void)))
]}

@deftogether[(
@defproc[(make-command [name symbol?] [procedure procedure?] [#:title title string?] [#:help help string?]
                       [#:arguments arguments (listof argument?) '()]
                       [#:applies applies (-> context? any) (lambda (ctx) #t)]
                       [#:repeatable? repeatable? boolean? #t] [#:open? open? boolean? #f])
         command?]
@defstruct*[command ([name symbol?] [title string?] [help string?] [arguments (listof argument?)]
                     [applies procedure?] [procedure procedure?] [repeatable? boolean?] [open? boolean?])
            #:omit-constructor]
@defproc[(make-argument [name symbol?] [type presentation-type?] [#:prompt prompt (or/c #f string?) #f]
                        [#:default default (or/c #f (-> context? any/c)) #f]
                        [#:optional? optional? boolean? #f] [#:from-subject? from-subject? boolean? #f]
                        [#:many? many? boolean? #f])
         argument?]
@defstruct*[argument ([name symbol?] [type presentation-type?] [prompt string?]
                      [default (or/c #f procedure?)] [optional? boolean?] [from-subject? boolean?]
                      [many? boolean?])
            #:omit-constructor]
)]{
The same as data, for commands made by a program; @racket[register!] one as a @racket['command] under
its own name. A part may run a command that is @racket[open?], its own, and those it was given.

@examples[#:eval ev
(for ([sign '("?" "!")] [name '(ask exclaim)])
  (register! 'command name
             (make-command name (lambda (ctx) (shout ctx sign))
                           #:title (format "Add ~a" sign) #:help "Puts a sign first.")))
(run-command 'ask (here))
(words)
(command-title (entry-value (registry-lookup 'command 'exclaim)))
(argument-prompt (make-argument 'line number-type))
]}

@defproc[(command-asks-for [c command?]) string?]{
What a command will ask for, in words, for the palette.

@examples[#:eval ev
(command-asks-for (entry-value (registry-lookup 'command 'shout)))
]}

@defproc[(access-to-run [r registry?] [names (listof symbol?)] [o owner?]) (or/c 'anyone request?)]{
What an entry that runs the commands of these @racket[names] takes of @racket[o]: @racket['anyone] when each is its own, declared
@racket[#:open?] or one that it was given, and else the request to call the first that is none of these. A name that nobody has registered yet is not its own. For the @racket[#:access] of a kind whose entries name
commands, such as a menu item.

@examples[#:eval ev
(access-to-run (current-registry) '(shout) (entry-owner (registry-lookup 'command 'shout)))
]}

@defproc[(commands-for [ctx context?] [values (listof presented?)]) (listof command?)]{
The commands that can be used on values on screen, for a context menu: those with a
@racket[#:from-subject] argument that takes them, and that apply here. The default of the values' type
comes first.

@examples[#:eval ev
(define-command (finish [t todo-type #:from-subject]) #:title "Finish" #:help "Marks it done." (void))
(define-command (drop [t todo-type #:from-subject]) #:title "Drop" #:help "Forgets it." (void))
(map command-title (commands-for (here) (list row)))
]}

@defproc[(command-condition [c command?]) any/c]{
What the @racket[#:applies] of a command is known by, to compare with @racket[equal?]: the same for commands that were registered with the same procedure. Whoever
asks many commands at once whether they apply, as the menus do after each key, asks once for each condition. So an extension with many commands makes one procedure for all that depend on the same thing.

@examples[#:eval ev
(define (condition-of name) (command-condition (entry-value (registry-lookup 'command name))))
(equal? (condition-of 'finish) (condition-of 'drop))
]}

@deftogether[(
@defproc[(make-command-limit [why string?] [#:note note (or/c #f string?) #f] [#:when when (or/c #f (-> context? any)) #f]) command-limit?]
@defstruct*[command-limit ([why string?] [note (or/c #f string?)] [when (or/c #f procedure?)]) #:omit-constructor]
@defproc[(limits-at [ctx context?]) (-> symbol? (or/c #f command-limit?))]
)]{
Why a command can do nothing in a scope, such as in documents whose file has no place for what it makes. Registered as a @racket['command-limit] under the command's name, it makes the
command one that does not apply there. @racket[note] is for a menu, and @racket[why] is what the person is told. With @racket[when], it is so only where that gives a true value.
@racket[limits-at] gives the limit of any command, by its name, in one context.

@examples[#:eval ev
(register! 'command-limit 'drop (make-command-limit "Nothing can be dropped here." #:note "not here"))
(command-limit-why ((limits-at (here)) 'drop))
(map command-title (commands-for (here) (list row)))
]}

@subsection{Contexts}

@deftogether[(
@defproc[(make-context [w workspace?] [#:view view (or/c #f view-id?) (workspace-focus w)]
                       [#:subject subject subject? no-subject] [#:source source symbol? 'script]
                       [#:extend? extend? boolean? #f])
         context?]
@defstruct*[context ([workspace workspace?] [view (or/c #f view-id?)] [document (or/c #f document-number?)]
                     [subject subject?] [scope scope-chain?]
                     [source (or/c 'key 'menu 'palette 'toolbar 'context-menu 'script 'replay 'follow-up)]
                     [extend? boolean?] [caller symbol?]
                     [run (or/c #f exact-nonnegative-integer?)] [addresses hash?])
            #:omit-constructor]
)]{
Everything a command is told, as a value: there is no current document or current window to ask for.
@racket[extend?] says that Shift was held, so that a motion extends the selection. @racket[caller] is
@racket['person], @racket['kernel] or the name of the part that asked. A part without the grant
@racket[(documents read)] is given a workspace with the one document of the context.

@examples[#:eval ev
(define ctx (here))
(equal? (context-document ctx) note)
(context-source ctx)
(context-extend? ctx)
(context-caller ctx)
]}

@deftogether[(
@defproc[(context-record [ctx context?]) (or/c #f document-record?)]
@defproc[(context-value [ctx context?]) any/c]
@defproc[(context-setting [ctx context?] [name symbol?]) any/c]
@defproc[(context-argument-address [ctx context?] [argument symbol?])
         (or/c #f address? (listof (or/c #f address?)))]
@defproc[(context-refresh [ctx context?]) context?]
)]{
The document's record and value; a setting where the caret is; where an argument that came from the
screen lives; and the same context over the workspace as it is now, for a command that has changed something
and goes on.

@examples[#:eval ev
(document-record? (context-record ctx))
(document? (context-value ctx))
(context-setting ctx 'width)
(define shown-at #f)
(define-command (duplicate [d document-type #:from-subject])
  #:title "Duplicate" #:help "Opens another document with the same text."
  (set! shown-at (context-argument-address ctx 'd))
  (call-service 'documents 'open (document-record-kind d) (document-record-value d))
  (void))
(run-command 'duplicate
             (make-context (current-workspace) #:view 'main
                           #:subject (subject (present-root (current-workspace) note) '() #f)))
(equal? (address-root shown-at) note)
(= (workspace-version (context-workspace (context-refresh ctx))) (workspace-version (current-workspace)))
]}

@deftogether[(
@defthing[cancelled cancelled?]
@defproc[(cancelled? [v any/c]) boolean?]
@defproc[(call-with-answers [answers list?] [thunk (-> any)]) any]
)]{
@racket[call-with-answers] answers what commands ask for while @racket[thunk] runs, in order, so that a
test needs no windows. The answer @racket[#f] cancels, and then @racket[run-command] gives
@racket[cancelled]. An answer left over is an error.

@examples[#:eval ev
(call-with-answers '("% ") (lambda () (run-command 'shout (here))))
(words)
(cancelled? (call-with-answers '(#f) (lambda () (run-command 'shout (here)))))
cancelled
]}

@subsection{Invocations and recordings}

@deftogether[(
@defproc[(make-invocation [command symbol?] [ctx context?] [#:arguments arguments list? '()]
                          [#:key key (or/c #f key-chord?) #f])
         invocation?]
@defstruct*[invocation ([command symbol?] [arguments list?] [context context?] [key (or/c #f key-chord?)]
                        [by owner?])
            #:omit-constructor]
@defstruct*[invocation-template ([command symbol?] [arguments list?])]
)]{
A command to run, with arguments and a context; a command returns one to have it run next. A template
is the same without a context: what a key or a menu item does. An argument may be @racket['#:subject],
to be read from the subject, or @racket['#:none], to be left out.

@examples[#:eval ev
(define-command (shout-twice) #:title "Shout twice" #:help "Shouts, and shouts again."
  (list (make-invocation 'shout ctx #:arguments '("1"))
        (make-invocation 'shout ctx #:arguments '("2"))))
(run-command 'shout-twice (here))
(words)
(invocation-command (make-invocation 'shout (here)))
(invocation-template-arguments (invocation-template 'shout '("! ")))
]}

@deftogether[(
@defproc[(step-datum? [v any/c]) boolean?]
@defproc[(invocation->step [i invocation?]) step-datum?]
@defproc[(step->invocation [step step-datum?] [ctx context?]) invocation?]
)]{
An invocation as a line of a recording, which a person can read and edit, and back. A value that is not
plain data is written as its type's reference, and one that was on screen by where it was.

@examples[#:eval ev
(define step (invocation->step (make-invocation 'shout (here) #:arguments '("! "))))
step
(invocation->step (make-invocation 'cut-range (here) #:arguments (list (text-range note 0 1))))
(invocation-arguments (step->invocation step (here)))
(step-datum? '(run))
]}

@defproc[(call-invocation [i invocation?]) (listof invocation?)]{
Runs it inside the command that is running, so that a recording that is played is one step of undo. Its arguments are found
as they are for a run of its own; one that is missing is an error, since nobody can be asked then. The result is what the
command returned, to be returned by the one that is running.

@examples[#:eval ev
(define-command (shout-as-one)
  #:title "Shout as One" #:help "Shouts and shouts."
  (append (call-invocation (step->invocation '(run shout "! ") ctx))
          (call-invocation (step->invocation '(run shout "? ") (context-refresh ctx)))))
(run-command 'shout-as-one (here))
(words)
(call-service 'history 'undo note)
(words)
]}

@; ===================================================================================================
@section[#:tag "hooks"]{Hooks}

@defmodule[rackmac-kernel/hook]

A @deftech{hook} is a named moment that is not a change to a document. (To hear of changes, register a
@racket['change-listener]; to change or refuse them before they are made, a @racket['change-filter].) The kernel has @racketidfont{before-command}, given an
@racket[invocation]; @racketidfont{after-command}, given a @racket[run]; and
@racketidfont{kernel-started}.

@deftogether[(
@defform[(define-hook name [argument contract] ... #:doc doc)]
@defstruct*[hook-spec ([name symbol?] [arguments (listof (cons/c symbol? contract?))] [doc string?])
            #:omit-constructor]
@defproc[(add-hook! [name symbol?] [procedure procedure?] [#:declared-by owner-id (or/c #f symbol?) #f]
                    [#:doc doc (or/c #f string?) #f])
         void?]
@defproc[(run-hook [name symbol?] [argument any/c] ...) void?]
)]{
Declares a hook, adds a procedure to one, and calls every procedure of one in the order they were
added. A procedure that cannot take the arguments is refused when it is added. To add to a hook of a
part that may load later, name it with @racket[#:declared-by]. A procedure that raises
is reported and the others still run. A part may run only the hooks it declared, and needs the grant
@racket[(wrap (hook _name))] to hear another's.

@examples[#:eval ev
(define-hook letter-sent [to string?] #:doc "A letter left the building.")
(map car (hook-spec-arguments letter-sent))
(add-hook! 'letter-sent (lambda (to) (printf "sent to ~a\n" to)))
(run-hook 'letter-sent "Ada")
(eval:error (add-hook! 'letter-sent (lambda () 1)))
(eval:error (add-hook! 'lettre-sent void))
]}

@; ===================================================================================================
@section[#:tag "owners"]{Owners and grants}

@defmodule[rackmac-kernel/owner]

Every piece of code runs as an @deftech{owner}: the kernel or a part. A part does only what it was
given: a @deftech{grant} is one thing it may do, which its manifest asked for and the person approved. It has
limits on its memory and time, and may change only the document its command was run on unless a grant says more.

@deftogether[(
@defproc[(owner? [v any/c]) boolean?]
@defproc[(current-owner) owner?]
@defthing[person-owner owner?]
@defproc[(owner-id [o owner?]) symbol?]
@defproc[(owner-from [o owner?]) (or/c 'kernel 'person 'installed 'shipped)]
@defproc[(owner-source [o owner?]) any/c]
@defproc[(owner-rank [o owner?]) exact-nonnegative-integer?]
)]{
Whose code is running, the owner of what the person sets, and what is known of an owner. A higher rank
wins between entries of the same scope. Where a part came from decides its rank and nothing about what it may
do. Code cannot choose whom it runs as.

@examples[#:eval ev
(owner? person-owner)
(owner-id (current-owner))
(owner-from person-owner)
(owner-source person-owner)
(> (owner-rank person-owner) (owner-rank (current-owner)))
]}

@deftogether[(
@defproc[(loaded-owners) (listof owner?)]
@defproc[(owner-entries [o owner?]) (listof entry?)]
@defproc[(unload-owner! [o owner?]) void?]
@defproc[(turned-off? [id symbol?]) boolean?]
@defproc[(turn-on! [id symbol?]) void?]
)]{
The owners that are loaded; what one has registered; taking one away, with its entries and
its threads; and whether a part was turned off because it failed too often, which lasts until it
is turned on again.

@examples[#:eval ev
(map owner-id (loaded-owners))
(map entry-key (owner-entries person-owner))
(turned-off? 'my-part)
(turn-on! 'my-part)
(eval:error (unload-owner! (current-owner)))
]}

@deftogether[(
@defstruct*[limits ([memory exact-positive-integer?] [callback-ms (and/c real? positive?)]
                    [command-ms (and/c real? positive?)] [load-ms (and/c real? positive?)])]
@defthing[default-limits limits?]
)]{
What a part gets: bytes of memory, and milliseconds for a callback, for a command and for
loading.

@examples[#:eval ev
default-limits
(limits-command-ms (limits (* 64 1024 1024) 100 500 5000))
]}

@defproc[(owned? [v any/c]) boolean?]{
Whether a procedure came out of the registry, and so runs as its owner whoever calls it.

@examples[#:eval ev
(owned? (command-procedure (entry-value (registry-lookup 'command 'shout))))
(owned? car)
]}

@deftogether[(
@defproc[(request? [v any/c]) boolean?]
@defproc[(holds? [o owner?] [request request?]) boolean?]
@defproc[(owner-requests [o owner?]) (listof request?)]
@defproc[(grant? [v any/c]) boolean?]
@defproc[(grant-request [g grant?]) request?]
)]{
A request is plain data, as a manifest writes it: @racket[(documents titles)], @racket[(documents read)],
@racket[(documents change)], @racket[(provide _service)], @racket[(call (_kind _name))],
@racket[(wrap (_kind _name))], @racket[(replace (_kind _name))], @racket[(view data)] and, for what is
outside, @racket[(file _path read)], @racket[(folder _path read-write)], @racket[(network _host _port)],
@racket[(program _path)], @racket[(environment _name)], @racket[(clipboard-read)] and @racket[(open-with-system)].
@racket[(view elements)], @racket[(observe-input)], @racket[(notes tasks)] and @racket[(notes names)] are for the program with the window, which says what they open. @racket[(full)] is
for a part in any language, which is not held to the list of what a part may use. A part's @tt{start} is given a hash from each
request it was given to its grant. The kernel and the person hold everything and are given nothing.

@examples[#:eval ev
(request? '(documents read))
(request? '(everything))
(holds? (current-owner) '(documents read))
(owner-requests (current-owner))
(grant? '(documents read))
(with-handlers ([exn:fail:contract? (lambda (_) "a request is not a grant")])
  (grant-request '(documents read)))
]}

@deftogether[(
@defproc[(make-grant [request request?] [#:for owner (or/c #f owner?) #f]) grant?]
@defproc[(grant-live? [g grant?]) boolean?]
@defproc[(revoke-grant! [g grant?]) void?]
@defproc[(take-back-grant! [o owner?] [request request?]) boolean?]
)]{
A grant for what the person picked, such as a file in a dialog, to hand to a command as its argument. It ends
with the owner, or when it is revoked; what was opened with it is closed then. @racket[take-back-grant!] revokes
the one that an owner was given, and says whether it had it. No part may call these.

@examples[#:eval ev
(define picked (make-grant '(file "~/notes.md" read)))
(grant-live? picked)
(presentation-type-accepts? file-to-read-type picked)
(presentation-type-accepts? file-to-write-type picked)
(revoke-grant! picked)
(grant-live? picked)
(take-back-grant! (current-owner) '(clipboard-read))
]}

@deftogether[(
@defproc[(exn:fail:kernel? [v any/c]) boolean?]
@defproc[(exn:fail:kernel:unknown? [v any/c]) boolean?]
@defproc[(exn:fail:kernel:refused? [v any/c]) boolean?]
@defproc[(exn:fail:kernel:owner? [v any/c]) boolean?]
@defproc[(exn:fail:kernel:owner-owner [e exn:fail:kernel:owner?]) owner?]
@defproc[(exn:fail:kernel:owner-cause [e exn:fail:kernel:owner?]) any/c]
@defproc[(error-line [v any/c]) (or/c #f (cons/c string? exact-positive-integer?))]
)]{
The kernel's exceptions, all kinds of the first: no such entry; not
allowed; and a part's code that failed, with whose it was and what it raised.

@racket[error-line] says where in the part that was: the name of its file and the line, for what cannot be read or compiled and for
what fails while it runs. It is @racket[#f] when that is not known, as for what fails in one of Rackmac's own parts, whose lines are not
kept track of while they run.

@examples[#:eval ev
(define (caught thunk) (with-handlers ([exn:fail? values]) (thunk)))
(exn:fail:kernel:unknown? (caught (lambda () (run-command 'no-such-command (here)))))
(exn:fail:kernel:refused? (caught (lambda () (unload-owner! (current-owner)))))
(exn:fail:kernel? (caught (lambda () (car '()))))
(define plain (caught (lambda () (car '()))))
(exn:fail:kernel:owner? plain)
(exn:fail:contract? (caught (lambda () (exn:fail:kernel:owner-owner plain))))
(exn:fail:contract? (caught (lambda () (exn:fail:kernel:owner-cause plain))))
(error-line plain)
]}

@; ===================================================================================================
@section[#:tag "time"]{The loop, Stop and background work}

@defmodule[rackmac-kernel/time]

Commands run one at a time, in order, on one thread. Everything slow runs beside it, on processors of
its own, from a snapshot of the workspace.

@deftogether[(
@defproc[(run-command [name symbol?] [ctx context?] [#:arguments arguments list? '()]
                      [#:key key (or/c #f key-chord?) #f])
         (or/c 'done cancelled? 'not-applicable 'stopped 'asking)]
@defproc[(run-command-evt [name symbol?] [ctx context?] [#:arguments arguments list? '()]
                          [#:key key (or/c #f key-chord?) #f])
         evt?]
@defproc[(invoke [name symbol?] [ctx context?] [#:arguments arguments list? '()]
                 [#:key key (or/c #f key-chord?) #f])
         void?]
)]{
Runs a command and waits until it and those it asked for next have ended, or only queues it. What a command that
raises, or is stopped, did to documents is taken back. @racket[run-command] raises what the command
raised, and gives @racket['asking] without waiting when the person is asked for an argument. @racket[run-command-evt] starts
it and gives an event that is ready once with the same answer, for a thread that hears other things meanwhile. Neither can be used inside a command, which calls the other command's procedure or returns an
invocation.

@examples[#:eval ev
(define-command (half-way) #:title "Half way" #:help "Fails after a change."
  (shout ctx "lost")
  (error "something broke"))
(define before-it (words))
(eval:error (run-command 'half-way (here)))
(equal? (words) before-it)
(invoke 'shout (here) #:arguments '("$"))
(run-command 'exclaim (here))
(words)
]}

@defproc[(stop!) void?]{
Stops the command that is running, whatever it is doing, with its background work, and takes back what it
changed in documents. What is queued behind it still runs. It does nothing when no command runs.

@examples[#:eval ev
(define-command (for-ever) #:title "For ever" #:help "Never ends." (let loop () (loop)))
(define stopper (thread (lambda () (sleep 0.1) (stop!))))
(run-command 'for-ever (here))
]}

@deftogether[(
@defproc[(running-programs) (listof (cons/c symbol? path?))]
@defproc[(stop-programs!) void?]
)]{
The programs that parts have running now, the newest first, each with the part whose grant it was started with; and ending them all. A
program goes on when the command that started it has returned, so @racket[stop!] does not reach it. A part may not call
@racket[stop-programs!].

@examples[#:eval ev
(running-programs)
(stop-programs!)
]}

@deftogether[(
@defstruct*[run ([id exact-nonnegative-integer?] [invocation invocation?] [owner owner?] [started real?]
                 [repeatable? boolean?])
            #:omit-constructor]
@defproc[(recent-runs [n exact-nonnegative-integer?]) (listof run?)]
@defproc[(last-run) (or/c #f run?)]
@defproc[(current-run-id) (or/c #f exact-nonnegative-integer?)]
)]{
The commands that ended well, newest first; the last one that Repeat may take; and the number of the run
that the calling code is in.

@examples[#:eval ev
(map (lambda (r) (invocation->step (run-invocation r))) (recent-runs 2))
(run-repeatable? (last-run))
(current-run-id)
]}

@deftogether[(
@defproc[(follow-next! [which? (-> symbol? any)] [tell (-> trace? any)]) void?]
@defproc[(stop-following!) void?]
@defstruct*[trace ([command symbol?] [ms real?] [calls (listof traced-call?)] [left-out exact-nonnegative-integer?] [places (listof traced-place?)])
            #:omit-constructor]
@defstruct*[traced-call ([owner symbol?] [role symbol?] [subject any/c] [depth exact-nonnegative-integer?] [ms real?] [own-ms real?] [failed? boolean?])
            #:omit-constructor]
@defstruct*[traced-place ([name (or/c #f symbol?)] [site (or/c #f srcloc?)] [ms real?] [all-ms real?])
            #:omit-constructor]
)]{
Follows the next command whose name @racket[which?] says yes to, once, and calls @racket[tell] with what was seen, on a thread of its own. @racket[stop-following!] takes that back
when no such command has begun.

A @racket[traced-call] is a call from one owner's code into another's: into whose, in which role, and what was called. @racket[trace-calls] has them in the order they began,
the first 5000, and @racket[trace-left-out] says how many more there were. @racket[traced-call-own-ms] leaves out the calls that it made itself. A
@racket[traced-place] is a function that was seen running, by looking at the command every millisecond. @racket[traced-place-ms] is about how long it was the innermost
one, and @racket[traced-place-all-ms] is with what it called.

@examples[#:eval ev
(follow-next! (lambda (name) (eq? name 'no-such-command)) (lambda (t) (writeln (trace-ms t))))
(stop-following!)
]}

@defproc[(start-kernel!) void?]{
Says that everything to be loaded is loaded: runs the hook @racketidfont{kernel-started}.

@examples[#:eval ev
(start-kernel!)
]}

@subsection{Background work}

@deftogether[(
@defproc[(spawn-task [work (-> workspace? any)] [#:name name symbol? _inferred] [#:parallel? parallel? boolean? #t]) task?]
@defproc[(schedule-after [milliseconds exact-nonnegative-integer?] [work (-> any)]
                         [#:name name symbol? _inferred])
         task?]
@defproc[(task-done-evt [t task?]) evt?]
@defproc[(task-cancel! [t task?]) void?]
@defproc[(task? [v any/c]) boolean?]
@defproc[(task-name [t task?]) symbol?]
)]{
Runs a procedure in the background, on a snapshot of the workspace or after a time. It belongs to who
started it, and ends with them, with the command it was started from if that is stopped, or when it is
cancelled. To change a document it asks the service @racketidfont{documents}, as a command does, with the version it read:
the change is moved past what came between, and the answer is @racket[#f] when that is not possible.

The kernel's own tasks run on parallel threads and a part's on ordinary ones. Pass @racket[#f] as @racket[parallel?] for work of the
kernel's that calls a part's code.

A task loads no module: require what it uses in a module of its owner's, not lazily in the task. Racket
does not guard loading between threads, so a module first needed in the background can be seen half made. One
that is loaded there anyway is reported by name.

@examples[#:eval ev
(define size #f)
(define t
  (spawn-task #:name 'measure
              (lambda (w) (set! size (string-length (presented-text->string (present-text (workspace-ref w note))))))))
(task-name t)
(task? (sync (task-done-evt t)))
(= size (string-length (words)))
(define later (schedule-after 60000 void))
(task-cancel! later)
(task? (sync/timeout 1 (task-done-evt later)))
]}

@deftogether[(
@defproc[(awake-ms) real?]
@defproc[(awake-alarm-evt [milliseconds real?]) evt?]
)]{
Milliseconds since some moment, by a clock that stands still while the computer sleeps, and an event that is ready once
the computer was awake for so long. The kernel's time limits go by it, so that closing the lid ends no work. A
limit of your own should too: on macOS and Windows @racket[current-inexact-monotonic-milliseconds] and @racket[sync/timeout] count the sleep.

@examples[#:eval ev
(define start (awake-ms))
(void (sync (awake-alarm-evt 20)))
(>= (- (awake-ms) start) 20)
]}

@defproc[(place-apply [module(or/c module-path? path?)] [function symbol?] [message place-message-allowed?])
         any/c]{
Calls a function of a module in one of the kernel's places, and waits for its answer. For use in a task:
places run fully beside the loop, and take only messages. Confined code may not use it.

@examples[#:eval ev
(place-apply 'racket/base 'add1 41)
]}

@; ===================================================================================================
@section[#:tag "loader"]{Loading parts}

@defmodule[rackmac-kernel/loader]

A part is a folder with a file @filepath{part.rktd}, its manifest, and modules in the language
@tt{#lang rackmac/part}, which names only what is harmless. It runs in a compartment of its own, with a
memory limit and a deadline on each call. A single module is a part too, named after its file.

@defproc[(load-part! [path path-string?]
                     [#:from from (or/c 'person 'installed 'shipped) 'installed]
                     [#:approval approval (or/c #f approval?) #f]
                     [#:limits limits limits? default-limits]
                     [#:kept-in folder (or/c #f path-string?) #f])
         part?]{
Reads a part as data, compiles it, runs its modules and calls its @tt{start} with its grants: what its
manifest asks for and the approval names. An approval of other content than the part's is refused, and so is a
part that is turned off. With a folder, the compiled form is kept there and used the next time if the source is the same; no part
may be able to write that folder. A part that fails is ended, and the failure is raised. Only the kernel and
services may call this.

@examples[#:eval ev
(define part-folder (make-temporary-directory))
(call-with-output-file (build-path part-folder "adder.rkt")
  (lambda (out)
    (displayln "#lang rackmac/part" out)
    (displayln "(provide start)" out)
    (displayln "(define (start granted) (lambda (a b) (+ a b)))" out)))
(define adder (load-part! (build-path part-folder "adder.rkt")))
adder
(call-part adder (part-started adder) 1 2)
]}

@deftogether[(
@defproc[(part? [v any/c]) boolean?]
@defproc[(part-declaration [part part?]) part-manifest?]
@defproc[(part-hash [part part?]) string?]
@defproc[(part-owner [part part?]) owner?]
@defproc[(part-started [part part?]) any/c]
)]{
A loaded part: its manifest; the SHA-256 of its manifest and modules, in hex; the owner its code runs as; and
what its @tt{start} returned.

@examples[#:eval ev
(part-manifest-id (part-declaration adder))
(string-length (part-hash adder))
(owner-id (part-owner adder))
(procedure? (part-started adder))
(part? 'adder)
((part-started adder) 1 2)
]}

@defproc[(call-part [part part?] [proc procedure?] [arg any/c] ...
                    [#:deadline-ms ms (or/c #f (and/c real? positive?)) #f])
         any]{
Calls a procedure of the part's as the part. When its code fails or misses the deadline, which is the part's
limit for a callback unless it is given, this raises an exception for which @racket[exn:fail:kernel:owner?]
holds. A procedure that a part gives runs as the part without this too; this gives it another deadline.

@examples[#:eval ev
(call-part adder (part-started adder) 20 22 #:deadline-ms 50)
]}

@deftogether[(
@defproc[(end-part! [part part?]) void?]
@defproc[(part-ended? [part part?]) boolean?]
)]{
Ends a part: its threads stop and its memory is given back. It can also be ended by its memory limit.

@examples[#:eval ev
(end-part! adder)
(part-ended? adder)
(delete-directory/files part-folder)
]}

@deftogether[(
@defstruct*[part-manifest ([id symbol?] [provides (listof list?)] [needs (listof request?)]
                           [compartment (or/c 'language 'place 'process)] [main string?]
                           [copy-of (or/c #f string?)] [patches (listof patch?)])
            #:omit-constructor]
@defproc[(exn:fail:rackmac:part? [v any/c]) boolean?]
@defproc[(exn:fail:rackmac:part-field [e exn:fail:rackmac:part?]) symbol?]
)]{
What a manifest says. What it asks for is not granted by being asked. Only the @racket['language] compartment is built, so a part that asks for another is not loaded. What is
wrong in a manifest is an exception that names the field.

@racket[part-manifest-copy-of] is for the person's copy of a shipped part, whose id it has: the hash of the content it was copied from. Such a part asks, besides what it
needs, to take that part's place. @racket[part-manifest-patches] is for a shipped part of which the person changed single definitions; see @racket[patches-of].

@examples[#:eval ev
(part-manifest-compartment (part-declaration adder))
(part-manifest-needs (part-declaration adder))
(part-manifest-copy-of (part-declaration adder))
(part-manifest-patches (part-declaration adder))
]}

@deftogether[(
@defproc[(module-definitions [file path-string?]) (listof part-definition?)]
@defstruct*[part-definition ([name symbol?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [text string?] [hash string?]) #:omit-constructor]
)]{
The definitions among the forms of a part's module, which is only read. The places are in characters, with each end of a line as one. The hash is of what the definition says, so it stays the same when
only comments or the breaks of its lines change.

@examples[#:eval ev
(define module-file (make-temporary-file "module~a.rkt"))
(with-output-to-file module-file #:exists 'truncate
  (lambda () (display "#lang rackmac/part\n(define (twice n) (* 2 n))\n")))
(define twice (car (module-definitions module-file)))
(part-definition? twice)
(part-definition-name twice)
(part-definition-text twice)
(list (part-definition-from twice) (part-definition-to twice))
(string-length (part-definition-hash twice))
(delete-file module-file)
]}

@deftogether[(
@defproc[(patches-of [folder path-string?]) (or/c #f (cons/c symbol? (listof (cons/c patch? (or/c #f part-definition?)))))]
@defstruct*[patch ([file string?] [module string?] [name symbol?] [replaces string?])]
)]{
A folder can have the person's versions of single definitions of a shipped part. Its manifest has that part's id and @tt{(patches ("@italic{file}" "@italic{module}" @italic{name} "@italic{hash}") ...)}:
the file with the person's version, the module and the name of the definition that it takes the place of, and the hash of what that said then. The loader makes a copy of the shipped part with them, which
takes its place. When the shipped definition has another hash by now, the copy is not loaded.

@racket[patches-of] gives the id and each patch with the shipped definition as it is now, or @racket[#f] for one that is gone. It gives @racket[#f] for a folder that has no patches.

@examples[#:eval ev
(define changed (patch "main-twice.rkt" "main.rkt" 'twice (part-definition-hash twice)))
(patch? changed)
(list (patch-file changed) (patch-module changed) (patch-name changed))
(string=? (patch-replaces changed) (part-definition-hash twice))
(define changes (make-temporary-directory))
(with-output-to-file (build-path changes "part.rktd")
  (lambda () (write `(part 1 (id counter) (patches ("main-twice.rkt" "main.rkt" twice ,(patch-replaces changed)))))))
(map cdr (cdr (patches-of changes)))
(delete-directory/files changes)
]}

@deftogether[(
@defproc[(read-part-manifest [path path-string?]) (values part-manifest? string?)]
@defproc[(make-approval [hash string?] [part symbol?] [grants (listof request?)]) approval?]
@defproc[(approval? [v any/c]) boolean?]
@defproc[(approval-hash [a approval?]) string?]
@defproc[(approval-part [a approval?]) symbol?]
@defproc[(approval-grants [a approval?]) (listof request?)]
)]{
What a part asks for and the hash of its content, read without running anything of it; and an approval, which is
for that content and no other, so a part that has changed is asked about again.

@examples[#:eval ev
(define asking (make-temporary-directory))
(with-output-to-file (build-path asking "part.rktd")
  (lambda () (write '(part 1 (id asking) (needs (documents read))))))
(with-output-to-file (build-path asking "main.rkt")
  (lambda () (displayln "#lang rackmac/part\n(provide start)\n(define (start granted) (hash-keys granted))")))
(define-values (manifest hash-of-it) (read-part-manifest asking))
(define approved (make-approval hash-of-it (part-manifest-id manifest) (part-manifest-needs manifest)))
(list (approval? approved) (approval-part approved) (approval-grants approved))
(equal? (approval-hash approved) hash-of-it)
(define given (load-part! asking #:approval approved))
(part-started given)
(end-part! given)
]}

@defproc[(compile-shipped! [shipped path-string?] [parts (listof path-string?)]) void?]{
For the package that people install. Compiles these parts, which are folders in @racket[shipped], and keeps them in its folder @filepath{compiled}, where the
loader looks first for a shipped part. So the first start has nothing to compile. Nothing of the parts runs.

@examples[#:eval ev
(define built (make-temporary-directory))
(make-directory (build-path built "quiet"))
(call-with-output-file (build-path built "quiet" "part.rktd") (lambda (out) (write '(part 1 (id quiet)) out)))
(call-with-output-file (build-path built "quiet" "main.rkt")
  (lambda (out) (display "#lang rackmac/part\n(provide start)\n(define (start grants) void)\n" out)))
(compile-shipped! built (list (build-path built "quiet")))
(directory-list (build-path built "compiled"))]}

@deftogether[(
@defproc[(set-kernel-home! [#:file file path-string?] [#:shipped shipped path-string?]
                           [#:kept-in kept (or/c #f path-string?) #f]
                           [#:never never (listof path-string?) '()]
                           [#:safe? safe? boolean? #f]) void?]
@defproc[(safe-mode?) boolean?]
@defproc[(load-parts! [shipped (listof path-string?)] [#:person person (listof path-string?) '()]
                      [#:installed installed (listof path-string?) '()])
         (values (listof part?) (listof question?))]
)]{
Says once, before any part is loaded, where the kernel's own file is, in which folder the shipped parts are, where
compiled parts are kept, and what no part is ever given. Then @racket[load-parts!] loads the shipped parts in the order
given and the others that were approved, and gives a question for each that was not. In safe mode only shipped parts are
loaded, whoever asks.

@examples[#:eval ev
(eval:alts (set-kernel-home! #:file (build-path home-folder "kernel.rktd") #:shipped shipped) (void))
(safe-mode?)
(define-values (loaded to-ask) (load-parts! '() #:person (list asking)))
(map question-part to-ask)
]}

@deftogether[(
@defproc[(part-question [path path-string?]) (or/c #f question?)]
@defstruct*[question ([part symbol?] [path path?] [hash string?] [requests (listof request?)] [before (listof request?)] [whose (or/c 'own 'changed 'other)])
            #:omit-constructor]
@defproc[(request-words [request request?]) string?]
@defproc[(request-by-name? [request request?]) boolean?]
@defproc[(program-from-before [part symbol?] [request request?]) (or/c #f string?)]
@defproc[(answer-question! [q question?] [approved (listof request?)] [#:mine? mine? boolean? #f] [#:inside? inside? boolean? #f]) approval?]
@defproc[(approvals-now) (listof approval?)]
@defproc[(withdraw-approval! [a approval?]) void?]
@defproc[(load-part-again! [path path-string?] [#:from from (or/c 'person 'installed)] [#:approval approval approval?]) part?]
@defproc[(turn-off-part! [id symbol?]) list?]
@defproc[(turn-on-part! [id symbol?]) void?]
@defproc[(part-off? [id symbol?]) boolean?]
)]{
What a prompt asks about a part, or @racket[#f] when this content was approved; each request in plain words; and the
person's answer, which is written to the kernel's file. @racket[question-before] has the requests that were approved
for other content of that part, and an answer takes the place of earlier ones for that part.

A part that cannot know where a program is asks for it by name, as @racket[(program "git")]. @racket[request-by-name?] says that a request is
one of these. The person points to the program, so the answer can have the path too: @racket[(program "git" "/usr/bin/git")]. Without
it they are asked when the program is first used. With @racket[mine?] the part is the person's own from then on, also when its files change.
@racket[program-from-before] is the path that was approved for the same request of that part before, or @racket[#f].

@racket[load-part-again!] loads a part as its files are now and then ends the copy that was loaded; when it does not load, that
copy goes on. @racket[turn-off-part!] ends a part that the person does not want now and keeps it from being loaded at the next
start, with its approval as it was; @racket[turn-on-part!] only allows it to be loaded again. When the part is the person's copy of a
shipped one, the shipped one is loaded first and takes back what the copy provided; the result lists the changes made while the copy was
on trial that no longer fit.

@examples[#:eval ev
(define q (part-question asking))
(map request-words (question-requests q))
(request-by-name? '(program "git"))
(program-from-before (question-part q) '(program "git"))
(void (answer-question! q (question-requests q)))
(part-question asking)
(for-each withdraw-approval! (approvals-now))
(question? (part-question asking))
(delete-directory/files asking)
]}

@deftogether[(
@defproc[(apart-problem) (or/c #f string?)]
@defproc[(lacks-apart [requests (listof request?)]) (listof request?)]
@defproc[(let-inside? [grants list?]) boolean?]
)]{
A part that somebody else made runs in a program of its own, in the system's sandbox, when the program with the window has said how (@racket[run-apart-with!]). @racket[apart-problem] says why there is none
here, or @racket[#f]. @racket[lacks-apart] gives those of the requests that a part can have only inside Rackmac. The person can let it run inside: that is @racket[#:inside?] of @racket[answer-question!], and
@racket[let-inside?] says whether an approval's grants have it.

@examples[#:eval ev
(apart-problem)
(lacks-apart '((file "/tmp/a.txt" read) (view elements)))
(let-inside? '((view data) (inside)))
]}

@deftogether[(
@defproc[(claim-part! [path path-string?] [#:elsewhere? elsewhere? boolean? #f]) void?]
@defproc[(disown-part! [id symbol?]) void?]
@defproc[(part-standing [path path-string?]) (or/c 'own 'changed 'other)]
@defproc[(own-file-written! [folder path?] [file path?] [content bytes?]) void?]
@defproc[(approval-of [path path-string?]) (or/c #f approval?)]
@defproc[(loaded-hash [part owner?]) (or/c #f string?)]
)]{
Whose a part is. @racket[claim-part!] says that it is the person's own, with its files as they are now; the program does that for a part it makes for them. Such a part has everything it needs that
is not restricted, and @racket[part-question] is @racket[#f] for it. Another content of its files makes it @racket['changed], unless @racket[own-file-written!] said that the program wrote it or
@racket[elsewhere?] was true, and it is asked about again. @racket[approval-of] is the approval with which it can be loaded as it is now, and @racket[loaded-hash] is that of the files a
loaded part came from. No part may call the first four that change something.

@examples[#:eval ev #:label #f
(define own (make-temporary-directory))
(display-to-file "(part 1 (id mine))" (build-path own "part.rktd"))
(display-to-file "#lang rackmac/part\n" (build-path own "main.rkt"))
(question-whose (part-question own))
(claim-part! own)
(part-question own)
(approval? (approval-of own))
(define changed #"#lang rackmac/part\n(define a 1)\n")
(call-with-output-file (build-path own "main.rkt") #:exists 'truncate (lambda (out) (void (write-bytes changed out))))
(part-standing own)
(own-file-written! own (build-path own "main.rkt") changed)
(part-standing own)
(disown-part! 'mine)
(part-standing own)
(loaded-hash (first (loaded-owners)))
(delete-directory/files own)
]}

@deftogether[(
@defproc[(permission-of [request request?]) (or/c #f 'files 'network 'programs 'secrets 'full)]
@defproc[(level-now [name (or/c 'all 'others 'files 'network 'programs 'secrets 'full)]) (or/c #f 'each 'once 'tell 'never)]
@defproc[(set-level! [name (or/c 'all 'others 'files 'network 'programs 'secrets 'full)] [level (or/c #f 'each 'once 'tell 'never)]) void?]
@defproc[(permissions-of [part symbol?]) (listof request?)]
@defproc[(forget-permissions! [part symbol?]) void?]
@defproc[(asked-now? [part symbol?]) boolean?]
@defproc[(exn:fail:kernel:refused:asking? [v any/c]) boolean?]
)]{
What the person is asked about when a part uses it, and how often. A permission without a level of its own has that of @racket['all]; for a part that is not the person's own the
stricter of that and @racket['others] holds. @racket[permissions-of] has what was allowed for good. A door that a command uses before the person answered raises an exception for which
@racket[exn:fail:kernel:refused:asking?] is true, and the command is run again when they allow it. No part may set a level.

@examples[#:eval ev #:label #f
(permission-of '(network "example.com" 443))
(permission-of '(documents read))
(map level-now '(all others network))
(set-level! 'network 'each)
(level-now 'network)
(set-level! 'network #f)
(permissions-of 'mine)
(forget-permissions! 'mine)
(asked-now? 'mine)
(exn:fail:kernel:refused:asking? 'no)
]}

@defproc[(try-in-part [part owner?] [text string?] [out output-port?] [#:module module (or/c #f string?) #f] [#:source source (or/c #f string?) #f]
                      [#:line line exact-positive-integer? 1]) (or/c #f (cons/c string? (or/c #f (cons/c string? exact-positive-integer?))))]{
Runs the expressions and definitions that a person typed, inside a part that is loaded: with the names of its main module, the part
language and the part's grants, and no more. What they print goes to @racket[out], and so does each result. It gives @racket[#f], or the
message of what was raised, which ends it, with the file and the line of the part where that was, if it was in the part. There is no deadline: ending the
thread that called it ends it. No part may call it.

@racket[module] is the file of the part whose names it has, and the main one when it is @racket[#f]. @racket[source] and @racket[line] say which file the
text is from and at which line it begins there, for the place of an error. A definition of a name that the module has takes the place of the one there, for all
that call it, also those that were given the function before. @racket[live-changes] lists what was changed so.

@examples[#:eval ev
(define trying (make-temporary-directory))
(with-output-to-file (build-path trying "part.rktd") (lambda () (write '(part 1 (id trying)))))
(with-output-to-file (build-path trying "main.rkt")
  (lambda () (displayln "#lang rackmac/part\n(provide start)\n(define (half n)\n  (/ n 2))\n(define (start granted) (void))")))
(define tried (load-part! trying))
(try-in-part (part-owner tried) "(define n 5) (half n)" (current-output-port))
(try-in-part (part-owner tried) "(half 'a)" (current-output-port))
(end-part! tried)
(delete-directory/files trying)
]}

@defproc[(form-around [text string?] [at exact-nonnegative-integer?]) (or/c #f (list/c (or/c symbol? #f) exact-nonnegative-integer? exact-nonnegative-integer?))]{
The form at the top of a module's text that the place is in, or that ends there: what it defines, or @racket[#f], and from where to where it is. It gives @racket[#f] between two
forms. What comes after the form may be unfinished.

@examples[#:eval ev
(form-around "#lang rackmac/part\n(define n 5)\n(display n" 25)
(form-around "#lang rackmac/part\n(define n 5)\n(display n" 34)
]}

@defproc[(unasked-requests [path path-string?]) (listof known-request?)]{
What the program of the part at @racket[path] plainly needs and its manifest does not ask for: what it takes with @racket[granted] or out of its grants, commands of others that it runs or gives a
key, what it goes round, and what the libraries and kinds that it uses need. The program is read and not run. Nothing is given by this: whoever adds the requests to the manifest is asked
about them as always. It never gives @racket['(full)], or the taking of a name.

@examples[#:eval ev
(define asks (make-temporary-directory))
(with-output-to-file (build-path asks "part.rktd") (lambda () (write '(part 1 (id asks)))))
(with-output-to-file (build-path asks "main.rkt")
  (lambda () (displayln "#lang rackmac/part\n(define-command (words ctx) (insert-text! ctx (clipboard-text (granted '(clipboard-read)))))")))
(unasked-requests asks)
(delete-directory/files asks)
]}

@deftogether[(
@defproc[(live-changes [part owner?]) (listof live-change?)]
@defproc[(take-back-change! [part owner?] [change live-change?]) (or/c #f (cons/c string? (or/c #f (cons/c string? exact-positive-integer?))))]
@defstruct*[live-change ([module string?] [name (or/c symbol? #f)] [text string?] [before (or/c string? #f)] [entries list?]) #:omit-constructor]
)]{
What @racket[try-in-part] changed in a part since it was loaded, the newest first. Each is in @racket[module]. @racket[name] is what was defined, and
@racket[#f] for an expression that registered something, whose entries are @racket[entries]. @racket[before] is the text of the definition when the part was
loaded, or @racket[#f] when there was none. @racket[take-back-change!] runs that text again, takes away the entries, and gives what @racket[try-in-part] gives.
A change is gone when the part is loaded again.

@examples[#:eval ev
(define greeting (make-temporary-directory))
(with-output-to-file (build-path greeting "part.rktd") (lambda () (write '(part 1 (id greeting)))))
(with-output-to-file (build-path greeting "main.rkt")
  (lambda () (displayln "#lang rackmac/part\n(provide start)\n(define (greet) \"Hello\")\n(define (start granted) greet)")))
(define greeter (load-part! greeting #:from 'person))
((part-started greeter))
(try-in-part (part-owner greeter) "(define (greet) \"Hi\")" (current-output-port))
((part-started greeter))
(define change (car (live-changes (part-owner greeter))))
(live-change? change)
(list (live-change-module change) (live-change-name change) (live-change-text change) (live-change-before change) (live-change-entries change))
(take-back-change! (part-owner greeter) change)
((part-started greeter))
(end-part! greeter)
(delete-directory/files greeting)
]}

@deftogether[(
@defproc[(keep-provider! [service symbol?]) void?]
@defproc[(forget-provider! [service symbol?]) void?]
)]{
Accepts the provider that a service has, ends its trial and writes it down for the next start; and goes back to the
shipped one at the next start.

@examples[#:eval ev
(forget-provider! 'shelf)
(delete-directory/files home-folder)
]}

@; ===================================================================================================
@section[#:tag "files"]{Writing a file whole}

@defmodule[rackmac-kernel/files]

For the program that has the person's documents. A part writes with a grant instead.

@defproc[(write-whole-file! [path path-string?] [content bytes?]) void?]{
Writes the content to a file beside it, has the disk keep that, and puts it in the place of the old one. So the file always has the
old content or the new one. Raises when it could not, and for a file that is only for reading. The disk is asked through the entry
@racket['flush-to-disk] of the kind @racket['host-door], which the program adds; without it nothing is flushed.

@examples[#:eval ev
(define note (build-path (find-system-path 'temp-dir) "rackmac-note.txt"))
(write-whole-file! note #"One line")
(call-with-input-file note read-line)
(delete-file note)
]}

@defproc[(may-be-granted? [path path?]) boolean?]{
Whether a part may be handed the file at all. What is Rackmac's own, such as the approvals, is given to none.

@examples[#:eval ev
(may-be-granted? (build-path (find-system-path 'temp-dir) "rackmac-note.txt"))
]}

@defproc[(real-place [path path?]) path?]{
The same place with no link in it, for a complete path. The file need not exist. Raises when a link on the way leads to something that is not there.

@examples[#:eval ev
(path? (real-place (build-path (find-system-path 'temp-dir) "not" "there")))
]}

@defproc[(below? [path path?] [folder path?]) boolean?]{
Whether the path is the folder or in it, wherever links lead. A program that writes files whose names somebody else chose asks this first.

@examples[#:eval ev
(define temp (find-system-path 'temp-dir))
(below? (build-path temp "a" "b.txt") temp)
(below? (build-path temp 'up "b.txt") temp)
]}

@; ===================================================================================================
@section[#:tag "window"]{A part and the window}

@defmodule[rackmac-kernel/window]

For the program that has the window, and not part of @racketmodname[rackmac-kernel]. A window takes changes on its own
thread alone, so what a part gives it runs on that thread, with the part's settings put over the ones that hold there.
One that is late is reported when it returns, and one that has run for two seconds is ended, and fails. The third within a minute turns the part off.

@defproc[(offer-library! [name symbol?] [path path?] [namespace namespace?]
                         [#:needs needs (or/c #f known-request?) #f] [#:identity identity string?]) void?]{
Lets parts require the program's own copy of a module, declared in that namespace. A part gets it only when its source
names it and it was given what the library needs. The names a part may write are the part language's. The identity says which build of the library it is, for the parts
that are kept compiled.

@examples[#:eval ev
(require rackmac-kernel/window)
(offer-library! 'rackmac/views (collection-file-path "list.rkt" "racket") (current-namespace) #:identity "1")
]}

@deftogether[(
@defproc[(hand-over [v any/c] [as-it-is? (-> procedure? any/c)]) any/c]
@defproc[(hand [v any/c]) any/c]
@defproc[(handed-over? [v any/c]) boolean?]
@defproc[(handed-over-ended? [v any/c]) boolean?]
)]{
A value as the running part gives it to the window: each procedure in it, itself or in a list, an immutable vector or an immutable hash,
runs as that part wherever it is called. Those for which @racket[as-it-is?] answers true stay as they are. The kernel's own code hands over nothing,
and gets the value back. One whose part has ended, or has no grant for views any more, is refused when it is called; @racket[handed-over-ended?] says so before.
@racket[hand] leaves as they are what @racket[rallys-values-in!] was told of.

@examples[#:eval ev
(handed-over? (hand-over add1 (lambda (p) #f)))
(handed-over-ended? add1)
(hand add1)
]}

@deftogether[(
@defproc[(run-apart-with! [#:problem problem (-> (or/c #f string?))] [#:start start (-> owner? path? string? list? (-> (-> any) any) any)]) void?]
@defproc[(owner-grant [part owner?] [request any/c]) (or/c #f grant?)]
@defproc[(doors-elsewhere! [there procedure?]) void?]
@defproc[(start-work [work (-> any)]) any]
)]{
For the program: parts of other people's in programs of their own. @racket[start] is called in place of loading the part's code, with its owner, its folder, the hash of its content, what it was given, and a procedure that calls
another as the part. It returns at once, and registers what the part has when the other program says it. @racket[problem] says why this system cannot do that, or gives @racket[#f]. @racket[owner-grant] is the grant with which
something is then done for the part.

In the other program there is a kernel too. @racket[doors-elsewhere!] is told there where each door leads: @racket[there] is called with the door's name and its arguments.
@racket[start-work] is what a part has under that name.

@examples[#:eval ev
(run-apart-with! #:problem (lambda () "this is an example") #:start void)
(apart-problem)
(owner-grant (first (loaded-owners)) '(file "/etc/hosts" read))
(eval:alts (doors-elsewhere! list) (void))
(eval:alts (start-work void) (void))
]}

@defproc[(names-for-parts) (hash/c symbol? (listof symbol?))]{
The names that a part can write and that are not Racket's, by the library that has them. Those of the language itself stand under @racket['rackmac/part].

@examples[#:eval ev
(memq 'register! (hash-ref (names-for-parts) 'rackmac/part))
]}

@defproc[(every-name-for-parts) (hash/c symbol? (listof symbol?))]{
The same, with the names that Racket has too: all that can be offered while a part is written.

@examples[#:eval ev
(and (memq 'hash-ref (hash-ref (every-name-for-parts) 'rackmac/part)) #t)
(memq 'hash-ref (hash-ref (names-for-parts) 'rackmac/part))
]}

@defproc[(file-that-defines [library symbol?] [name symbol?]) (or/c #f (cons/c path? symbol?))]{
Where a name that a library exports is defined: the file, and the name there, which can be another one. The library is one that a part may require, or one of
Racket's, which is loaded for this and not run. The result is @racket[#f] when it does not export the name, or when the name is part of Racket itself and in no file.

@examples[#:eval ev
(cdr (file-that-defines 'rackmac/part 'make-command))
(file-that-defines 'rackmac/part 'cons)
]}

@defproc[(call-window [thunk (-> any)] [#:within within (-> (-> any) any)]) any]{
For a library that parts use: does the window's own work for the running part, with the kernel's settings and on the same thread. It is refused when the part
has no grant for views of elements. @racket[within] is given the thunk and runs it; without it, what @racket[run-outside-in!] was given does.

@examples[#:eval ev
(call-window (lambda () (+ 1 2)))
]}

@defproc[(run-outside-in! [around (-> (-> any) any)]) void?]{
For the program: what goes round the kernel's and the program's own code whenever a part has called it. A toolkit that keeps for itself whose code runs is told
there that it is not the part's. @racket[around] runs the thunk that it is given, and gives its results.

@examples[#:eval ev
(run-outside-in! (lambda (thunk) (thunk)))
]}

@defproc[(rallys-values-in! [own? (-> procedure? any/c)]) void?]{
Tells which procedures are values of the window's toolkit, such as an action. When a part goes round a function of another part on the window's thread, what they give each other
runs as the part whose it is, and these are given as they are.

@examples[#:eval ev
(rallys-values-in! (lambda (_) #f))
]}

@defproc[(kernels-own [proc procedure?]) procedure?]{
For what the program gives a part to call: a procedure that does the same, and runs as the kernel and not as the part that calls it.

@examples[#:eval ev
((kernels-own add1) 1)
]}

@defproc[(parts-own [proc procedure?]) procedure?]{
For a library that parts use: a procedure that does the same, and runs as the part that is running now, whoever calls it, with the deadline of presenting a
value. For one that the program keeps inside a value of its own.

@examples[#:eval ev
((parts-own add1) 1)
]}

@defproc[(declare-form-needs! [form symbol?] [request request?]) void?]{
For a form of the program's own that registers something for a part: what the part has to have been given for it. The command that loads a part being written then puts that into the
part's manifest when the part uses the form.

@examples[#:eval ev
(declare-form-needs! 'tidy-before-saving! '(documents change))
]}

@deftogether[(
@defproc[(ask-with! [ask (-> permission-question? (-> (or/c boolean? string?) any) any)]) void?]
@defproc[(near-with! [near (-> (listof path?))]) void?]
@defproc[(declare-reach! [kind symbol?] [name symbol?] [permission (or/c 'files 'network 'programs 'secrets 'full)]) void?]
@defproc[(permit-part! [part owner?] [request request?] [do-it (-> any)]) void?]
@defproc[(permission-question? [v any/c]) boolean?]
@defproc[(permission-question-part [q permission-question?]) symbol?]
@defproc[(permission-question-own? [q permission-question?]) boolean?]
@defproc[(permission-question-request [q permission-question?]) request?]
@defproc[(permission-question-permission [q permission-question?]) symbol?]
@defproc[(permission-question-how [q permission-question?]) (or/c 'command 'start 'act 'work)]
@defproc[(permission-question-level [q permission-question?]) (or/c 'each 'once)]
)]{
For the program: how the person is asked before a part uses what is restricted. @racket[ask-with!] gives the procedure that shows a question; it is called on a thread of the kernel's, with the question and
a procedure that takes the answer once: @racket[#f], @racket[#t], or the path of a program that was asked for by name. Until there is one, what was approved when the part was loaded stands.
@racket[near-with!] gives the folders and files that nothing is asked about. @racket[declare-reach!] says that a command or a service of the program's reaches outside, so that a part that calls it or goes
round it is asked as if it did that itself. @racket[permit-part!] is for what the program does on a part's word: @racket[do-it] is called at once, or when the person has allowed it.

@racket[permission-question-how] says what the answer is for: a command that is run again, a part that is loaded then, one thing that is done then, or work that waits.

@examples[#:eval ev #:label #f
(near-with! (lambda () '()))
(declare-reach! 'command 'open-far 'network)
(permission-of '(wrap (command open-far)))
(permit-part! (first (loaded-owners)) '(open-with-system) void)
(define (show q answer!)
  (printf "~a: ~s, ~a, ~a, ~a, ~a\n" (permission-question-part q) (permission-question-request q) (permission-question-permission q)
          (permission-question-how q) (permission-question-level q) (permission-question-own? q))
  (answer! #f))
(eval:alts (ask-with! show) (void))
(permission-question? 'no)
]}

@defproc[(call-view [make procedure?]) any]{
For the program: makes a part's view. @racket[make] was handed over by the part, and may take as long as loading does.

@examples[#:eval ev
(eval:error (call-view void))
]}

@(close-eval ev)
