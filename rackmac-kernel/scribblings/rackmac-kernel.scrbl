#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base racket/treelist rackmac-kernel rackmac-kernel/window))

@(define ev (make-base-eval))
@(ev '(require rackmac-kernel racket/contract/base racket/treelist racket/list
               racket/file (only-in rackmac-text/main selection-cursor)))

@title{rackmac-kernel: the kernel of Rackmac}
@author["marctjones"]

@defmodule[rackmac-kernel]

The kernel is what every part of Rackmac is built on: documents as immutable
values, one stream of @tech{transactions} that changes them, a @tech{registry} that holds everything
parts add, @tech{commands} with typed arguments, one rule that says which entry applies where,
owners that do no more than they were given, and a loop that keeps typing fast. It has no GUI and needs only
@racketmodname[racket/base] and the text package.

Everything below but the last section is provided by @racketmodname[rackmac-kernel], and each section names a smaller
module that provides its part.

A first look: a command that puts a sign at the start of a note, run as a menu would run it, and
undone.

@examples[#:eval ev #:label #f
(define-command (shout [sign string-type])
  #:title "Shout"
  #:help "Puts a sign at the start of the note."
  (make-transaction (context-document ctx)
                    (text-change (list (list 0 0 sign)))
                    #:base (document-record-version (context-record ctx))
                    #:label "Shouting"))
(define (change-workspace! change)
  (task-commit! (make-transaction 'workspace change
                                  #:base (workspace-version (current-workspace)))))
(define note (workspace-next-docref (current-workspace)))
(change-workspace! (open-change 'text (make-text-value "hello") #f))
(change-workspace! (view-change 'main (make-view-state note)))
(define (here) (make-context (current-workspace) #:view 'main))
(run-command 'shout (here) #:arguments '("! "))
(define (words) (text-value-string (workspace-ref (current-workspace) note)))
(words)
(task-commit! (undo-transaction (current-workspace) note))
(words)
]

@table-of-contents[]

@; ===================================================================================================
@section[#:tag "values"]{Documents and the workspace}

@defmodule[rackmac-kernel/value]

A @deftech{document} is any value whose struct implements @racket[gen:document] and
@racket[gen:presentable]. A @deftech{document kind} says how such values are read from a file and what
they look like. The @deftech{workspace} is the one value that holds every open document, the views on
them and the messages shown to the person.

@defidform[gen:document]{
The generic interface of document values: @racket[document-encode] and
@racket[document-summary].

@examples[#:eval ev
(struct tally (count)
  #:transparent
  #:methods gen:document
  [(define (document-encode t) (string->bytes/utf-8 (number->string (tally-count t))))
   (define (document-summary t) (format "~a counted" (tally-count t)))]
  #:methods gen:presentable
  [(define (present-text t) (number->string (tally-count t)))])
(document? (tally 3))
]}

@deftogether[(
@defproc[(document? [v any/c]) boolean?]
@defproc[(document-encode [d document?]) bytes?]
@defproc[(document-summary [d document?]) string?]
)]{
Whether a value is a document; the bytes its file holds; and one line about it for a person.

@examples[#:eval ev
(document-encode (make-text-value "one\ntwo"))
(document-summary (tally 3))
]}

@defproc[(make-document-kind [name symbol?]
                             [#:value/c value/c flat-contract?]
                             [#:decode decode (->* (bytes?) (#:source (or/c #f path?)) any/c)]
                             [#:empty empty (-> any/c)]
                             [#:examples samples (non-empty-listof any/c)]
                             [#:doc doc string?]
                             [#:parent parent (or/c #f symbol?) #f]
                             [#:files files (listof string?) '()]
                             [#:round-trip round-trip (or/c 'exact 'lossy) 'exact]
                             [#:type type (or/c #f symbol?) #f]
                             [#:generator generator any/c #f]
                             [#:place-message place-message (or/c #f (-> any/c any/c)) #f])
         document-kind?]{
A kind of document. Every example is shown and, unless @racket[round-trip] is @racket['lossy], encoded
and decoded again here, so a kind that cannot show or keep its own examples is refused at once.
@racket[files] are file name endings. @racket[parent] is the kind this one is a special case of: what
is registered for the parent applies to the child. @racket[type] is the presentation type of its
values. @racket[generator] makes a random value from a @racket[pseudo-random-generator], for tests.
@racket[place-message] turns a value into what @racket[place-apply] can send.

@examples[#:eval ev
(define tally-kind
  (make-document-kind 'tally
    #:value/c tally?
    #:decode (lambda (bytes #:source [source #f])
               (tally (string->number (bytes->string/utf-8 bytes))))
    #:empty (lambda () (tally 0))
    #:examples (list (tally 0) (tally 12))
    #:files '(".tally")
    #:doc "A number that is counted up."))
(register! 'document-kind 'tally tally-kind)
(eval:error
 (make-document-kind 'forgetful
   #:value/c tally?
   #:decode (lambda (bytes #:source [source #f]) (tally 0))
   #:empty (lambda () (tally 0))
   #:examples (list (tally 12))
   #:doc "Forgets."))
]}

@defstruct*[document-kind ([name symbol?] [parent (or/c #f symbol?)] [value/c flat-contract?]
                           [decode procedure?] [empty (-> any/c)] [files (listof string?)]
                           [examples (non-empty-listof any/c)] [doc string?]
                           [round-trip (or/c 'exact 'lossy)] [type (or/c #f symbol?)]
                           [generator any/c] [place-message (or/c #f procedure?)]
                           [methods (or/c #f hash?)])
            #:omit-constructor]{
What @racket[make-document-kind] makes.

@examples[#:eval ev
(document-kind-files tally-kind)
((document-kind-decode tally-kind) #"7")
]}

@defthing[text-kind document-kind?]{
The one kind of document the kernel ships besides settings: text, whose values are
@racket[text-value]s.

@examples[#:eval ev
(document-kind-name text-kind)
((document-kind-empty text-kind))
]}

@deftogether[(
@defproc[(docref? [v any/c]) boolean?]
@defproc[(root? [v any/c]) boolean?]
@defthing[settings-docref docref?]
)]{
A @deftech{docref} names an open document for as long as the session lasts, and is never used twice.
A @deftech{root} is what a transaction changes: a docref, or @racket['workspace].
@racket[settings-docref] names the person's settings, a document that is always open.

@examples[#:eval ev
(docref? note)
(root? 'workspace)
(document-record-kind (workspace-document (current-workspace) settings-docref))
]}

@defstruct*[document-record ([ref docref?] [kind symbol?] [value any/c] [source (or/c #f path?)]
                             [version exact-nonnegative-integer?]
                             [content-version exact-nonnegative-integer?]
                             [saved-version (or/c #f exact-nonnegative-integer?)]
                             [modes (listof symbol?)] [history history?])
            #:omit-constructor]{
An open document as the workspace holds it. @racket[version] counts its transactions;
@racket[content-version] is the version of the last one that changed more than derived data.

@examples[#:eval ev
(define record (workspace-document (current-workspace) note))
(document-record-kind record)
(document-record-version record)
]}

@defproc[(document-modified? [record document-record?]) boolean?]{
Whether there is something to save: the content has changed since it was opened or saved, or a
@racket[saved-change] with @racket[#f] said that it is on no disk.

@examples[#:eval ev
(document-modified? record)
]}

@defstruct*[workspace ([documents hash?] [order treelist?] [layout any/c] [focus (or/c #f view-id?)]
                       [views hash?] [messages treelist?] [version exact-nonnegative-integer?]
                       [history history?] [next exact-nonnegative-integer?])
            #:omit-constructor]{
Everything that is open. @racket[documents] maps docrefs to records, @racket[order] is their order,
@racket[views] maps view ids to @racket[view-state]s, and @racket[layout] is the shell's own data.

@examples[#:eval ev
(define w (current-workspace))
(treelist-length (workspace-order w))
(hash-keys (workspace-views w))
]}

@deftogether[(
@defproc[(workspace-document [w workspace?] [ref docref?]) (or/c #f document-record?)]
@defproc[(workspace-ref [w workspace?] [root root?]) any/c]
@defproc[(workspace-next-docref [w workspace?]) docref?]
)]{
A document's record, or @racket[#f] when it is not open; the value of a root; and the docref that the
next document to be opened will have.

@examples[#:eval ev
(workspace-ref w note)
(workspace-document w (workspace-next-docref w))
]}

@deftogether[(
@defstruct*[view-state ([ref docref?] [presentation symbol?] [selection any/c] [scroll any/c]
                        [modes (listof symbol?)])
            #:omit-constructor]
@defproc[(make-view-state [ref docref?] [#:presentation presentation symbol? 'text]
                          [#:selection selection any/c #f] [#:scroll scroll any/c #f]
                          [#:modes modes (listof symbol?) '()])
         view-state?]
@defproc[(view-id? [v any/c]) boolean?]
)]{
One view of a document: how it is shown, what is selected and which modes are on in it. A view id is a
symbol or a number. A selection moves with every change to its document.

@examples[#:eval ev
(view-state-presentation (make-view-state note))
(view-state-modes (make-view-state note #:modes '(focus)))
(view-id? 'main)
]}

@deftogether[(
@defstruct*[message ([text string?] [level (or/c 'info 'warning 'error)] [owner owner?])
            #:omit-constructor]
@defproc[(make-message [text string?] [#:level level (or/c 'info 'warning 'error) 'info]) message?]
)]{
Words for the person. The owner is whoever's code makes the message; it cannot be given.

@examples[#:eval ev
(define m (make-message "Saved." #:level 'info))
(message-text m)
(message-owner m)
]}

@subsection{Text}

@deftogether[(
@defstruct*[text-value ([text any/c] [properties any/c] [fields (and/c hash? immutable?)])
            #:omit-constructor]
@defproc[(make-text-value [text (or/c string? bytes? any/c)] [#:properties properties any/c empty]
                          [#:fields fields (and/c hash? immutable?) (hasheq)])
         text-value?]
@defproc[(text-value-string [v text-value?]) string?]
@defproc[(text-value-field [v text-value?] [name symbol?]) any/c]
)]{
A text document's value: a rope and its property set, both from the text package, and named fields of
data derived from the text. A field that is a decoration set moves with every edit. Two values with
the same text are equal, whatever edits made them.

@examples[#:eval ev
(define v (make-text-value "one two" #:fields (hasheq 'word-count 2)))
(text-value-string v)
(text-value-field v 'word-count)
(text-value-field v 'nothing)
]}

@deftogether[(
@defproc[(text-value-length [v text-value?]) exact-nonnegative-integer?]
@defproc[(text-value-ref [v text-value?] [from exact-nonnegative-integer?]
                         [to exact-nonnegative-integer?])
         string?]
)]{
The number of characters, and those of a stretch. These two are read on every keystroke, and are the only
functions of the kernel without a contract: a wrong argument fails inside the text package.

@examples[#:eval ev
(text-value-length v)
(text-value-ref v 4 7)
]}

@deftogether[(
@defproc[(text-change [edits (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))]
                      [#:effects effects list? '()])
         text-change?]
@defproc[(text-change? [v any/c]) boolean?]
@defproc[(text-change-edits [c text-change?]) list?]
@defproc[(text-change-effects [c text-change?]) list?]
)]{
A change to a text: each edit replaces the characters from the first position up to the second with a
string. All positions are those of the text before the change. An effect sets or removes a field.

@examples[#:eval ev
(define c (text-change '((0 3 "ONE") (7 7 " three"))))
(define-values (after inverse) (change-apply c v))
(text-value-string after)
(define-values (before _again) (change-apply inverse after))
(equal? before v)
(text-change-edits c)
(text-change-effects c)
]}

@deftogether[(
@defproc[(set-field [name symbol?] [value any/c]) any/c]
@defproc[(remove-field [name symbol?]) any/c]
)]{
Effects of a @racket[text-change]: give a field a value, or take it out.

@examples[#:eval ev
(define-values (counted _c)
  (change-apply (text-change '() #:effects (list (set-field 'letters 6) (remove-field 'word-count))) v))
(text-value-fields counted)
]}

@; ===================================================================================================
@section[#:tag "transactions"]{Changes and transactions}

@defmodule[rackmac-kernel/transaction]

A @deftech{change} says what is different, as data. A @deftech{transaction} is a change to one
@tech{root}, made for one version of it, with who made it. Everything in this section is a pure
function; @secref["store"] is where the running editor changes.

@defidform[gen:change]{
The generic interface of changes. @racket[change-apply] is required. The others have defaults, which
are right for a change that replaces a whole value.

@examples[#:eval ev
(struct count-up (by)
  #:transparent
  #:methods gen:change
  [(define (change-apply c t)
     (values (tally (+ (tally-count t) (count-up-by c))) (count-up (- (count-up-by c)))))
   (code:comment "adding means the same whatever was added in between")
   (define (change-rebase c over) c)])
(change-apply (count-up 2) (tally 1))
]}

@deftogether[(
@defproc[(change? [v any/c]) boolean?]
@defproc[(change-apply [c change?] [value any/c]) (values any/c change?)]
@defproc[(change-rebase [c change?] [over change?]) (or/c #f change?)]
@defproc[(change-merge [first change?] [then change?]) (or/c #f change?)]
@defproc[(change-neutral? [c change?]) boolean?]
@defproc[(change-map-selection [c change?] [selection any/c]) any/c]
)]{
@racket[change-apply] gives the new value and the change that undoes it. @racket[change-rebase] gives
the same intention for a value that @racket[over] has changed, or @racket[#f] when there is none.
@racket[change-merge] gives one change that does both. A neutral change moves nothing that another
change refers to. @racket[change-map-selection] moves a selection past the change.

@examples[#:eval ev
(define typed (text-change '((4 4 "more "))))
(define earlier (text-change '((0 0 ">> "))))
(text-change-edits (change-rebase typed earlier))
(change-rebase (count-up 1) (count-up 5))
(change-neutral? typed)
(define both (change-merge earlier (text-change '((3 3 "!")))))
(define-values (merged _m) (change-apply both v))
(text-value-string merged)
(change-map-selection earlier (selection-cursor 2))
(change? 5)
]}

@defproc[(change-sequence [changes (listof change?)]) change?]{
One change that does each in turn; each is made for the value that those before it leave.

@examples[#:eval ev
(change-apply (change-sequence (list (count-up 1) (count-up 2))) (tally 0))
]}

@subsection{Changes to the workspace}

@deftogether[(
@defproc[(open-change [kind symbol?] [value any/c] [source (or/c #f complete-path?)]) change?]
@defproc[(close-change [ref docref?]) change?]
@defproc[(source-change [ref docref?] [source (or/c #f complete-path?)]) change?]
@defproc[(saved-change [ref docref?] [version (or/c #f exact-nonnegative-integer?)]) change?]
@defproc[(mode-change [target (or/c docref? view-id?)] [mode symbol?] [on? boolean?]) change?]
)]{
Opens a document, which gets the docref @racket[workspace-next-docref] says; closes one, with its
views; names its file; marks a version of it as the saved one, or with @racket[#f] its content as work
that is on no disk, as what is recovered after a crash is; and turns a mode on or off in a
document or a view.

@examples[#:eval ev
(define (try w change)
  (define-values (after _inverse)
    (apply-transaction w (make-transaction 'workspace change #:base (workspace-version w))))
  after)
(define w1 (try (current-workspace) (open-change 'tally (tally 1) #f)))
(define ref (last (treelist->list (workspace-order w1))))
(workspace-ref w1 ref)
(define w2 (try w1 (saved-change ref 0)))
(document-modified? (workspace-document w2 ref))
(define w3 (try w2 (source-change ref (string->path "/tmp/a.tally"))))
(document-record-source (workspace-document w3 ref))
(define w4 (try w3 (mode-change ref 'focus #t)))
(document-record-modes (workspace-document w4 ref))
(workspace-document (try w4 (close-change ref)) ref)
]}

@deftogether[(
@defproc[(view-change [id view-id?] [state (or/c #f view-state?)]) change?]
@defproc[(focus-change [id (or/c #f view-id?)]) change?]
@defproc[(layout-change [layout any/c]) change?]
@defproc[(message-change [m message?]) change?]
)]{
Sets or, with @racket[#f], removes a view; says which view has the focus; replaces the shell's layout;
and adds a message for the person.

@examples[#:eval ev
(define w5 (try (try w1 (view-change 'side (make-view-state ref))) (focus-change 'side)))
(workspace-focus w5)
(workspace-layout (try w5 (layout-change '(columns main side))))
(message-text (treelist-last (workspace-messages (try w5 (message-change (make-message "Done."))))))
]}

@subsection{Transactions}

@deftogether[(
@defproc[(make-transaction [root root?] [change change?] [#:base base exact-nonnegative-integer?]
                           [#:label label (or/c #f string?) #f] [#:undoable? undoable? boolean? #t])
         transaction?]
@defstruct*[transaction ([root root?] [change change?] [base exact-nonnegative-integer?]
                         [label (or/c #f string?)] [undoable? boolean?] [origin origin?])
            #:omit-constructor]
@defstruct*[origin ([owner owner?] [event (or/c #f 'person)] [command (or/c #f symbol?)]
                    [run (or/c #f exact-nonnegative-integer?)])
            #:omit-constructor]
)]{
@racket[base] is the version of the root that the change was made for. @racket[label] is what Undo
calls the step. The origin says whose code made the transaction, in which command and run, and whether
a person's key or click started it. It is read from the running program and cannot be given, and both
structs are sealed, so no code can sign another's name.

@examples[#:eval ev
(define tx (make-transaction ref (count-up 1) #:base 0 #:label "Counting"))
(transaction-label tx)
(origin-owner (transaction-origin tx))
]}

@deftogether[(
@defproc[(apply-transaction [w workspace?] [tx transaction?]) (values workspace? transaction?)]
@defproc[(root-version [w workspace?] [root root?]) (or/c #f exact-nonnegative-integer?)]
)]{
Applies a transaction to a workspace that is a value, giving the new workspace and the inverse
transaction. One made for another version raises @racket[exn:fail:kernel:stale?]. The version of a
document that is not open is @racket[#f].

@examples[#:eval ev
(define-values (w6 back) (apply-transaction w1 tx))
(workspace-ref w6 ref)
(root-version w6 ref)
(define-values (w7 _b) (apply-transaction w6 back))
(workspace-ref w7 ref)
(eval:error (apply-transaction w6 tx))
]}

@deftogether[(
@defproc[(undo-transaction [w workspace?] [root root?]) (or/c #f transaction?)]
@defproc[(redo-transaction [w workspace?] [root root?]) (or/c #f transaction?)]
@defproc[(history-labels [w workspace?] [root root?]) (values (listof string?) (listof string?))]
@defproc[(history? [v any/c]) boolean?]
)]{
The transaction that takes back the last undoable run of a root, or does it again; @racket[#f] when
there is none. What a command does in one run is one step, and typing without a pause is joined.
Changes made since by derived data are kept. @racket[history-labels] gives the steps that can be
undone and redone, the next one first.

@examples[#:eval ev
(run-command 'shout (here) #:arguments '("? "))
(history-labels (current-workspace) note)
(task-commit! (undo-transaction (current-workspace) note))
(history-labels (current-workspace) note)
(task-commit! (redo-transaction (current-workspace) note))
(words)
(history? (document-record-history (workspace-document (current-workspace) note)))
]}

@; ===================================================================================================
@section[#:tag "store"]{The store}

@defmodule[rackmac-kernel/store]

The @deftech{store} holds the running editor's one workspace. It changes only through one stream of
commits, on the loop's thread, that anyone may read and listen to.

@defproc[(current-workspace) workspace?]{
The workspace as it is now. It is a value: what is read from it stays as it was.

@examples[#:eval ev
(workspace? (current-workspace))
]}

@defproc[(commit! [transactions (or/c transaction? (listof transaction?))])
         (or/c 'committed 'stale 'gone)]{
Commits from inside a running command, or from a listener. Most commands return their transactions
instead, which commits them together at the end. A list is committed whole or not at all. A
transaction made for an older version is rebased over what came between, when that is possible, and is
@racket['stale] when it is not; @racket['gone] says that the document is closed. Background work uses
@racket[task-commit!].

@examples[#:eval ev
(define-command (count-to-three)
  #:title "Count to three" #:help "Writes three numbers, showing each."
  (for ([n '("1 " "2 " "3 ")])
    (commit! (make-transaction (context-document ctx) (text-change (list (list 0 0 n)))
                               #:base (root-version (current-workspace) (context-document ctx))))))
(run-command 'count-to-three (here))
(words)
(code:comment "one run is one step of Undo")
(task-commit! (undo-transaction (current-workspace) note))
(words)
]}

@defproc[(store-evt [version exact-nonnegative-integer?]) evt?]{
An event that is ready when the workspace's version is past @racket[version], and gives the workspace.

@examples[#:eval ev
(define old (workspace-version (current-workspace)))
(sync/timeout 0 (store-evt old))
(task-commit! (redo-transaction (current-workspace) note))
(workspace? (sync/timeout 0 (store-evt old)))
]}

@deftogether[(
@defstruct*[commit ([seq exact-nonnegative-integer?] [transaction transaction?] [inverse transaction?]
                    [before workspace?] [after workspace?] [time real?])
            #:omit-constructor]
@defproc[(recent-commits [n exact-nonnegative-integer?]) (listof commit?)]
)]{
One change of the workspace, as listeners are told of it, and the latest ones, newest first. The
setting @racketvalfont{kernel.commit-log-size} says how many are kept.

@examples[#:eval ev
(define latest (first (recent-commits 1)))
(transaction-root (commit-transaction latest))
(- (workspace-version (commit-after latest)) (workspace-version (commit-before latest)))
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
(presented-text->string (present-text (make-text-value "a rope")))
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
(define settings (workspace-ref (current-workspace) settings-docref))
(map setting-line-name (settings-lines (text->value settings "(rackmac-settings 1 (wrap #t))")))
(map text-problem-message (text->value settings "(rackmac-settings 1 (wrap #t)"))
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
@defproc[(present-root [w workspace?] [ref docref?] [#:type type (or/c #f symbol?) 'document])
         (or/c #f presented?)]
@defproc[(resolve-address [w workspace?] [a address?]) any/c]
@defproc[(refresh-presented [w workspace?] [p presented?]) (or/c #f presented?)]
)]{
An open document as something on screen; the value that is at an address now, or @racket[#f]; and a
presented value brought up to date, or @racket[#f] when it is gone. A value whose address no document
holds, such as a search result, stays as it is.

@examples[#:eval ev
(define shown (present-root (current-workspace) note))
(presented-type shown)
(run-command 'shout (here) #:arguments '("# "))
(define now (refresh-presented (current-workspace) shown))
(text-value-string (document-record-value (presented-value now)))
(text-value? (resolve-address (current-workspace) (address note '())))
]}

@deftogether[(
@defstruct*[subject ([focus (or/c #f presented?)] [selection (listof presented?)]
                     [range (or/c #f text-range?)])]
@defthing[no-subject subject?]
@defstruct*[text-range ([ref docref?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])]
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
                            (code:line #:shared? shared?))]]
@defstruct*[registry-kind ([name symbol?] [key/c contract?] [value/c contract?]
                           [combine (or/c 'resolve 'all)] [doc string?]
                           [role (or/c 'callback 'command 'service 'data 'task)]
                           [prepare (or/c #f procedure?)]
                           [access (or/c 'anyone 'kernel request? procedure?)] [shared? boolean?])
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

@examples[#:eval ev
(define-registry-kind greeting #:key symbol? #:value string? #:doc "Words to start a letter with.")
(register! 'greeting 'formal "Dear")
(entry-value (registry-lookup 'greeting 'formal))
(registry-kind-combine greeting-kind)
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
                          [operations (hash/c symbol? operation?)] [cell any/c])
            #:omit-constructor]
@defproc[(make-service-slot [name symbol?] [contract contract?] [default any/c] [#:doc doc string?]
                            [#:deadline deadline (and/c real? positive?) 20]
                            [#:scopes scopes (listof symbol?) '(everywhere)]
                            [#:operations operations (hash/c symbol? operation?) (hasheq)]
                            [#:cell-form form (or/c #f 'any 'list 'vector 'treelist 'hash 'string 'symbol 'number 'boolean) #f]
                            [#:cell-value value any/c #f])
         service-slot?]
@defstruct*[operation ([needs (or/c #f 'anyone request?)] [kept? boolean?])]
@defstruct*[provider ([name symbol?] [implementation any/c] [title string?] [cell-grant any/c])
            #:omit-constructor]
@defproc[(make-provider [name symbol?] [implementation any/c] [title string?]) provider?]
@defproc[(service-ref [name symbol?] [chain scope-chain?]) any/c]
)]{
A @deftech{service} is one procedure, or a hash of them by operation, that can be replaced as a whole. A slot declares it, with a
contract and the provider that is always there; others are offered as entries of the kind
@racket['service], and the person's setting @racketidfont{services.name} chooses. A provider that
raises, breaks the contract or takes longer than the deadline, in milliseconds, is passed over for the
default, and after three failures it is set aside. A part offers a provider only with the grant
@racket[(provide _name)], and only the kernel declares a slot.

An @racket[operation] says what a part must have been given to call it: @racket[(call (service _name))] when
@racket[needs] is @racket[#f]. @racket[kept?] is false for an operation that only reads.

@examples[#:eval ev
(register! 'service-slot 'spell
           (make-service-slot 'spell (-> string? boolean?) (lambda (word) #t) #:deadline 100
                              #:doc "Says whether a word is spelt well."))
(register! 'setting 'services.spell
           (make-setting-spec 'services.spell symbol? 'default #:doc "The speller."))
(register! 'service 'spell
           (make-provider 'strict (lambda (word) (equal? word "word")) "Strict"))
((service-ref 'spell (context-scope (here))) "wrod")
(task-commit! (make-transaction settings-docref (setting-change 'services.spell 'strict)
                                #:base (root-version (current-workspace) settings-docref)))
((service-ref 'spell (context-scope (here))) "wrod")
(service-slot-doc (entry-value (registry-lookup 'service-slot 'clock)))
(operation-kept? (operation 'anyone #f))
]}

@deftogether[(
@defproc[(appoint-provider! [o owner?] [service symbol?] [#:on-trial? on-trial? boolean? #t]) void?]
@defproc[(appointed-provider [service symbol?]) (or/c #f owner?)]
@defproc[(accept-provider! [service symbol?]) void?]
@defproc[(restore-provider! [o owner?] [service symbol?]) (listof refused-call?)]
@defproc[(ship-provider! [service symbol?] [part symbol?] [load (-> owner?)]) void?]
@defstruct*[refused-call ([call any/c] [reason exn?]) #:omit-constructor]
)]{
A service with a @racket[_cell-form] keeps its value in the kernel, so the value stays while the part that
provides the service is replaced. It has one provider, which the kernel appoints; there is no default, and a
failure goes to the caller. The part must offer the service and hold the grant to provide it. On trial, the
value from before and the calls from then on are kept: @racket[accept-provider!] drops them, and
@racket[restore-provider!] gives the service back to an earlier provider, which plays the calls again from the
value of before. It gives the calls that no longer fit; the trial goes on until @racket[accept-provider!].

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
What went wrong, and in whose code, newest first. The service @racketidfont{reporter} is told of each.

@examples[#:eval ev
(define failing (register! 'commit-listener 'failing (lambda (c) (error "no idea"))))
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
@defproc[(in-document [ref docref?]) scope?]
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
(register! 'key-binding (key-chord "F5") (invocation-template 'count-to-three '()))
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
from the person's settings, from entries of the kind @racket['setting-value], and last the default. A
line of the person's that the contract refuses is reported and passed over.

@examples[#:eval ev
(define width (make-setting-spec 'width exact-positive-integer? 80 #:doc "Characters in a line."))
(register! 'setting 'width width)
(register! 'setting-value 'width 72 #:scope (in-kind 'text))
(setting-ref 'width (context-scope (here)))
(setting-ref 'width (root-scope-chain (current-workspace) (current-registry) 'workspace))
(setting-spec-default width)
]}

@deftogether[(
@defproc[(setting-change [name symbol?] [value any/c] [#:scope scope scope? everywhere]) change?]
@defproc[(setting-removal [name symbol?] [#:scope scope scope? everywhere]) change?]
)]{
Changes to the document @racket[settings-docref]: set a line of the person's settings, or remove it.

@examples[#:eval ev
(define (change-settings! change)
  (task-commit! (make-transaction settings-docref change
                                  #:base (root-version (current-workspace) settings-docref))))
(change-settings! (setting-change 'width 60 #:scope (in-kind 'text)))
(setting-ref 'width (context-scope (here)))
(change-settings! (setting-removal 'width #:scope (in-kind 'text)))
(setting-ref 'width (context-scope (here)))
]}

@deftogether[(
@defidform[gen:settings]
@defproc[(settings? [v any/c]) boolean?]
@defproc[(settings-lines [s settings?]) (listof setting-line?)]
@defstruct*[setting-line ([name symbol?] [value any/c] [scope scope?]
                          [line (or/c #f exact-positive-integer?)])]
)]{
What the kernel needs of a value that holds a person's settings, whatever its file looks like: its
lines. A later line wins over an earlier one for the same scope.

@examples[#:eval ev
(struct my-settings (lines)
  #:methods gen:settings [(define (settings-lines s) (my-settings-lines s))])
(define mine (my-settings (list (setting-line 'width 60 everywhere 1))))
(settings? mine)
(map setting-line-value (settings-lines mine))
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
it returns the changes it wants made.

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
@racket[(name ctx arg ...)]. In the body, @racketidfont{ctx} is the @racket[context]. The body gives a
transaction, an invocation to run next, a list of them, or nothing.

An argument marked @racket[#:from-subject] is taken from what is selected or in focus, when that fits.
@racket[#:many] takes a list. An argument that is not given, not optional and not in the subject is
asked for; @racket[default] is the answer to propose. While @racket[applies] is false the command is
greyed out.

@examples[#:eval ev
(define-command (cut-range [range text-range-type #:from-subject])
  #:title "Cut out" #:help "Removes the selected text."
  #:applies (lambda (ctx) (text-value? (context-value ctx)))
  (make-transaction (text-range-ref range)
                    (text-change (list (list (text-range-from range) (text-range-to range) "")))
                    #:base (document-record-version (context-record ctx))))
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

@defproc[(commands-for [ctx context?] [values (listof presented?)]) (listof command?)]{
The commands that can be used on values on screen, for a context menu: those with a
@racket[#:from-subject] argument that takes them, and that apply here. The default of the values' type
comes first.

@examples[#:eval ev
(define-command (finish [t todo-type #:from-subject]) #:title "Finish" #:help "Marks it done." (void))
(define-command (drop [t todo-type #:from-subject]) #:title "Drop" #:help "Forgets it." (void))
(map command-title (commands-for (here) (list row)))
]}

@subsection{Contexts}

@deftogether[(
@defproc[(make-context [w workspace?] [#:view view (or/c #f view-id?) (workspace-focus w)]
                       [#:subject subject subject? no-subject] [#:source source symbol? 'script]
                       [#:extend? extend? boolean? #f])
         context?]
@defstruct*[context ([workspace workspace?] [view (or/c #f view-id?)] [document (or/c #f docref?)]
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
screen lives; and the same context over the workspace as it is now, for a command that has committed
and goes on.

@examples[#:eval ev
(document-record? (context-record ctx))
(text-value? (context-value ctx))
(context-setting ctx 'width)
(define-command (duplicate [d document-type #:from-subject])
  #:title "Duplicate" #:help "Opens another document with the same text."
  (make-transaction 'workspace (open-change (document-record-kind d) (document-record-value d) #f)
                    #:base (workspace-version (context-workspace ctx)) 
                    #:label (if (context-argument-address ctx 'd) "Duplicate the one shown" "Duplicate")))
(run-command 'duplicate
             (make-context (current-workspace) #:view 'main
                           #:subject (subject (present-root (current-workspace) note) '() #f)))
(transaction-label (commit-transaction (first (recent-commits 1))))
(eq? (context-workspace (context-refresh ctx)) (current-workspace))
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

@; ===================================================================================================
@section[#:tag "hooks"]{Hooks}

@defmodule[rackmac-kernel/hook]

A @deftech{hook} is a named moment that is not a change to a document. (To hear of changes, register a
@racket['commit-listener].) The kernel has @racketidfont{before-command}, given an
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
The owners that are loaded; what one has registered; taking one away, with its entries, its threads and
its fields in documents; and whether a part was turned off because it failed too often, which lasts until it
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
Nothing uses these yet: @racket[(view elements)], @racket[(observe-input)] and @racket[(full)]. A part's @tt{start} is given a hash from each
request it was given to its grant. The kernel and the person hold everything and are given nothing.

@examples[#:eval ev
(request? '(documents read))
(request? '(everything))
(holds? (current-owner) '(documents read))
(owner-requests (current-owner))
(grant? '(documents read))
(eval:error (grant-request '(documents read)))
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
@defproc[(exn:fail:kernel:stale? [v any/c]) boolean?]
@defproc[(exn:fail:kernel:unknown? [v any/c]) boolean?]
@defproc[(exn:fail:kernel:refused? [v any/c]) boolean?]
@defproc[(exn:fail:kernel:owner? [v any/c]) boolean?]
@defproc[(exn:fail:kernel:owner-owner [e exn:fail:kernel:owner?]) owner?]
@defproc[(exn:fail:kernel:owner-cause [e exn:fail:kernel:owner?]) any/c]
)]{
The kernel's exceptions, all kinds of the first: a change made for another version; no such entry; not
allowed; and a part's code that failed, with whose it was and what it raised.

@examples[#:eval ev
(define (caught thunk) (with-handlers ([exn:fail? values]) (thunk)))
(exn:fail:kernel:unknown? (caught (lambda () (run-command 'no-such-command (here)))))
(exn:fail:kernel:refused? (caught (lambda () (unload-owner! (current-owner)))))
(exn:fail:kernel:stale? (caught (lambda () (apply-transaction w6 tx))))
(exn:fail:kernel? (caught (lambda () (car '()))))
(define plain (caught (lambda () (car '()))))
(exn:fail:kernel:owner? plain)
(eval:error (exn:fail:kernel:owner-owner plain))
(eval:error (exn:fail:kernel:owner-cause plain))
]}

@; ===================================================================================================
@section[#:tag "time"]{The loop, Stop and background work}

@defmodule[rackmac-kernel/time]

Commands run one at a time, in order, on one thread. Everything slow runs beside it, on processors of
its own, from a snapshot of the workspace.

@deftogether[(
@defproc[(run-command [name symbol?] [ctx context?] [#:arguments arguments list? '()]
                      [#:key key (or/c #f key-chord?) #f])
         (or/c 'done cancelled? 'not-applicable 'stopped)]
@defproc[(invoke [name symbol?] [ctx context?] [#:arguments arguments list? '()]
                 [#:key key (or/c #f key-chord?) #f])
         void?]
)]{
Runs a command and waits until it and those it asked for next have ended, or only queues it. A command
that raises, or is stopped, leaves nothing of what it did. @racket[run-command] raises what the command
raised; it cannot be used inside a command, which calls the other command's procedure or returns an
invocation.

@examples[#:eval ev
(define-command (half-way) #:title "Half way" #:help "Fails after a change."
  (commit! (make-transaction (context-document ctx) (text-change '((0 0 "lost")))
                             #:base (document-record-version (context-record ctx))))
  (error "something broke"))
(define before-it (words))
(eval:error (run-command 'half-way (here)))
(equal? (words) before-it)
(invoke 'shout (here) #:arguments '("$"))
(run-command 'exclaim (here))
(words)
]}

@defproc[(stop!) void?]{
Stops the command that is running, whatever it is doing, with its background work, and puts back what it
changed. What is queued behind it still runs. It does nothing when no command runs.

@examples[#:eval ev
(define-command (for-ever) #:title "For ever" #:help "Never ends." (let loop () (loop)))
(define stopper (thread (lambda () (sleep 0.1) (stop!))))
(run-command 'for-ever (here))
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

@defproc[(start-kernel!) void?]{
Says that everything to be loaded is loaded: runs the hook @racketidfont{kernel-started}, once, and
starts computing @tech{derived values}.

@examples[#:eval ev
(start-kernel!)
]}

@subsection{Background work}

@deftogether[(
@defproc[(spawn-task [work (-> workspace? any)] [#:name name symbol? _inferred]) task?]
@defproc[(schedule-after [milliseconds exact-nonnegative-integer?] [work (-> any)]
                         [#:name name symbol? _inferred])
         task?]
@defproc[(task-commit! [transactions (or/c transaction? (listof transaction?))])
         (or/c 'committed 'stale 'gone)]
@defproc[(task-done-evt [t task?]) evt?]
@defproc[(task-cancel! [t task?]) void?]
@defproc[(task? [v any/c]) boolean?]
@defproc[(task-name [t task?]) symbol?]
)]{
Runs a procedure in the background, on a snapshot of the workspace or after a time. It belongs to who
started it, and ends with them, with the command it was started from if that is stopped, or when it is
cancelled. It commits with @racket[task-commit!], which waits for the loop; the answer
@racket['stale] means that the document moved on in a way the change cannot follow.

A task loads no module: require what it uses in a module of its owner's, not lazily in the task. Racket
does not guard loading between threads, so a module first needed in the background can be seen half made. One
that is loaded there anyway is reported by name.

@examples[#:eval ev
(define t
  (spawn-task #:name 'measure
              (lambda (w)
                (define n (text-value-length (workspace-ref w note)))
                (task-commit! (make-transaction note (text-change '() #:effects (list (set-field 'size n)))
                                                #:base (root-version w note) #:undoable? #f)))))
(task-name t)
(task? (sync (task-done-evt t)))
(text-value-field (workspace-ref (current-workspace) note) 'size)
(define later (schedule-after 60000 void))
(task-cancel! later)
(task? (sync/timeout 1 (task-done-evt later)))
]}

@deftogether[(
@defform[(define-derived name #:compute compute option ...)
         #:grammar [(option (code:line #:kind kind) (code:line #:field field)
                            (code:line #:debounce milliseconds) (code:line #:doc doc))]
         #:contracts ([compute (or/c (-> any/c any/c) (list/c module-path? symbol?))]
                      [kind symbol?] [field symbol?] [milliseconds exact-nonnegative-integer?]
                      [doc string?])]
@defstruct*[derived-spec ([name symbol?] [kind symbol?] [compute any/c] [field symbol?]
                          [debounce exact-nonnegative-integer?])
            #:omit-constructor]
)]{
A @deftech{derived value}: computed from each text document of a kind in the background, whenever its
content changes, and kept in a field of its value. It is not a step of Undo, and does not make the
document unsaved. With a module and the name of its function, it is computed in a place.

@examples[#:eval ev
(define-derived lines
  #:compute (lambda (v) (length (regexp-match* #rx"\n" (text-value-string v))))
  #:debounce 0)
(derived-spec-field lines)
(define (wait-for name)
  (let loop ()
    (define w (current-workspace))
    (or (text-value-field (workspace-ref w note) name)
        (begin (sync (store-evt (workspace-version w))) (loop)))))
(wait-for 'lines)
]}

@defproc[(place-apply [module (or/c module-path? path?)] [function symbol?] [message place-message-allowed?])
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
                           [compartment (or/c 'language 'place 'process)] [main string?])
            #:omit-constructor]
@defproc[(exn:fail:rackmac:part? [v any/c]) boolean?]
@defproc[(exn:fail:rackmac:part-field [e exn:fail:rackmac:part?]) symbol?]
)]{
What a manifest says. What it asks for is not granted by being asked. Only the @racket['language] compartment is built, so a part that asks for another is not loaded. What is
wrong in a manifest is an exception that names the field.

@examples[#:eval ev
(part-manifest-compartment (part-declaration adder))
(part-manifest-needs (part-declaration adder))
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
(define home-folder (make-temporary-directory))
(make-directory (build-path home-folder "shipped"))
(set-kernel-home! #:file (build-path home-folder "kernel.rktd") #:shipped (build-path home-folder "shipped"))
(safe-mode?)
(define-values (loaded to-ask) (load-parts! '() #:person (list asking)))
(map question-part to-ask)
]}

@deftogether[(
@defproc[(part-question [path path-string?]) (or/c #f question?)]
@defstruct*[question ([part symbol?] [path path?] [hash string?] [requests (listof request?)] [before (listof request?)])
            #:omit-constructor]
@defproc[(request-words [request request?]) string?]
@defproc[(answer-question! [q question?] [approved (listof request?)]) approval?]
@defproc[(approvals-now) (listof approval?)]
@defproc[(withdraw-approval! [a approval?]) void?]
)]{
What a prompt asks about a part, or @racket[#f] when this content was approved; each request in plain words; and the
person's answer, which is written to the kernel's file. @racket[question-before] has the requests that were approved
for other content of that part.

@examples[#:eval ev
(define q (part-question asking))
(map request-words (question-requests q))
(void (answer-question! q (question-requests q)))
(part-question asking)
(for-each withdraw-approval! (approvals-now))
(question? (part-question asking))
(delete-directory/files asking)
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
@section[#:tag "window"]{A part and the window}

@defmodule[rackmac-kernel/window]

For the program that has the window, and not part of @racketmodname[rackmac-kernel]. A window takes changes on its own
thread alone, so what a part gives it runs on that thread, with the part's settings put over the ones that hold there.
Nothing can end such a call. One that is late is reported when it returns, and the third within a minute turns the part off.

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
@defproc[(handed-over? [v any/c]) boolean?]
)]{
A value as the running part gives it to the window: each procedure in it, itself or in a list, an immutable vector or an immutable hash,
runs as that part wherever it is called. Those for which @racket[as-it-is?] answers true stay as they are. The kernel's own code hands over nothing,
and gets the value back.

@examples[#:eval ev
(handed-over? (hand-over add1 (lambda (p) #f)))
]}

@defproc[(call-window [thunk (-> any)]) any]{
For a library that parts use: does the window's own work for the running part, with the kernel's settings and on the same thread. It is refused when the part
has no grant for views of elements.

@examples[#:eval ev
(call-window (lambda () (+ 1 2)))
]}

@defproc[(call-view [make procedure?]) any]{
For the program: makes a part's view. @racket[make] was handed over by the part, and may take as long as loading does.

@examples[#:eval ev
(eval:error (call-view void))
]}

@(close-eval ev)
