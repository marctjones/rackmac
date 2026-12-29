#lang racket/base
;; The tools that a model has in Rackmac, as it is told of them: data alone, which assistant-tools.rkt gives something to do. The panel's assistant has those of its
;; conversation's level (docs/ASSISTANT.md), and a program that the person lets in those in claude-code-list (docs/CLAUDE-CODE.md). mcp.rkt tells of them before
;; Rackmac runs, so nothing here loads the kernel or a window.
(require racket/contract/base racket/list "assistant-access.rkt")
(provide
 (contract-out
  ;; fields: (list name type what) each, all of them needed but those whose type is in a list. type: 'string, 'integer, or 'changes, 'files or 'cells, lists of two strings.
  [struct listed ([name string?] [needs level?] [help string?] [fields (listof (list/c symbol? any/c string?))])]
  [assistant-list (listof listed?)]
  [claude-code-list (listof listed?)]
  [listed-schema (-> listed? hash?)]                 ; for JSON
  [listed-asks? (-> listed? boolean?)]               ; whether it waits for the person
  [about-parts string?]))                            ; how a part is written, for a model that may offer one

(struct listed (name needs help fields))

(define (pair-schema a b) (hasheq 'type "array" 'items (hasheq 'type "object" 'properties (hasheq a (hasheq 'type "string") b (hasheq 'type "string")) 'required (list (symbol->string a) (symbol->string b)))))
(define (field-schema f)
  (define type (if (pair? (second f)) (first (second f)) (second f)))
  (hash-set (case type [(string) (hasheq 'type "string")] [(integer) (hasheq 'type "integer")] [(changes) (pair-schema 'old_text 'new_text)] [(files) (pair-schema 'name 'text)] [(cells) (pair-schema 'cell 'content)] [else (hasheq)])
            'description (third f)))
(define (listed-schema t)
  (hasheq 'type "object" 'properties (for/hasheq ([f (in-list (listed-fields t))]) (values (first f) (field-schema f)))
          'required (for/list ([f (in-list (listed-fields t))] #:unless (pair? (second f))) (symbol->string (first f)))))

;; What is offered to the person has a reason for them to read.
(define why '(why string "In one or two sentences for the person, what this does and why."))
(define (listed-asks? t) (and (assq 'why (listed-fields t)) #t))       ; for change_document only when the person wants it so

(define looking
  (list
   (listed "search_rackmac" 'programming "Finds commands, keys, settings, parts, panels, services and names for parts by words in their title, name or description."
           '((words string "Words that all have to be in it.")))
   (listed "describe" 'programming "Says of one thing that search_rackmac found what it does, which part made it, and which others change it."
           '((kind string "Its kind, such as command.") (key string "Its name, as search_rackmac gave it.")))
   (listed "list_parts" 'programming "Lists all parts, how each of the person's own is doing, and the libraries that a part can require with the names in them." '())
   (listed "read_part" 'programming "Reads a file of a part, the person's own or one of Rackmac's, which are good examples. Without a file it lists the files."
           '((part string "The part's name.") (file (string) "The name of the file, such as main.rkt.")))
   (listed "recent_problems" 'programming "Lists what went wrong in parts lately, such as why one did not load." '())
   (listed "propose_part" 'programming
           "Offers a new part, a new version of one of the person's, or a changed copy of one of Rackmac's own (use that part's name). Give only the files that are new or that differ, each whole. The person sees the code, and is then asked what the part may reach."
           `((part string "The part's name.") (files files "The files, by name.") ,why))))

(define (reading document help)
  (listed "read_document" 'read help `((document integer ,document) (from_line (integer) "The first line to read, from 1. Leave it out to begin at the start."))))
(define assistant-list
  (append
   (list
    (reading "The document's number." "Reads one of the documents that the person gave you, as it is now, by its number. A long one comes in parts.")
    (listed "change_document" 'content
            "Changes the text of a document. Each old_text has to be in the document exactly once, word for word. In a Word document the letters that you leave as they are keep their formatting, and new ones look like those beside them."
            `((document integer "The document's number.") (changes changes "Each puts new_text in the place of old_text.") (why (string) "What this does and why, in a sentence for the person. Only when they are shown changes before they are made.")))
    (listed "change_cells" 'content
            "Changes cells of a spreadsheet, a .xlsx file. Give all that belong together in one call. Content is as the person would type it: a number, a date, words, or a formula with English names that begins with =. Empty content empties the cell. How a cell looks stays."
            `((document integer "The document's number.") (sheet (string) "The name of the sheet. Leave it out when there is only one.")
              (cells cells "Each has the name of a cell, such as B3, and its new content.") (why (string) "What this does and why, in a sentence for the person. Only when they are shown changes before they are made."))))
   looking
   (list
    (listed "change_setting" 'programming "Offers another value for a setting." `((setting string "The setting's name.") (value any "Its new value.") ,why))
    (listed "run_command" 'programming "Offers to run a command of Rackmac's as if the person had chosen it." `((command string "The command's name.") ,why)))))

;; No changes to documents or settings and no commands: what a program from outside may offer is a part, and nothing else.
(define claude-code-list
  (list*
   (listed "list_documents" 'read "Lists the documents that are open in Rackmac: the number, the name, the file, and whether there are changes that are not saved." '())
   (reading "The document's number, as list_documents gives it." "Reads one of the open documents as it is in Rackmac now, with what is not saved yet. A long one comes in parts.")
   looking))

(define about-parts
  (string-append
   "All in Rackmac are parts, which the person may call extensions: a folder with part.rktd, which is data, and modules in #lang rackmac/part, a small Racket without files, network or eval. "
   "The main module provides start, which is called with the grants and registers what the part adds, such as (register! 'command 'name (make-command 'name run #:title \"Title\" #:help \"One sentence.\")). "
   "part.rktd is (part 1 (id my-part) (needs (documents read))); leave needs out, or ask for as little as you can, since the person reads the list. "
   "Before you write a part, read one of Rackmac's own that does something alike with read_part, and look up names with search_rackmac and list_parts. Text-tools is a good first example. "
   "When a part does not load, read recent_problems and offer it again, corrected."))
