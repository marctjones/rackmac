#lang racket/base
;; What is pressed in Rackmac while a screen reader listens (rackmac #967): for each document of real-window/documents.rkt, a line for each step, with
;; what it is for and its keys. A key is as in hands.rkt, with its modifiers before it in a list, or a string of several characters to type.
(require racket/contract/base)
(provide (contract-out [steps (hash/c symbol? (cons/c string? (listof (cons/c string? (listof any/c)))))]))

(define (times n key) (for/list ([_ (in-range n)]) key))
(define steps
  (hasheq
   'note
   `("Garden Open Day.md"
     ("The empty line" down) ("The paragraph" down) ("A letter on" right) ("Its end" end)
     ("The empty line" down) ("The second heading" down) ("The empty line" down) ("A task that is done" down) ("One to do" down) ("The next" down)
     ("The empty line" down) ("The quote" down) ("The empty line" down) ("Into the table" down) ("A cell on" tab) ("The next row" tab tab) ("Out of it" down down down)
     ("The last line" down) ("Chosen" (shift home)) ("Nothing chosen" right)
     ("Typed" "hat ") ("Undone" (command "z"))
     ("Find a Command" (command shift "p")) ("Its words" "bold") ("The next one" down) ("Closed" escape)
     ("Find" (command "f")) ("What to find" "gate") ("Found" enter) ("Closed" escape))
   'word
   `("Agreement.docx"
     ("The paragraph" down) ("The heading" down) ("The first of a list" down) ("The second" down) ("The third" down) ("The heading" down)
     ("Into the table" down) ("A cell on" tab) ("The next row" tab) ("Out of it" down down)
     ("To the start" (command home)) ("A letter on" right) ("Typed" "x") ("Undone" (command "z")))
   'sheet
   `("Budget.xlsx"
     ("A row down" down) ("A column on" right) ("A row down" down) ("An empty cell" right right) ("Back" left left left)
     ("Two chosen" (shift down)) ("Three" (shift down)) ("One again" down)
     ("Typed" "77") ("Entered" enter) ("Back to it" up) ("Undone" (command "z"))
     ("Out of the cells" tab) ("On" tab) ("On" tab) ("On" tab))
   'slides
   `("River path.pptx"
     ("The next slide" right) ("The next" right) ("Back" left)
     ("To the notes" tab) ("On" tab) ("On" tab) ("On" tab) ("The list of slides" tab) ("Up in it" up)
     ("The slide show" (command shift enter)) ("The next slide" right) ("Over" escape))
   'pdf
   `("Leaflet.pdf"
     ("Down" down) ("Down" down) ("On" tab) ("On" tab) ("On" tab)
     ("Find a Command" (command shift "p")) ("Read as Text" "read as text") ("Its text" enter) ("Down" down) ("Down" down) ("Down" down))
   'settings
   `("Garden Open Day.md"
     ("Settings" (command ",")) ("On" tab) ("On" tab) ("On" tab) ("On" tab) ("On" tab))
   'permission       ; with the command of real-window/asker.rkt
   `("Garden Open Day.md"
     ("The question" (command shift "p") "fetch it" enter) ("On" tab) ("Back" tab) ("Refused" escape))
   'picture
   `("Orders.svg"
     ("On" tab) ("On" tab) ("On" tab))))
