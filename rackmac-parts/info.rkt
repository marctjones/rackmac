#lang info
;; Rackmac's shipped parts (docs/REDESIGN.md §3.12). Each folder is a part, in `#lang rackmac/part`, which the kernel's loader
;; reads as data and compiles in the part's own compartment, so raco compiles only the benchmarks and the tests.
(define collection "rackmac-parts")
(define deps '("base" "rally" "rackmac-kernel"))
(define build-deps '("rackcheck" "rackunit-lib"))
(define parts '("documents" "history" "settings" "text" "picker" "files" "session" "keys" "menus" "panels" "outline" "folders" "editor" "markdown" "wordprocessor" "sheets" "pictures" "slides" "pdf" "mail" "pages" "versions" "text-tools" "clipboard-history" "spelling" "today" "calendar" "assistant"))
(define compile-omit-paths parts)
(define test-omit-paths (cons "bench" parts))
(define pkg-desc "Rackmac's shipped parts: documents, undo, settings, text, the picker, files, the session, keys, menus, the side panels, the outline, folders of notes, the editor, Markdown notes, the word processor, Docling documents, CSV and .xlsx files, pictures, .pptx files, PDF files, saved mail, web pages and RTF files, earlier versions of documents, tools for lines and words, what was copied before, spelling, the tasks of all notes, a calendar of what is due, and the assistant")
(define pkg-authors '("marctjones"))
(define license 'MIT)
