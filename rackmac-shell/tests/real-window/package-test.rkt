#lang racket/base
;; The packaged application for macOS as a person has it, on GitHub's machines only (rackmac #939, #970): the disk image that tools/package/main.rkt made,
;; in the folder that RACKMAC_PACKAGE names, is opened and the application copied out of it, started by the system, given documents, typed in and
;; ended. Unlike scenes.rkt this looks from outside, since nothing of the test is in the program: the keys are the system's, and the window's
;; title, which is that of the document in front, is asked of the system.
(require "only-on-github.rkt" rackunit racket/file racket/list racket/path racket/port racket/string
         (only-in "../../../rally/rally/platform/paths.rkt" app-dirs-config app-dirs-data app-paths) "documents.rkt" "screen.rkt" (only-in "within-package.rkt" add-tests!)
         json (only-in "../../../rackmac-docx/main.rkt" docx->text docx-protection open-docx protection-edit word-text-settings word-text-string) (only-in "../../../rackmac-docx/tests/build.rkt" docx-bytes wml-namespaces) (only-in "../../../rackmac-llm/tests/server.rkt" events with-server)
         (only-in "../../../rackmac-sheets/main.rkt" cell-text open-workbook read-sheets)
         (only-in "../../../rally/rally/platform/private/native-set.rkt" native-set) (only-in pkg/lib pkg-directory) racket/runtime-path)

(define (made-in folder) (or (for/first ([f (in-list (directory-list folder #:build? #t))] #:when (path-has-extension? f #".dmg")) f) (error 'package-test "no disk image in ~a" folder)))
(define image (made-in (or (getenv "RACKMAC_PACKAGE") (error "RACKMAC_PACKAGE names no folder"))))
(define pictures (string->path (or (getenv "RACKMAC_TEST_PICTURES") (error "RACKMAC_TEST_PICTURES names no folder"))))
(define (look! name) (picture! (build-path pictures (format "app-~a.png" name))))

;; Runs a program: whether it ended with 0, and what it wrote. One that has not ended after two minutes is killed, and did not.
(define (run program #:minutes [minutes 2] . arguments)
  (define-values (process out in _errors) (apply subprocess #f #f 'stdout (find-executable-path program) arguments))
  (close-output-port in)
  (define said (open-output-string))
  (define reader (thread (lambda () (copy-port out said))))
  (define ended? (and (sync/timeout (* 60 minutes) process) #t))
  (unless ended? (subprocess-kill process #t))
  (sync/timeout 5 reader)
  (values (and ended? (eqv? 0 (subprocess-status process))) (string-append (if ended? "" (format "(killed after ~a minutes) " minutes)) (get-output-string said))))
(define (run! program . arguments)
  (define-values (ok? said) (apply run program arguments))
  (unless ok? (error 'run! "~a ~s: ~a" program arguments said))
  said)
(define (say form . values) (apply printf form values) (newline) (flush-output))   ; at once, for a run that is ended from outside

;; The minutes are for a machine that hangs, not a limit on speed.
(define (until what ok? #:seconds [seconds 60])
  (define end (+ (current-inexact-monotonic-milliseconds) (* 1000 seconds)))
  (let loop ()
    (cond [(ok?)]
          [(> (current-inexact-monotonic-milliseconds) end) (look! "failed") (error 'until "waited in vain for ~a" what)]
          [else (sleep 0.2) (loop)])))

(define-runtime-path repository "../../..")
(define application (build-path "/Applications" "Rackmac.app"))
(define program (build-path application "Contents" "MacOS" "Rackmac"))
(define (its-process)
  (define-values (ok? said) (run "pgrep" "-f" (path->string program)))
  (and ok? (car (string-split said))))
(define (system-events . lines)
  (run! "osascript" "-e" (string-join `("tell application \"System Events\" to tell process \"Rackmac\"" ,@lines "end tell") "\n")))
(define (window-title) (string-trim (system-events "return name of window 1")))     ; the document that is in front
(define (close-window! title)
  (system-events (format "click (first button of window ~s whose subrole is \"AXCloseButton\")" title))
  (until (format "~a to close" title) (lambda () (not (equal? (window-title) title)))))
;; Of the application's menu bar. A title may end with an ellipsis.
(define (choose! menu item)
  (void (system-events "set frontmost to true" (format "click menu item ~s of menu 1 of menu bar item ~s of menu bar 1" item menu))))
;; Answers a question that is a sheet on the window.
(define (answer! button)
  (define (there?) (string-contains? (system-events "if (exists sheet 1 of window 1) then" "return name of buttons of sheet 1 of window 1" "end if" "return \"\"") button))
  (until (format "a question with ~a" button) there?)
  (void (system-events (format "click button ~s of sheet 1 of window 1" button))))
(define (press! character . modifiers)
  (void (system-events "set frontmost to true" (format "keystroke ~s using {~a}" character (string-join modifiers ", ")))))

;; What a person can read on the screen, a line for each run of text: macOS reads a picture of it. With words after the picture the script clicks the run furthest to the right
;; that has them, with the mouse as a person has it.
(define reading #<<SWIFT
import AppKit
import Vision
let picture = NSImage(contentsOfFile: CommandLine.arguments[1])!.cgImage(forProposedRect: nil, context: nil, hints: nil)!
let request = VNRecognizeTextRequest()
request.usesLanguageCorrection = false
try VNImageRequestHandler(cgImage: picture, options: [:]).perform([request])
let runs = (request.results ?? []).map { (words: $0.topCandidates(1).first?.string ?? "", box: $0.boundingBox) }
if CommandLine.arguments.count < 3 {
  for run in runs { print(run.words) }
} else {
  let run = runs.filter { $0.words.contains(CommandLine.arguments[2]) }.max { $0.box.midX < $1.box.midX }!
  let screen = CGDisplayBounds(CGMainDisplayID())
  let place = CGPoint(x: run.box.midX * screen.width, y: (1 - run.box.midY) * screen.height)
  for kind in [CGEventType.mouseMoved, .leftMouseDown, .leftMouseUp] {
    CGEvent(mouseEventSource: nil, mouseType: kind, mouseCursorPosition: place, mouseButton: .left)!.post(tap: .cghidEventTap)
    usleep(100000)
  }
}
SWIFT
  )
(define (words-on-screen . clicked)
  (define folder (make-temporary-directory "words-~a"))
  (define-values (script picture) (values (build-path folder "read.swift") (build-path folder "screen.png")))
  (display-to-file reading script)
  (picture! picture)
  (begin0 (apply run! "swift" (path->string script) (path->string picture) clicked) (delete-directory/files folder)))

;; Saves until the file is so: what is in the file is what was in the window.
(define (saved-as what ok?) (until what (lambda () (press! "s" "command down") (sleep 0.5) (ok?))))

(define settings-file (build-path (app-dirs-config (app-paths "Rackmac")) "settings.rktd"))
;; Rackmac says itself when a start is over (launch.rkt): its mark goes two seconds after the window opened.
(define mark (build-path (app-dirs-data (app-paths "Rackmac")) "starting"))
(define (start! . arguments)
  (define began (current-inexact-monotonic-milliseconds))
  (apply run! "open" "-a" (path->string application) arguments)
  (until "the start to begin" (lambda () (file-exists? mark)) #:seconds 120)
  (until "the start to be over" (lambda () (not (file-exists? mark))) #:seconds 300)
  (say "the start was over after ~a s" (round (/ (- (current-inexact-monotonic-milliseconds) began) 1000))))
(define (quit!)
  (press! "q" "command down")
  (until "Rackmac to end" (lambda () (not (its-process))))
  (say "it has ended"))

(test-case "the disk image has the application, which is whole and needs nothing of the machine that made it"
  (define volume (make-temporary-directory "volume-~a"))
  (run! "hdiutil" "attach" "-nobrowse" "-readonly" "-mountpoint" (path->string volume) (path->string image))
  (delete-directory/files application #:must-exist? #f)
  (run! "ditto" (path->string (build-path volume "Rackmac.app")) (path->string application))
  (check-true (link-exists? (build-path volume "Applications")))
  (run! "hdiutil" "detach" (path->string volume))
  ;; without a whole seal macOS calls a downloaded copy damaged, and gives no way to open it
  (check-true (let-values ([(ok? said) (run "codesign" "--verify" "--deep" "--strict" "--verbose=2" (path->string application))]) (display said) ok?))
  (define binaries (filter (lambda (f) (or (equal? f program) (regexp-match? #rx"[.]dylib$|/Racket$" (path->string f)))) (for/list ([f (in-directory application)]) f)))
  (check-pred pair? binaries)
  ;; a library's own name comes first among what it needs, and says only where it was made
  (define (needs b) (remove* (string-split (run! "otool" "-DX" (path->string b)) "\n") (map (lambda (l) (cadr (regexp-match #px"^\\s*(.*?) \\(comp" l))) (string-split (run! "otool" "-LX" (path->string b)) "\n"))))
  (for* ([b (in-list binaries)] [library (in-list (needs b))])
    (check-regexp-match #rx"^(/System/|/usr/lib/|@)" library (path->string b))))

;; What each licence text must say, for all that is in the application and is not Rackmac's.
;; Two folders have them: the application's, which raco rally-bundle makes, and the one beside Rackmac's files, which is app here (THIRD-PARTY-NOTICES.md).
(test-case "the licences of all that is in it are in its two folders of them"
  (define its (build-path application "Contents" "Resources" "licenses"))
  (define beside (for/first ([f (in-directory application)] #:when (and (directory-exists? f) (regexp-match? #rx"/app/licenses$" (path->string f)))) f))
  (check-pred path? beside)
  (for ([(file words) (in-hash (hash "app/LICENSE" "MIT License" "app/THIRD-PARTY-NOTICES.md" "Chez Scheme" "README.txt" "Racket"
                                     "rally/LICENSE" "MIT License" "rally/Inter-OFL.txt" "Inter Project Authors" "rally/THIRD-PARTY-NOTICES.md" "Fluent UI System Icons"
                                     "racket/LICENSE.txt" "Mbed TLS" "racket/LICENSE-APACHE.txt" "Apache License" "racket/LICENSE-MIT.txt" "Permission is hereby granted"
                                     "racket/LICENSE-LGPL.txt" "LESSER" "app/parser-tools-lib/LICENSE.txt" "PLT Design" "app/at-exp-lib/LICENSE" "MIT"
                                     "racket/chez-scheme/NOTICE" "Cisco Systems" "racket/chez-scheme/LICENSE.lz4" "Yann Collet" "racket/chez-scheme/LICENSE.nanopass" "Dipanwita Sarkar"
                                     "racket/chez-scheme/LICENSE.decint" "Case Van" "racket/chez-scheme/LICENSE.unicode" "UNICODE LICENSE V3"
                                     "racket/chez-scheme/LICENSE.zlib" "Mark Adler" "racket/chez-scheme/NOTICES-IN-FILES.txt" "Olin Shivers" "skia/skia/LICENSE.spider-symbol" "Copyright (c) 2015, Google"
                                     "skia/README.txt" "unicode-bidi" "skia/skia/LICENSE.skia" "Google" "skia/skia/LICENSE.icu" "UNICODE LICENSE V3"
                                     "skia/skia/LICENSE.harfbuzz" "Google" "skia/skia/LICENSE.libpng" "Cosmin Truta"
                                     "skia/skia/LICENSE.libjpeg-turbo" "D. R. Commander" "skia/skia/NOTICE.libjpeg-turbo-ijg" "Thomas G. Lane"
                                     "skia/skia/LICENSE.wuffs" "Apache License" "skia/skia/LICENSE.zlib" "Mark Adler" "skia/skia/LICENSE.rust-skia" "rust-skia"
                                     "app/fonts/carlito/OFL.txt" "Carlito Project Authors"
                                     "app/fonts/caladea/OFL.txt" "Caladea Project Authors" "app/fonts/liberation/LICENSE" "Red Hat"
                                     "app/excise-pages/CoreJ2K-Third-party-notices.txt" "JJ2000" "app/excise-pages/CoreJ2K-License.txt" "Redistributions in binary form"
                                     "app/excise-pages/Excise-License.txt" "MIT License" "app/excise-pages/NET-runtime-Third-party-notices.txt" "Brotli" "app/excise-pages/index.json" "The Wuffs Authors"
                                     "app/excise-pages/Apache-PDFBox-JBIG2-decoder-License.txt" "NOTICE" "app/excise-pages/Liberation-fonts-License.txt" "SIL OPEN FONT LICENSE"))])
    (define at (if (string-prefix? file "app/") (build-path beside (substring file 4)) (build-path its file)))
    (check-true (and (file-exists? at) (string-contains? (file->string at) words)) file))
  ;; the library is the published one, and so are its texts: the same files with the same words
  (define (texts folder) (for/hash ([f (in-directory folder)] #:when (file-exists? f)) (values (path->string (find-relative-path folder f)) (file->bytes f))))
  (check-equal? (texts (build-path its "skia")) (texts (build-path (pkg-directory (format "rally-skia-aarch64-macosx-~a" (native-set set))) "licenses"))))

(define documents (make-temporary-directory "documents-~a"))
(test-case "the application starts from the system, and shows a document of each format"
  (start!)
  (look! "start")
  (for ([path (in-list (write-documents! documents))])
    (define name (path->string (file-name-from-path path)))
    (run! "open" "-a" (path->string application) (path->string path))
    (until (format "~a in the window" name) (lambda () (equal? (window-title) name)))
    (say "~a shows" name)
    (sleep 3)                                  ; for a person's eyes: what is computed in the background is drawn
    (look! (regexp-replace* #rx"[. ]" name "-"))))

(test-case "a note that says that it is slides shows them beside its text"
  (define path (build-path documents "Talk.md"))
  (display-to-file "---\nslides: true\n---\n\n# Garden Open Day\n\nCome and see\n\n# What to bring\n\n- A hat\n- Water\n" path)
  (run! "open" "-a" (path->string application) (path->string path))
  (until "the note in the window" (lambda () (equal? (window-title) "Talk.md")))
  (until "its first slide" (lambda () (regexp-match? #rx"Slide 1 of 2" (words-on-screen))))
  (look! "slides-of-a-note")
  (define (saved! what rx) (saved-as what (lambda () (regexp-match? rx (file->string path)))))
  ;; on the slide itself, which is to the right of the text
  (void (words-on-screen "Garden Open Day"))
  (sleep 1)
  (system-events "key code 124 using command down" "keystroke \" in June\"")
  (saved! "the title that was typed on the slide" #rx"\n# Garden Open Day in June\n\nCome and see\n")
  (look! "slide-typed-on")
  (choose! "Slide" "New Slide")
  (until "the new slide" (lambda () (regexp-match? #rx"Slide 2 of 3" (words-on-screen))))
  (saved! "the new slide in the note" #rx"Come and see\n+#[^\n]*\n.*# What to bring\n")
  (look! "slide-new"))

(test-case "a Word document that its author restricted to reading opens ready to edit, says so, and keeps the restriction"
  (define path (build-path documents "Restricted.docx"))
  (define asks (string-append "<w:settings " wml-namespaces "><w:documentProtection w:edit=\"readOnly\" w:enforcement=\"1\"/></w:settings>"))
  (call-with-output-file path
    (lambda (out) (write-bytes (docx-bytes "<w:p><w:r><w:t>We close at noon.</w:t></w:r></w:p>" #:parts (list (cons "word/settings.xml" asks))) out)))
  (run! "open" "-a" (path->string application) (path->string path))
  (until "the document in the window" (lambda () (equal? (window-title) "Restricted.docx")))
  (until "what is said of it" (lambda () (regexp-match? #rx"restricted it to reading only" (words-on-screen))))
  (system-events "set frontmost to true" "keystroke \"Now \"")
  (define (its) (open-docx (file->bytes path)))
  (saved-as "what was typed" (lambda () (equal? (word-text-string (docx->text (its))) "Now We close at noon.\n")))
  (check-equal? (protection-edit (docx-protection (its))) "readOnly")
  (look! "restricted"))

(test-case "a word of a Word document gets another font, and the file has it"
  (define path (build-path documents "Agreement.docx"))
  (run! "open" "-a" (path->string application) (path->string path))
  (until "the document in front" (lambda () (equal? (window-title) "Agreement.docx")))
  (sleep 1)
  (system-events "set frontmost to true" "key code 124 using {option down, shift down}")     ; the first word
  (sleep 1)
  (choose! "Format" "Font\u2026")
  (sleep 2)
  (system-events "keystroke \"Georgia\"" "delay 1" "keystroke return")
  (sleep 1)
  (press! "s" "command down")
  (until "the font in the file"
         (lambda ()
           (define text (docx->text (open-docx (file->bytes path))))
           (for/or ([said (in-list (word-text-settings text))])
             (and (eq? (third said) 'word-font) (equal? (fourth said) "Georgia") (equal? (substring (word-text-string text) (first said) (second said)) "Room")))))
  (look! "font"))

;; What the console and the rest do is in the tests below, with the package's files and no window. This is that a person gets there.
(test-case "the Racket Console opens from the menu, and gives what is typed"
  (choose! "Tools" "Racket Console\u2026")
  (until "the console" (lambda () (equal? (window-title) "Racket Console")))
  (sleep 5)
  (system-events "keystroke \"(string-append \\\"six \\\" (number->string (* 6 7)))\"" "key code 36")
  (dynamic-wind
   void
   (lambda () (until "the result" (lambda () (string-contains? (words-on-screen) "six 42"))) (look! "console"))
   ;; closed also after a failure, so that the next case has its own window in front
   (lambda ()
     (close-window! "Racket Console"))))

(test-case "a click on a theme in Settings gives it to the window, and Settings keeps it"
  (define (kept? id) (regexp-match? (format "[(]window[.]theme ~a[)]" id) (hash-ref (file->value settings-file) 'settings-text "")))
  (press! "," "command down")
  (until "Settings" (lambda () (equal? (window-title) "Settings")))
  (press! "f" "command down")
  (sleep 1)
  (system-events "keystroke \"berry\"")
  (until "the themes" (lambda () (string-contains? (words-on-screen) "Forest")))
  (void (words-on-screen "Forest"))
  (until "the theme to be kept" (lambda () (kept? "forest")))
  (sleep 1)
  (look! "theme")
  (void (words-on-screen "Rally"))
  (until "the usual theme again" (lambda () (not (kept? "forest"))))
  (close-window! "Settings"))

(test-case "it uses nothing of Racket or of Rackmac's source on this machine"
  (define open-files (string-split (run! "lsof" "-Fn" "-p" (its-process)) "\n"))
  (define ours (list (path->string (path-only image)) "/Applications/Racket" "/opt/homebrew/"))
  (check-equal? (filter (lambda (f) (ormap (lambda (o) (string-contains? f o)) ours)) open-files) '()))

(test-case "what is typed is saved, and the next start has the documents again"
  (define path (build-path documents "Typed.md"))
  (display-to-file "" path)
  (run! "open" "-a" (path->string application) (path->string path))
  (until "the empty note in the window" (lambda () (equal? (window-title) "Typed.md")))
  (sleep 1)
  (system-events "set frontmost to true" "keystroke \"The garden opens at nine.\"")
  (sleep 1)
  (look! "typed")
  (say "typed")
  (press! "s" "command down")
  (until "the file to have the text" (lambda () (equal? (file->string path) "The garden opens at nine.")))
  (quit!)
  (start!)
  (until "the note to be back" (lambda () (equal? (window-title) "Typed.md")))
  (look! "second-start")
  (quit!))

;; On another computer somebody else could put a file there. fs_usage says which paths the system was asked for, those that there are not too; of a long one it
;; says the end only.
(test-case "it looks for nothing where the computer that built it had it"
  (define asked (build-path documents "asked.txt"))
  (define-values (tracing _out in _errors)
    (call-with-output-file asked (lambda (out) (subprocess out #f 'stdout (find-executable-path "sudo") "-n" "fs_usage" "-w" "-f" "filesys"))))
  (close-output-port in)
  (sleep 3)
  (dynamic-wind
   void
   (lambda ()
     (start!)
     (for ([name (in-list '("Agreement.docx" "Leaflet.pdf"))])
       (run! "open" "-a" (path->string application) (path->string (build-path documents name)))
       (until name (lambda () (equal? (window-title) name)))
       (sleep 3))
     (quit!))
   (lambda () (run "sudo" "-n" "killall" "fs_usage") (sync/timeout 10 tracing)))
  (define its (filter (lambda (line) (regexp-match? #rx" Rackmac[.][0-9]+ *$" line)) (file->lines asked)))
  (define (with words) (filter (lambda (line) (string-contains? line words)) its))
  (define libraries (filter (lambda (line) (regexp-match? #rx"lib[^ /]*[.]dylib" line)) its))
  (say "~a lines of ~a are of Rackmac, ~a of them of libraries" (length its) (length (file->lines asked)) (length libraries))
  (check-pred pair? (filter (lambda (line) (regexp-match? #rx"Rackmac[.]app/.*librally_" line)) libraries))
  ;; its own, or the system's. A name alone is looked for in the folder it was started in, which the next one is about, and in two more that macOS adds
  (check-equal? (filter (lambda (line) (and (regexp-match? #rx" /[^ ]*lib[^ /]*[.]dylib" line) (not (regexp-match? #rx"Rackmac[.]app/|/usr/lib/|/System/| /usr/local/lib/[^/]*$| /[^/]*$" line)))) libraries) '())
  (check-equal? (append (with "rackmac-package") (with (path->string (simple-form-path repository)))) '()))

;; Started from a terminal, or by Claude Code in the folder of a project, it is in a folder where somebody else may have put a library with a name that is asked for. The one here
;; says that it was loaded. Racket alone, which goes by the current folder, shows that the library works.
(test-case "it loads no library from the folder it is started in"
  (define folder (make-temporary-directory "planted-~a"))
  (define loaded (build-path folder "loaded.txt"))
  (define source (build-path folder "planted.c"))
  (display-to-file (format "#include <stdio.h>\n__attribute__((constructor)) static void f(void) { FILE *o = fopen(~s, \"a\"); if (o) { fputs(\"loaded \", o); fclose(o); } }\n" (path->string loaded)) source)
  (make-directory* (build-path folder "@loader_path"))
  (for ([name (in-list '("libobj.dylib" "libobjc.dylib" "libicucore.dylib" "libcrypto.3.dylib" "@loader_path/libcrypto.3.dylib"))])
    (run! "cc" "-dynamiclib" "-o" (path->string (build-path folder name)) (path->string source)))
  (define (start-here! program . arguments) (parameterize ([current-directory folder]) (let-values ([(ok? said) (apply run program arguments)]) (say "~a ~a: ~a" program (if ok? "ended well" "failed") said))))
  (start-here! "racket" "-l" "racket/base" "-l" "ffi/unsafe/objc")
  (check-true (file-exists? loaded) "the library works")
  (delete-directory/files loaded #:must-exist? #f)
  (define script (build-path folder "script.rkt"))
  (display-lines-to-file '("#lang racket/base" "(require ffi/unsafe/objc racket/file)" "(printf \"~a letters\" (string-length (file->string \"planted.c\")))") script)
  (start-here! (path->string program) "--racket" "script.rkt")
  (start-here! (path->string program) "--mcp")       ; its input is at its end
  (define-values (process out in _errors) (parameterize ([current-directory folder]) (subprocess #f #f 'stdout program)))
  (close-output-port in)
  (define reader (thread (lambda () (copy-port out (current-output-port)))))
  (until "the window" (lambda () (let-values ([(ok? said) (run "osascript" "-e" "tell application \"System Events\" to tell process \"Rackmac\" to return name of window 1")]) ok?)) #:seconds 120)
  (sleep 3)
  (quit!)
  (sync/timeout 5 reader)
  (check-false (file-exists? loaded) "a library of that folder was loaded"))

;; The assistant and the connection for Claude Code (rackmac #969), in the application as a person has it. The model is a server of the test's on this machine, which speaks
;; as Ollama does: so the settings, the request, the panel, the marks and the queue are all the application's own.
(define (settings! . lines)
  (define all (file->value settings-file))
  (define text (hash-ref all 'settings-text "(rackmac-settings 1)"))
  (write-to-file (hash-set all 'settings-text (format "~a~a)\n" (regexp-replace #px"\\)\\s*$" text "") (string-append* (for/list ([l (in-list lines)]) (format "\n ~s" l)))))
                 settings-file #:exists 'truncate))
;; What the model answers: one call, for the document that the question names last, and words.
(define ((calls name input-for) sent)
  (define asked (string-append* (for/list ([m (in-list (hash-ref sent 'messages))] #:when (equal? (hash-ref m 'role) "user")) (hash-ref m 'content))))
  (define number (string->number (last (last (regexp-match* #px"You may read these documents: ([0-9]+) " asked #:match-select values)))))
  (events (hasheq 'choices (list (hasheq 'delta (hasheq 'tool_calls (list (hasheq 'index 0 'id "call" 'function (hasheq 'name name 'arguments (jsexpr->string (input-for number)))))) 'finish_reason (json-null))))
          (hasheq 'choices (list (hasheq 'delta (hasheq) 'finish_reason "tool_calls")))
          #"[DONE]"))
(define ((says words) _sent) (events (hasheq 'choices (list (hasheq 'delta (hasheq 'content words) 'finish_reason "stop"))) #"[DONE]"))
(define (replaces old new) (calls "change_document" (lambda (number) (hasheq 'document number 'changes (list (hasheq 'old_text old 'new_text new))))))

(define (in-documents name) (build-path documents name))
(define (note-words) (file->string (in-documents "Garden Open Day.md")))
(define (word-words) (word-text-string (docx->text (open-docx (file->bytes (in-documents "Agreement.docx"))))))
(define (sheet-words) (cell-text (first (read-sheets (open-workbook (file->bytes (in-documents "Budget.xlsx"))))) 5 2))

(define (ask! name question)
  (run! "open" "-a" (path->string application) (path->string (in-documents name)))
  (until (format "~a in front" name) (lambda () (equal? (window-title) name)))
  (sleep 1)
  (choose! "Assistant" "Show the Assistant")
  (sleep 3)
  (system-events (format "keystroke ~s" question) "delay 1" "keystroke return"))
(define (change-and-back! name question words before after picture)
  (check-regexp-match before (words) name)
  (ask! name question)
  (saved-as (format "the change in ~a" name) (lambda () (regexp-match? after (words))))
  (sleep 2)
  (look! (format "assistant-~a" picture))
  (choose! "Assistant" "Undo the Assistant\u2019s Changes")
  (saved-as (format "~a as it was" name) (lambda () (regexp-match? before (words))))
  (choose! "Assistant" "Redo the Assistant\u2019s Changes")
  (saved-as (format "the change in ~a again" name) (lambda () (regexp-match? after (words))))
  ;; the next document has a conversation of its own
  (choose! "Assistant" "New Conversation")
  (sleep 1))

;; What Claude Code starts, and what it says to it.
(define (ask-as-claude-code! proc)
  (define-values (process out in _errors) (subprocess #f #f (current-error-port) program "--mcp"))
  (define (rpc method params)
    (write-json (hasheq 'jsonrpc "2.0" 'id 1 'method method 'params params) in)
    (newline in)
    (flush-output in)
    (define line (sync/timeout 120 (read-line-evt out 'any)))
    (unless (string? line) (error 'ask-as-claude-code! "no answer to ~a" method))
    (hash-ref (string->jsexpr line) 'result))
  (rpc "initialize" (hasheq 'protocolVersion "2025-06-18" 'capabilities (hasheq) 'clientInfo (hasheq 'name "claude-code" 'version "2")))
  (dynamic-wind
   void
   (lambda ()
     (proc (lambda (name [arguments (hasheq)])
             (define r (rpc "tools/call" (hasheq 'name name 'arguments arguments)))
             (cons (hash-ref r 'isError) (hash-ref (first (hash-ref r 'content)) 'text)))))
   (lambda ()
     (close-output-port in)
     (unless (sync/timeout 30 process) (subprocess-kill process #t)))))

(with-server
 (list (replaces "at ten" "at nine") (says "It opens at nine now.")
       (replaces "four weeks" "six weeks") (says "The notice is six weeks now.")
       (calls "change_cells" (lambda (number) (hasheq 'document number 'sheet "Budget" 'cells (list (hasheq 'cell "C6" 'content "1200"))))) (says "May costs 1200 now."))
 (lambda (address _requests)
   (test-case "the assistant changes the open note, and Undo Changes and Redo Changes go back and forth"
     (settings! '(assistant.service openai) `(assistant.address ,address) '(assistant.model "a-stand-in"))
     (start!)
     (change-and-back! "Garden Open Day.md" "Open an hour earlier" note-words #rx"12 June[*][*] at ten" #rx"12 June[*][*] at nine" "note"))
   (test-case "the same in a Word document"
     (change-and-back! "Agreement.docx" "Make the notice six weeks" word-words #rx"with four weeks" #rx"with six weeks" "word"))
   (test-case "the same in a sheet"
     (change-and-back! "Budget.xlsx" "May costs 1200" sheet-words #rx"^1130$" #rx"^1200$" "sheet"))))

(test-case "Claude Code reads what is open once the person has turned the connection on and let it in, and not after it is off"
  (choose! "Tools" "Claude Code Connection\u2026")
  (answer! "Turn On")
  (answer! "Done")
  (ask-as-claude-code!
   (lambda (call)
     (define asked (make-channel))
     (define asking (thread (lambda () (channel-put asked (with-handlers ([exn:fail? values]) (call "list_documents"))))))
     (answer! "Read Only")
     (define listed (sync/timeout 60 asked))
     (check-true (and (pair? listed) (not (car listed))) (format "~s" listed))
     (check-regexp-match #rx"Budget[.]xlsx" (cdr listed))
     (sleep 1)
     (look! "claude-code")
     (choose! "Tools" "Claude Code Connection\u2026")
     (answer! "Turn Off")
     (sleep 1)
     (check-true (car (call "list_documents")))))
  (quit!))

;; Org is not in the application (#1023). A person gets its folder as a zip file, puts it among their parts and starts Rackmac again.
(test-case "Org from its zip file asks when Rackmac starts, and works once it is allowed"
  (define zip (build-path pictures "org-part.zip"))
  (run! "git" "-C" (path->string (simplify-path repository)) "archive" "--format=zip" "--prefix=org/" "-o" (path->string zip) "HEAD:extensions/org")
  (define parts (build-path (app-dirs-config (app-paths "Rackmac")) "parts"))
  (make-directory* parts)
  (run! "ditto" "-xk" (path->string zip) (path->string parts))
  (define plan (build-path documents "Plan.org"))
  (display-lines-to-file '("* TODO Call the clerk" "* Costs" "| Item | Hours |" "|------+-------|" "| Draft | 3 |" "| Review | 2 |" "| Total | |" "#+TBLFM: @>$2=vsum(@2..@-1)") plan)
  (start! (path->string plan))
  (until "the question about the part" (lambda () (string-contains? (words-on-screen) "Allow and Turn On")))
  (look! "org-asks")
  (define allowed (current-inexact-monotonic-milliseconds))
  (void (words-on-screen "Run it inside Rackmac"))      ; Org has kinds of its own and draws, which no part in a program of its own can
  (sleep 1)
  (void (words-on-screen "Allow and Turn On"))
  (define (menus) (system-events "return name of menu bar items of menu bar 1"))
  (define (reopened?)      ; what was open before the part was on stays plain text (#1007)
    (press! "w" "command down")
    (sleep 1)
    (press! "t" "command down" "shift down")
    (sleep 2)
    (string-contains? (menus) "Table"))
  (until "the part to be on, and nothing asked any more" (lambda () (equal? (window-title) "Plan.org")) #:seconds 120)
  (until "the file as Org" reopened? #:seconds 120)
  (say "Org is on after ~a s" (round (/ (- (current-inexact-monotonic-milliseconds) allowed) 1000)))
  (choose! "Table" "Calculate All Tables")
  (saved-as "the total" (lambda () (regexp-match? #px"Total\\s*[|]\\s*5\\s*[|]" (file->string plan))))
  (look! "org")
  (quit!)
  (start!)                 ; the next start asks nothing
  (until "Org again" (lambda () (and (equal? (window-title) "Plan.org") (string-contains? (menus) "Table"))))
  (quit!)
  (delete-directory/files (build-path parts "org")))

;; Find a Command, by the keyboard.
(define (find-command! words)
  (press! "p" "command down" "shift down")
  (sleep 1)
  (system-events (format "keystroke ~s" words))
  (sleep 1)
  (system-events "key code 36"))
(define (paste! words)
  (define-values (process _out in _errors) (subprocess (current-output-port) #f (current-error-port) (find-executable-path "pbcopy")))
  (write-string words in)
  (close-output-port in)
  (sync process)
  (press! "v" "command down"))
(define (words-in path) (with-handlers ([exn:fail:filesystem? (lambda (_) "")]) (file->string path)))

;; What a person writes in Rackmac needs no approval, and what of it reaches outside is asked about when it does (docs/TRUST.md, section 17).
(test-case "a command of the person's own is on at once, and asks before it reads a file that is elsewhere"
  (define elsewhere (build-path (make-temporary-directory "elsewhere-~a") "elsewhere.txt"))
  (display-to-file "from elsewhere" elsewhere)
  (define path (build-path documents "Fetched.md"))
  (display-to-file "" path)
  (start! (path->string path))
  (until "the note" (lambda () (equal? (window-title) "Fetched.md")))
  (choose! "Tools" "New Command\u2026")
  (sleep 1)
  (system-events "keystroke \"Fetch It\"")
  (sleep 0.5)
  (system-events "key code 36")
  (until "its program" (lambda () (equal? (window-title) "main.rkt")))
  (sleep 1)
  (press! "a" "command down")
  (paste! (format "#lang rackmac/part\n(define-command (fetch-it ctx) #:title \"Fetch It\" \"Fetches.\"\n  (insert-text! ctx (bytes->string/utf-8 (file-read (granted '(file ~s read))))))\n" (path->string elsewhere)))
  (sleep 1)
  (press! "r" "command down" "shift down")
  (until "its program to be saved" (lambda () (regexp-match? #rx"elsewhere[.]txt" (words-in (build-path (app-dirs-config (app-paths "Rackmac")) "parts" "fetch-it" "main.rkt")))))
  (sleep 5)
  (look! "own-command")
  (check-equal? (window-title) "main.rkt" "nothing is asked")
  (run! "open" "-a" (path->string application) (path->string path))
  (until "the note again" (lambda () (equal? (window-title) "Fetched.md")))
  (define (question?) (equal? (window-title) "Allow This?"))
  (find-command! "fetch it")
  (until "the question" question?)
  (sleep 1)
  (look! "permission")
  (system-events "key code 36")            ; on the button that refuses
  (until "the question to be gone" (lambda () (not (question?))))
  (sleep 1)
  (find-command! "fetch it")
  (until "the question once more" question?)
  (sleep 1)
  (void (words-on-screen "Allow"))         ; the one furthest to the right
  (until "the question to be gone" (lambda () (not (question?))))
  (saved-as "what it read, once" (lambda () (equal? (words-in path) "from elsewhere")))
  (find-command! "fetch it")
  (saved-as "it again, without a question" (lambda () (equal? (words-in path) "from elsewherefrom elsewhere"))))

;; Off until somebody chooses them. The menu bar is the system's, and has keys of its own for a row's later ones (#1084).
(test-case "Emacs's shortcuts, chosen in Settings"
  (define path (build-path documents "Keys.md"))
  (display-to-file "one" path)
  (define (choose-keys! now other id)
    (press! "," "command down")
    (until "Settings" (lambda () (equal? (window-title) "Settings")))
    (press! "f" "command down")
    (sleep 1)
    (press! "a" "command down")
    (system-events "keystroke \"shortcuts\"")
    (sleep 1)
    (void (words-on-screen now))
    (sleep 1)
    (void (words-on-screen other))
    (until "the shortcuts to be kept" (lambda () (equal? id (regexp-match? #rx"[(]keys[.]preset emacs[)]" (hash-ref (file->value settings-file) 'settings-text "")))))
    (sleep 1)
    (look! (if id "keys-emacs" "keys-usual"))
    (close-window! "Settings"))
  (define (ctrl . all) (for ([k (in-list all)]) (press! k "control down")))
  (choose-keys! "The system" "Emacs" #t)
  (run! "open" "-a" (path->string application) (path->string path))
  (until "the note" (lambda () (equal? (window-title) "Keys.md")))
  (sleep 1)
  (ctrl "e")
  (system-events "keystroke \" two\"")
  (sleep 0.5)
  (ctrl "x" "s")
  (until "the save by Ctrl+X Ctrl+S" (lambda () (equal? (words-in path) "one two")))
  (ctrl "a" "k")
  (ctrl "x" "s")
  (until "the line to be cut" (lambda () (equal? (words-in path) "")))
  (ctrl "y")
  (ctrl "x" "s")
  (until "it to be back" (lambda () (equal? (words-in path) "one two")))
  (ctrl "x" "w")
  (define (panel?) (equal? "true" (string-trim (system-events "return (exists sheet 1 of window 1) or (name of window 1 is \"Save\")"))))
  (until "Save As by Ctrl+X Ctrl+W" panel?)
  (sleep 1)
  (look! "keys-save-as")
  (system-events "key code 53")
  (until "the panel to close" (lambda () (not (panel?))))
  (check-equal? (words-in path) "one two")
  (choose-keys! "Emacs" "The system" #f)
  (quit!))

;; What is new in Rackmac and needs a module, a program or a file that the application has to bring (rackmac #684, #681, #683, #1060, #692, #956, #1036).
(define copied (build-path (make-temporary-directory "within-~a") "Rackmac.app"))
(test-case "a copy of it can have the tests"
  (run! "ditto" (path->string application) (path->string copied))
  (add-tests! (simplify-path repository) (for/first ([f (in-directory copied)] #:when (regexp-match? #rx"/app/rackmac-shell$" (path->string f))) (path-only f))))
(for ([name (in-list '("console" "code-run" "note-code" "code-names" "own-definitions" "note-types" "passages" "printing" "paper" "wordprocessor" "word-import" "word-export" "web-export" "pdf-real" "assistant" "assistant-word" "assistant-sheet" "claude-code"
                          "note-slides" "note-design" "open-slides" "format-limits" "late" "theme" "live-change" "permission-window" "emacs-keys" "everyday-formatting" "lists-and-headings" "margins" "page-feet" "xlsx-made" "svg" "typing-first"))])
  (test-case (format "~a-test with the files and the program of the package" name)
    (define test (for/first ([f (in-directory copied)] #:when (regexp-match? #rx"/real-window/within-package[.]rkt$" (path->string f))) f))
    (define-values (ok? said)
      (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
        (putenv "RACKMAC_TEST_WITHIN" (format "~a-test.rkt" name))
        (putenv "PATH" "/usr/bin:/bin:/usr/sbin:/sbin")      ; no Racket
        (run (path->string (build-path copied "Contents" "MacOS" "Rackmac")) "--racket" (path->string test) #:minutes 6)))
    (say "~a: ~a" name (if ok? (last (string-split said "\n")) said))
    (check-true ok? name)
    (check-false (regexp-match? #rx"^not tested" said) name)))

;; What macOS says to a person who opens a copy from the web. Nothing is required of it, since it is the system's: the picture and the words are for the
;; release notes.
(test-case "a copy that was downloaded"
  (run! "xattr" "-r" "-w" "com.apple.quarantine" (format "0083;~a;Safari;" (number->string (current-seconds) 16)) (path->string application))
  (for ([command (in-list `(("spctl" "--status") ("spctl" "--assess" "--type" "execute" "--verbose=4" ,(path->string application)) ("sw_vers")))])
    (define-values (_ok? said) (apply run command))
    (say "~a: ~a" (string-join command) said))
  (define opening (thread (lambda () (let-values ([(_ok? said) (run "open" "-a" (path->string application))]) (say "open: ~a" said)))))   ; it waits for the person's answer
  (sleep 15)
  (look! "downloaded")
  (kill-thread opening))
