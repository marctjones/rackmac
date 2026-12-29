#lang racket/base
;; The packaged application for macOS as a person has it, on GitHub's machines only (rackmac #939, #970): the disk image that tools/package/main.rkt made,
;; in the folder that RACKMAC_PACKAGE names, is opened and the application copied out of it, started by the system, given documents, typed in and
;; ended. Unlike scenes.rkt this looks from outside, since nothing of the test is in the program: the keys are the system's, and the window's
;; title, which is that of the document in front, is asked of the system.
(require "only-on-github.rkt" rackunit racket/file racket/list racket/path racket/port racket/string
         (only-in "../../../rally/rally/platform/paths.rkt" app-dirs-data app-paths) "documents.rkt" "screen.rkt" (only-in "within-package.rkt" add-tests!)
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

(define application (build-path "/Applications" "Rackmac.app"))
(define program (build-path application "Contents" "MacOS" "Rackmac"))
(define (its-process)
  (define-values (ok? said) (run "pgrep" "-f" (path->string program)))
  (and ok? (car (string-split said))))
(define (system-events . lines)
  (run! "osascript" "-e" (string-join `("tell application \"System Events\" to tell process \"Rackmac\"" ,@lines "end tell") "\n")))
(define (window-title) (string-trim (system-events "return name of window 1")))     ; the document that is in front
(define (press! character . modifiers)
  (void (system-events "set frontmost to true" (format "keystroke ~s using {~a}" character (string-join modifiers ", ")))))

;; What a person can read on the screen, a line for each run of text: macOS reads a picture of it.
(define reading #<<SWIFT
import AppKit
import Vision
let picture = NSImage(contentsOfFile: CommandLine.arguments[1])!.cgImage(forProposedRect: nil, context: nil, hints: nil)!
let request = VNRecognizeTextRequest()
request.usesLanguageCorrection = false
try VNImageRequestHandler(cgImage: picture, options: [:]).perform([request])
for found in request.results ?? [] { print(found.topCandidates(1).first?.string ?? "") }
SWIFT
  )
(define (words-on-screen)
  (define folder (make-temporary-directory "words-~a"))
  (define-values (script picture) (values (build-path folder "read.swift") (build-path folder "screen.png")))
  (display-to-file reading script)
  (picture! picture)
  (begin0 (run! "swift" (path->string script) (path->string picture)) (delete-directory/files folder)))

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

;; What the console and the rest do is in the tests below, with the package's files and no window. This is that a person gets there.
(test-case "the Racket Console opens from the menu, and gives what is typed"
  (system-events "set frontmost to true" "click menu item \"Racket Console\u2026\" of menu 1 of menu bar item \"Tools\" of menu bar 1")
  (until "the console" (lambda () (equal? (window-title) "Racket Console")))
  (sleep 5)
  (system-events "keystroke \"(string-append \\\"six \\\" (number->string (* 6 7)))\"" "key code 36")
  (dynamic-wind
   void
   (lambda () (until "the result" (lambda () (string-contains? (words-on-screen) "six 42"))) (look! "console"))
   ;; closed also after a failure, so that the next case has its own window in front
   (lambda ()
     (system-events "click (first button of window \"Racket Console\" whose subrole is \"AXCloseButton\")")
     (until "the console to close" (lambda () (not (equal? (window-title) "Racket Console")))))))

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

;; What is new in Rackmac and needs a module, a program or a file that the application has to bring (rackmac #684, #681, #683, #1060, #692, #956, #1036).
(define-runtime-path repository "../../..")
(define copied (build-path (make-temporary-directory "within-~a") "Rackmac.app"))
(test-case "a copy of it can have the tests"
  (run! "ditto" (path->string application) (path->string copied))
  (add-tests! (simplify-path repository) (for/first ([f (in-directory copied)] #:when (regexp-match? #rx"/app/rackmac-shell$" (path->string f))) (path-only f))))
(for ([name (in-list '("console" "code-run" "note-code" "code-names" "own-definitions" "note-types" "passages" "printing" "paper" "wordprocessor" "word-import" "word-export" "web-export" "pdf-real"))])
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
