#lang racket/base
;; Runs a block of code from a note (rackmac #770). The code may be a stranger's, so it never runs in Rackmac: it is a program of its own that the system holds
;; (Rally's launch-sandboxed-worker). It has the language's own files and the file with its text, and nothing else: no files of the person's, no writing, no network, no other
;; program, no input. R alone may write, in a folder that goes away with it, since it does not start without. Where the system cannot hold it, it does not run. Which program runs it is decided here, and nothing in the note has a say in that.
;; Whoever calls this has asked the person first (code-approvals.rkt).
(require racket/contract/base racket/file racket/list racket/path racket/port racket/string (only-in compiler/find-exe find-exe)
         (only-in "../rally/rally/platform/processes.rkt" launch-sandboxed-worker sandbox-problem worker-kill! worker-memory-limited? worker-stderr worker-stdin worker-stdout worker-subprocess)
         (only-in "../rackmac-kernel/time.rkt" awake-alarm-evt) "application.rkt" "embedded-text.rkt" (only-in "program.rkt" packaged-racket))
(provide
 (contract-out
  [code-languages (listof string?)]                 ; as a block is called
  [language-name (-> (apply or/c code-languages) string?)]
  ;; Starts the text, and returns at once with what stops it. on-end: called on another thread, once, with what it printed and with why it ended early, or #f.
  ;; on-output: called on that thread too while the text runs, some times a second as long as it prints, with all that it printed so far.
  ;; private: folders that it must not see, beside the home folder and Rackmac's own. When the language cannot be given without one of them, nothing runs.
  [run-code (->* ((apply or/c code-languages) string? #:on-end (-> string? (or/c #f string?) any)) (#:private (listof path?) #:on-output (-> string? any)) (-> any))]
  [gives-away (-> (listof path?) (listof path?) (or/c #f path?))]     ; the first given folder that is or holds a private one, or #f
  [code-runner (-> procedure?)]                      ; run-code, or the stand-in of a test
  [run-code-with! (-> procedure? void?)]
  ;; A Racket for what is typed, held as run-code's is: what goes to it, what comes from it as console-worker.rkt says, and what ends it. Or why there is none.
  [struct typed-racket ([in output-port?] [out input-port?] [end! (-> any)]) #:omit-constructor]
  [start-typed-racket (-> (listof path?) (or/c string? typed-racket?))]
  ;; without what a text could hide or steer with, and not longer than this, which without the numbers is what a note bears
  [clean-output (->* (string?) (#:lines exact-positive-integer? #:characters exact-positive-integer?) string?)]
  [as-module (-> string? string?)]
  [line-in-output (-> string? (or/c #f exact-positive-integer?))]     ; that the last error in what a text printed is at, or #f when it names none
  ;; The program that runs a file of this language with the person's own rights, and its arguments before the file; or #f twice when it is not on this computer.
  [program-in-terminal (-> (apply or/c code-languages) (values (or/c #f path?) (or/c #f (listof string?))))]))

(define names (hash "racket" "Racket" "python" "Python" "javascript" "JavaScript" "ruby" "Ruby" "perl" "Perl" "r" "R"))
(define code-languages (sort (hash-keys names) string<?))
(define (language-name l) (hash-ref names l))
(define most-seconds 60)
(define most-megabytes 1024)
(define most-bytes 200000)     ; that are read of what it prints; more ends it

;; ---- the programs -----------------------------------------------------------------------------------

(define (followed path)
  (let loop ([p (simplify-path (path->complete-path path))] [n 0])
    (if (and (link-exists? p) (< n 40)) (loop (simplify-path (path->complete-path (resolve-path p) (path-only p))) (add1 n)) p)))
(define (up path n) (if (zero? n) path (up (simplify-path (build-path path 'up)) (sub1 n))))
(define (there paths) (for/list ([p (in-list paths)] #:when (and p (or (file-exists? p) (directory-exists? p)))) (if (string? p) (string->path p) p)))
(define (first-program names [language #f])
  (for/or ([n (in-list names)])
    (define p (if (string? n) (find-executable-path n) n))
    (define its (and p (file-exists? p) (followed p)))
    (cond [(not its) #f]
          ;; What rbenv, pyenv and the like put on the path is a script that starts the language, which it could not do here; and a Ruby may have its libraries elsewhere. So it is asked where it is.
          [(or (script? its) (equal? language "ruby")) (and language (where-it-is its language))]
          [else its])))
(define (script? path) (with-handlers ([exn:fail:filesystem? (lambda (_) #t)]) (equal? #"#!" (call-with-input-file path (lambda (in) (peek-bytes 2 0 in))))))
(define (where-it-is program language)
  (define question
    (case language
      [("ruby") '("-e" "print RbConfig.ruby")] [("javascript") '("-p" "process.execPath")] [("perl") '("-e" "print $^X")] [else '("-c" "import sys; print(sys.executable)")]))
  (define its (said-by program question))
  (and its (not (string=? its "")) (absolute-path? its) (file-exists? its) (let ([p (followed (string->path its))]) (and (not (script? p)) p))))
(define (said-by program arguments)    ; or #f after five seconds
  (define-values (sp out in errors) (apply subprocess #f #f #f program arguments))
  (close-output-port in)
  (close-input-port errors)
  (define reading (let ([said (make-channel)]) (thread (lambda () (channel-put said (port->string out)))) said))
  (define said (sync/timeout 5 reading))
  (subprocess-kill sp #t)
  (close-input-port out)
  (and said (string-trim said)))
;; Where a Ruby has the packages that belong to it: Homebrew's are outside its own folder. Those in the person's home folder are left out, and Ruby is told to look only here (GEM_PATH),
;; since it stops when it may not read a folder that it looks in.
(define gems (make-hash))              ; program -> folders, asked once
(define (gems-of exe)
  (hash-ref! gems exe (lambda () (filter directory-exists? (map string->path (filter absolute-path? (string-split (or (said-by exe '("-e" "puts Gem.default_path - [Gem.user_dir]")) "") #px"[\r\n]+")))))))
;; What a program below this folder reads: all of it, but for the system's own, of which it is given the parts that are the language's.
(define (files-of folder name)
  (if (member (path->string (path->directory-path folder)) '("/usr/" "/usr/local/"))
      (append (there (list (build-path "/etc" name)))
              (for*/list ([place (in-list '("lib" "share"))] [in (in-value (build-path folder place))] #:when (directory-exists? in)
                          [p (in-list (directory-list in #:build? #t))] #:when (string-prefix? (path->string (file-name-from-path p)) name)) p))
      (list folder)))

;; -> the program, its arguments before the file, and what it reads; or #f three times when the language is not on this computer.
;; A packaged Rackmac is a Racket itself (tools/package/start.rkt), so nobody has to install one.
(define (program-for language)
  (cond
    [(and (string=? language "racket") (packaged-racket))
     => (lambda (own)
          (define exe (followed (car own)))
          (values exe (cdr own) (list (up (path-only exe) (case (system-type) [(windows) 0] [(macosx) 2] [else 1])))))]
    [(string=? language "racket")
     (define exe (first-program (list (find-exe) "racket" (string->path "/opt/homebrew/bin/racket") (string->path "/usr/local/bin/racket"))))
     (define folder (and exe (if (eq? (system-type) 'windows) (path-only exe) (up (path-only exe) 1))))
     (if exe (values exe '() (files-of folder "racket")) (values #f #f #f))]
    [(string=? language "r") (program-for-r)]
    [(not (string=? language "python"))
     (define windows? (eq? (system-type) 'windows))
     (define-values (name before own)
       (case language
         [("javascript") (values "node" '("--preserve-symlinks" "--preserve-symlinks-main" "--max-old-space-size=1024") '())]
         [("ruby") (values "ruby" '("-EUTF-8") '("/Library/Ruby"))]
         [else (values "perl" '() '("/Library/Perl"))]))
     ;; macOS's own perl only starts the one of a version
     (define of-version (if (and (eq? (system-type) 'macosx) (string=? name "perl")) (filter (lambda (p) (regexp-match? #px"/perl5[.][0-9]+$" (path->string p))) (directory-list "/usr/bin" #:build? #t)) '()))
     (define exe
       (first-program
        (cond [(and windows? (string=? name "perl"))      ; the one that comes with Git needs what the sandbox does not give
               (define on-path (find-executable-path "perl.exe"))
               (cons (string->path "C:\\Strawberry\\perl\\bin\\perl.exe") (if (and on-path (not (regexp-match? #rx"(?i:usr.bin.perl)" (path->string on-path)))) (list on-path) '()))]
              [windows? (list (string-append name ".exe"))]
              [(eq? (system-type) 'macosx) (append (for/list ([f (in-list '("/opt/homebrew/bin" "/usr/local/bin"))]) (build-path f name)) of-version (list name))]
              [else (list name)])
        language))
     (define folder (and exe (if (and windows? (not (regexp-match? #rx"(?i:bin).$" (path->string (path-only exe))))) (path-only exe) (up (path-only exe) 1))))
     (if exe (values exe before (append (files-of folder name) (there own) (if (string=? language "ruby") (gems-of exe) '()) (homebrew-of exe))) (values #f #f #f))]
    [else
     (define windows? (eq? (system-type) 'windows))
     (define found
       (first-program (if windows? '("python.exe") (append (map string->path '("/opt/homebrew/bin/python3" "/usr/local/bin/python3" "/Library/Frameworks/Python.framework/Versions/Current/bin/python3")) '("python3"))) language))
     ;; macOS's own python3 only starts another program, and so does the one in WindowsApps
     (define exe (and found (not (and (eq? (system-type) 'macosx) (string=? (path->string found) "/usr/bin/python3"))) (not (regexp-match? #rx"WindowsApps" (path->string found))) found))
     (define folder (and exe (if windows? (path-only exe) (up (path-only exe) 1))))
     ;; the python3 of a framework starts the one that is in an application inside it, which the system does not let it do here
     (define inner (and exe (build-path folder "Resources" "Python.app" "Contents" "MacOS" "Python")))
     (if exe
         (values (if (file-exists? inner) inner exe) '("-I" "-B" "-u") (append (files-of folder "python") (homebrew-of exe)))
         (values #f #f #f))]))

;; What Homebrew installs shares its libraries.
(define (homebrew-of exe) (if (regexp-match? #rx"^/opt/homebrew/" (path->string exe)) (there '("/opt/homebrew/opt" "/opt/homebrew/Cellar")) '()))

;; What is on the path is a script there too, which tells R where its folder is and starts the program in it. Here that is done below, in start-apart.
(define (program-for-r)
  (define homes
    (case (system-type)
      [(windows) (define all (build-path (or (getenv "ProgramFiles") "C:\\Program Files") "R"))
                 (if (directory-exists? all) (sort (directory-list all #:build? #t) string>? #:key path->string) '())]
      [(macosx) (map string->path '("/opt/homebrew/lib/R" "/usr/local/lib/R" "/Library/Frameworks/R.framework/Resources"))]
      [else (map string->path '("/usr/local/lib/R" "/usr/lib/R" "/usr/lib64/R"))]))
  (define (program home) (if (eq? (system-type) 'windows) (build-path home "bin" "x64" "Rterm.exe") (build-path home "bin" "exec" "R")))
  (define home (findf (lambda (h) (file-exists? (program h))) homes))
  (cond [home (define real (followed home))
              (values (followed (program home)) '("--no-save" "--no-restore" "--no-environ" "--no-init-file" "--no-echo")
                      (append (list real) (there '("/etc/R" "/usr/share/R")) (homebrew-of real)))]
        [else (values #f #f #f)]))

;; In a terminal the system's own python3 of macOS will do as well.
(define (program-in-terminal language)
  (define-values (exe _arguments _read) (program-for language))
  (cond [(string=? language "racket") (cond [(packaged-racket) => (lambda (own) (values exe (cdr own)))] [exe (values exe (if (eq? (system-type) 'windows) '("-t") '()))] [else (values #f #f)])]
        [(not (string=? language "python")) (values exe (and exe '()))]
        [else (define its (or exe (and (not (eq? (system-type) 'windows)) (first-program '("python3"))) language))
              (values its (and its '()))]))

;; ---- running ----------------------------------------------------------------------------------------

(define (gives-away given private)
  (define (parts p) (map (lambda (e) (if (path? e) (string-foldcase (path->string e)) e)) (explode-path (simplify-path (path->directory-path (path->complete-path p))))))
  (define all (map parts (append private (map followed private))))
  (findf (lambda (g) (for*/or ([mine (in-list (list (parts g) (parts (followed g))))] [p (in-list all)]) (and (<= (length mine) (length p)) (equal? mine (take p (length mine)))))) given))

(define (run-code language text #:private [private '()] #:on-output [on-output void] #:on-end on-end)
  (define stopped (make-semaphore 0))
  (void (thread (lambda ()
                  (define-values (printed why)
                    (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a block of code did not run: ~a" (exn-message e)) (values "" "The code could not be started."))])
                      (run! language text (list* (find-system-path 'home-dir) (data-folder) private) stopped on-output)))
                  (on-end printed why))))
  (lambda () (semaphore-post stopped)))
(define runner run-code)      ; no parameter: the window's callbacks would not see a test's
(define (code-runner) runner)
(define (run-code-with! proc) (set! runner proc))

;; That of JavaScript has node look for no settings in the folders around it.
(define endings (hash "racket" "rkt" "python" "py" "javascript" "cjs" "ruby" "rb" "perl" "pl" "r" "R"))
(define (run! language text private stopped on-output)
  (define racket? (string=? language "racket"))
  (define block (string-append "block." (hash-ref endings language)))
  (define began
    (start-apart language
                 (cons (cons block (if racket? (as-module text) text)) (if racket? (list (cons "start.rkt" (starter block)) (cons "line-marks.rkt" line-marks)) (if (string=? language "r") (list (cons "start.R" r-start)) '())))
                 (lambda (path) (cond [(string=? language "r") (list (string-append "--file=" (path block)))] [(not racket?) (list (path block))] [(packaged-racket) (list (path "start.rkt") (path block))] [else (list "-t" (path "start.rkt") "-u" (path block))]))
                 private))
  (if (string? began)
      (values "" began)
      (dynamic-wind void (lambda () (wait-for (apart-worker began) stopped (apart-folder began) on-output)) (lambda () (end-apart! began)))))

;; A program of the language that the system holds, in a folder of its own with these files. worker: Rally's.
(struct apart (worker folder))
(define (end-apart! a)
  (worker-kill! (apart-worker a))
  (delete-directory/files (apart-folder a) #:must-exist? #f))
;; files: pairs of a name and a text. arguments: a procedure that gets one from the name of a file to its path. Gives an apart, or in words why nothing was started.
(define (start-apart language files arguments private)
  (define problem (sandbox-problem))
  (define-values (exe before read) (if problem (values #f #f #f) (program-for language)))
  (cond
    [problem (string-append "Code cannot be run safely on this computer, so it was not run. " problem)]
    ;; seen with Ruby 3.3: even `ruby -v` breaks off there with an access violation
    [(and (string=? language "ruby") (eq? (system-type) 'windows)) "Ruby cannot be run safely on Windows, since it does not start in the sandbox there. It was not run."]
    [(not exe) (format "~a was not found on this computer." (language-name language))]
    [(gives-away read private)
     => (lambda (folder) (format "The code was not run. To run it, ~a would have to see the folder ~a, which has files of yours." (language-name language) folder))]
    [else
     (define folder (make-temporary-directory "rackmac-code-~a"))
     (define (in-folder name) (build-path folder name))
     (with-handlers ([void (lambda (e) (delete-directory/files folder #:must-exist? #f) (raise e))])
       (for ([f (in-list files)]) (call-with-output-file (in-folder (car f)) #:permissions #o600 (lambda (out) (write-string (cdr f) out))))
       ;; it ends with Rackmac, too
       (define its-home (and (string=? language "r") (up (path-only exe) 2)))
       (define scratch (and its-home (in-folder "scratch")))
       (when scratch (make-directory scratch))
       (apart (parameterize ([current-subprocess-custodian-mode 'kill])
                (launch-sandboxed-worker exe (append before (arguments (lambda (name) (path->string (in-folder name)))))
                                         #:read (append read (map (lambda (f) (in-folder (car f))) files)) 
                                         #:write (if scratch (list scratch) '())
                                         #:environment (cond [scratch (r-environment its-home scratch (in-folder "start.R"))]
                                                             ;; node does not start when it may not read the system's settings of OpenSSL
                                                             [(and (string=? language "javascript") (not (eq? (system-type) 'windows))) '(("OPENSSL_CONF" . "/dev/null"))]
                                                             [(string=? language "ruby") (list (cons "GEM_PATH" (string-join (map path->string (gems-of exe)) ":")))]
                                                             [else '()])
                                         #:memory-limit most-megabytes))
              folder))]))

;; R looks for a program as it loads its package utils, and to look it starts another one, which it may not here. So it finds none. It reads this before its packages.
(define r-start
  "local({\n  its <- baseenv()\n  unlockBinding(\"Sys.which\", its)\n  assign(\"Sys.which\", function(names) structure(rep(\"\", length(names)), names = names), its)\n  lockBinding(\"Sys.which\", its)\n})\n")
;; What R's own script would have told it
(define (r-environment home scratch start)
  (append (for/list ([name (in-list '("TMPDIR" "TMP" "TEMP"))]) (cons name (path->string scratch)))
          (list (cons "R_PROFILE" (path->string start)) (cons "R_HOME" (path->string home)) (cons "LD_LIBRARY_PATH" (path->string (build-path home "lib"))))))

;; A Racket that waits for what is typed (console-worker.rkt), and the ports that lead to it and from it. Or in words why there is none.
(define (start-typed-racket private)
  (define began
    (start-apart "racket" (list (cons "console-worker.rkt" (embedded-text "console-worker.rkt")))
                 (lambda (path) (list (path "console-worker.rkt"))) (list* (find-system-path 'home-dir) (data-folder) private)))
  (cond [(string? began) began]
        [else (define w (apart-worker began))
              (typed-racket (worker-stdin w) (worker-stdout w) (lambda () (end-apart! began)))]))
(struct typed-racket (in out end!))

;; On the first line, so that a message names the lines as they are in the note. Comments may stand before a text's own #lang.
(define (as-module text) (if (regexp-match? #px"^(?:\\s|;[^\n]*(?:\n|$)|#[|].*?[|]#)*(?:#lang\\s|#!|\\(module\\s)" text) text (string-append "#lang racket " text)))

;; What has the lines remembered.
(define line-marks (embedded-text "../rackmac-kernel/private/line-marks.rkt"))

;; What runs before a Racket file. Racket keeps back what is printed to a pipe until it has some thousands of characters, and here each comes at once, as
;; Python's -u has it. What the file's own language sets for printing is set here, since Racket does that only for the first file that it is given.
;; An error names the lines of the file that ran, as Python's do, and not the functions of Racket's own that Racket names.
(define (starter block)
  (format "~s\n"
          `(module start racket/base
             (require "line-marks.rkt" (for-syntax racket/base))
             (define-syntax (folder stx) (datum->syntax stx (path->bytes (current-load-relative-directory))))
             (file-stream-buffer-mode (current-output-port) 'none)
             (define its-file (build-path (bytes->path (folder)) ,block))
             (define its-language (list 'submod its-file 'configure-runtime))
             (define plain-compile (current-compile))
             (current-compile
              (lambda (form for-disk?)
                (plain-compile (if (and (syntax? form) (equal? (syntax-source form) its-file)) (mark-lines (expand form) (lambda (source) (and (equal? source its-file) ""))) form) for-disk?)))
             (define show-error (error-display-handler))
             (error-display-handler
              (lambda (words e)
                (define lines
                  (let once ([all (map cdr (lines-reached e))] [last #f])
                    (cond [(null? all) '()] [(eqv? (car all) last) (once (cdr all) last)] [else (cons (car all) (once (cdr all) (car all)))])))
                (parameterize ([error-print-context-length 0]) (show-error words e))
                (for ([n lines] [i 10]) (eprintf "  ~a line ~a\n" (if (eqv? i 0) "at" "from") n))))
             ;; what is wrong with the file is told when it runs
             (with-handlers ([void void]) (when (module-declared? its-language #t) (dynamic-require its-language #f))))))

(define pause 0.1)      ; seconds from one call of on-output to the next, at least
(define (wait-for w stopped folder on-output)
  (close-output-port (worker-stdin w))
  (define-values (too-much news kept) (values (make-semaphore 0) (make-semaphore 0) (open-output-bytes)))
  (define reading (thread (lambda () (keep-printed (worker-stdout w) (worker-stderr w) kept news) (when (> (file-position kept) most-bytes) (semaphore-post too-much)))))
  ;; Its folder is not named. Racket writes it without the disk at the front too, the slash or C:\, since the program starts in the disk's outermost folder.
  (define folders (let ([all (map path->directory-path (list (followed folder) folder))])
                    (map path->string (append all (map (lambda (f) (path->directory-path (apply build-path (rest (explode-path f))))) all)))))
  (define (words)
    (for/fold ([s (bytes->string/utf-8 (get-output-bytes kept #f 0 (min most-bytes (file-position kept))) #\?)]) ([f (in-list folders)]) (string-replace s f "")))
  (define end
    (choice-evt (wrap-evt (worker-subprocess w) (lambda (_) '(#f)))
                (wrap-evt stopped (lambda (_) '("Stopped.")))
                (wrap-evt too-much (lambda (_) '("Stopped, since it printed too much.")))
                (wrap-evt (awake-alarm-evt (* 1000 most-seconds)) (lambda (_) (list (format "Stopped after ~a seconds." most-seconds))))))
  (define why
    (let watch ()
      (define ended (sync end (wrap-evt news (lambda (_) #f))))
      (cond [ended (car ended)]
            [else
             (let all () (when (semaphore-try-wait? news) (all)))
             (on-output (words))
             (define ended (sync/timeout pause end))
             (if ended (car ended) (watch))])))
  (worker-kill! w)
  (void (sync/timeout 2 reading))
  (define status (if why 0 (subprocess-status (worker-subprocess w))))
  (define printed (words))
  (values printed (or why
                      (and (eq? #t (worker-memory-limited? w)) "Stopped, since it used too much memory.")
                      ;; a language says itself what went wrong, unless it did not even start
                      (and (exact-integer? status) (not (zero? status)) (string=? printed "") (format "It ended with the code ~a and printed nothing." status)))))

;; Writes to `kept` what comes from the two ports, in the order that it comes, until both have ended or it is more than is read. What was printed goes before
;; what was printed as errors when both are there, and each begins on a line of its own. news: a semaphore to post for each piece.
(define (keep-printed out errors kept news)
  (define buffer (make-bytes 4096))
  (let loop ([ports (list out errors)] [last-port out] [at-start? #t])
    (define p (findf (lambda (p) (sync/timeout 0 p)) ports))
    (cond
      [(or (null? ports) (> (file-position kept) most-bytes)) (void)]
      [(not p) (apply sync ports) (loop ports last-port at-start?)]
      [else
       (define n (read-bytes-avail!* buffer p))
       (cond [(eof-object? n) (loop (remq p ports) last-port at-start?)]
             [(zero? n) (loop ports last-port at-start?)]
             [else
              (unless (or at-start? (eq? p last-port)) (newline kept))
              (write-bytes buffer kept 0 n)
              (semaphore-post news)
              (loop ports p (eqv? (bytes-ref buffer (sub1 n)) 10))])])))

;; As Racket's reader and compiler, the starter above, and Python say it. Python names the innermost last, the starter first.
(define (line-in-output s)
  (define found (regexp-match* #px"(?m:^(?:block\\.rkt:(\\d+):|  at line (\\d+)$|  File \"block\\.py\", line (\\d+)))" s #:match-select cdr))
  (and (pair? found) (string->number (ormap values (last found)))))

;; ---- what it printed --------------------------------------------------------------------------------

(define note-lines 200)
(define note-characters 20000)
(define (clean-output s #:lines [most-lines note-lines] #:characters [most-characters note-characters])
  (define plain
    (regexp-replaces s '([#px"\e\\[[0-9;?]*[A-Za-z]" ""] [#rx"\r\n?" "\n"] [#px"(?![\n\t])\\p{Cc}" ""] [#px"\\p{Cf}|[\u2028\u2029]" ""] [#px"\\s+$" ""])))
  (define short (if (> (string-length plain) most-characters) (substring plain 0 most-characters) plain))
  (define lines (string-split short "\n" #:trim? #f))
  (define fewer (if (> (length lines) most-lines) (take lines most-lines) lines))
  (define cut? (or (< (string-length short) (string-length plain)) (< (length fewer) (length lines))))
  (string-append (string-join fewer "\n") (if cut? "\n\u2026 (the rest was left out)" "")))
