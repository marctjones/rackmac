(part 1
 (id org)
 (needs (documents read) (documents change) (notes tasks) (view elements) (call (command select-range)) (call (command show-panel)) (call (command open-found-in-text)) (call (command choose-new-file))
        (call (command run-code-apart)) (call (command run-shell-code)) (call (command stop-code-block)) (call (command forget-allowed-code)) (call (command write-files))
        ;; for its own files only: the notes, documents and slides keep theirs
        (replace (key-binding "Mod+B")) (replace (key-binding "Mod+I")) (replace (key-binding "Mod+U")) (replace (key-binding "Mod+Shift+C"))
        (replace (key-binding "Mod+Alt+0")) (replace (key-binding "Mod+Alt+1")) (replace (key-binding "Mod+Alt+2")) (replace (key-binding "Mod+Alt+3"))
        (replace (key-binding "Mod+]")) (replace (key-binding "Mod+[")) (replace (key-binding "Mod+Enter")) (replace (key-binding "Mod+Shift+U"))))
