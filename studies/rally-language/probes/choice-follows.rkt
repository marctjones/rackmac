#lang rally
(state items (list "a" "b"))
(state c "a")
(window "W" (column (choice (map string-upcase items) #:name "C" #:selected c)))
