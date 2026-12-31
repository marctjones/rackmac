#lang rally
(state items (list "a"))
(window "W" (column (each ([i items]) #:key values (text i))))
