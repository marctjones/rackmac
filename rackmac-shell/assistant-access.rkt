#lang racket/base
;; What the assistant may do in a conversation (docs/ASSISTANT.md). Three levels, each with all of the one before. The level is asked when the model is told
;; which tools there are, and again when it calls one: what the model writes, or a document that it read, cannot raise it.
(require racket/contract/base racket/list)
(provide
 (contract-out
  [levels (listof symbol?)]
  [level? (-> any/c boolean?)]
  [level-allows? (-> level? level? boolean?)]          ; whether the first has all of the second
  [level-title (-> level? string?)]
  [level-words (-> level? string?)]))                  ; what it means, for the person

(define levels '(read content programming))
(define (level? v) (and (memq v levels) #t))
(define (level-allows? has needs) (>= (index-of levels has) (index-of levels needs)))
(define (level-title l) (case l [(read) "Reads Only"] [(content) "Content"] [else "Programming"]))
(define (level-words l)
  (case l
    [(read) "It reads the documents that you give it, and changes nothing."]
    [(content) "It reads the documents that you give it, and changes their text when you ask for it. It cannot reach how Rackmac works."]
    [else "It also sees how Rackmac works, and offers new parts, changed parts and settings, and commands to run. You are shown each one before it is put in."]))
