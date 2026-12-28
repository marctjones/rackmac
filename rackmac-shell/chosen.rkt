#lang racket/base
;; What rackmac/shell (entries.rkt) offers a part whose view shows a document in its own way: a value for what is chosen there, and a word to the person.
;; A part cannot write gen:presentable, so what is chosen is a value of the shell's round the part's own.
(require racket/contract/base
         (only-in "../rackmac-kernel/command.rkt" context-subject) (only-in "../rackmac-kernel/owner.rkt" current-owner) "../rackmac-kernel/presentation.rkt"
         (only-in "../rackmac-kernel/presented.rkt" presented-value presented? subject-selection) (only-in "../rackmac-kernel/window.rkt" parts-own))
(provide
 (contract-out
  [rename chosen? chosen-value? (-> any/c boolean?)]
  [rename make-chosen chosen-value (-> words/c words/c any/c chosen?)]
  [rename chosen-data* chosen-value-data (-> any/c (-> any/c any/c) any/c)]
  [rename chosen-in chosen-value-in (-> any/c (-> any/c any/c) any/c)]
  [tell-person! (->* (string?) (#:level (or/c 'info 'warning)) void?)])
 on-tell-person!)

(define words/c (or/c string? (-> string?)))

;; For document-pane-chosen!. title, text: words, or what gives them when somebody asks, such as Copy, which runs as the part. data: what the part knows the
;; choice by. It goes back to that part alone, so it may be anything. Opaque, so that nobody takes it apart on its way, however large it is.
(struct chosen (title text data owner)
  #:methods gen:presentable
  [(define (present-title c) (said (chosen-title c)))
   (define (present-text c) (said (chosen-text c)))])
(define (said words) (if (string? words) words (words)))
(define (make-chosen title text data)
  (define (kept words) (if (string? words) (string->immutable-string words) (parts-own words)))
  (chosen (kept title) (kept text) data (current-owner)))

;; The data of a chosen value that this part made and that `its?` takes, or #f: for a command that has it as an argument.
(define (chosen-data* v its?)
  (define c (if (presented? v) (presented-value v) v))
  (and (chosen? c) (eq? (chosen-owner c) (current-owner)) (its? (chosen-data c)) (chosen-data c)))
;; That of the first such thing among those that are chosen where a command was run.
(define (chosen-in ctx its?)
  (for/or ([p (in-list (subject-selection (context-subject ctx)))]) (chosen-data* p its?)))

;; A sentence in the line of messages, after that of the command that is at work. workspace.rkt shows it, which this cannot require.
(define teller (box void))
(define (on-tell-person! proc) (set-box! teller proc))
(define (tell-person! words #:level [level 'warning]) (void ((unbox teller) (string->immutable-string words) level)))
