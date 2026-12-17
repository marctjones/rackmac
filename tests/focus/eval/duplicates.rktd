;; Invented task lists for checking Focus's duplicate reconciliation (FOCUS-NOTES-DESIGN §7.2.1, §7.5).
;; Every name, company and matter here is made up. Never add real work content.
;;
;; Each case: (case NAME CONTEXT (ITEM ...) ((N ...) ...))
;;   CONTEXT  one line of background the person would know (who is who), or "".
;;   ITEMs    task lines as a person might capture them, numbered from 1 in order.
;;   groups   the items that are the same task; any item not listed stands alone.
;; Sameness rule: same action, same matter, same person or counterparty. Similar wording is not enough.
;; Read by tools/focus-eval.rkt.

((case "northwind-audit"
   "Sam is outside counsel at Northwind. Priya is on the person's team."
   ("follow up w Sam on DPA audit clause"
    "Northwind DPA - reply re audit"
    "review Acme NDA"
    "review Globex NDA"
    "ping Sam about Northwind audit language"
    "send Priya feedback on her memo"
    "Priya memo comments")
   ((1 2 5) (6 7)))

 (case "same-person-different-topics"
   "Dana is in procurement. Lee is the person's manager."
   ("ask Dana about the Contoso renewal date"
    "Dana - Contoso SOW signature status"
    "Contoso renewal: when does it auto-renew? (Dana)"
    "prep for 1:1 with Lee"
    "agenda for Lee 1:1 thursday"
    "tell Lee about the Contoso renewal")
   ((1 3) (4 5)))

 (case "same-topic-different-counterparty"
   "Fabrikam and Tailspin are two different vendors."
   ("redline Fabrikam MSA limitation of liability"
    "redline Tailspin MSA limitation of liability"
    "Fabrikam MSA - LoL cap redline"
    "check Tailspin insurance certificate"
    "Tailspin COI")
   ((1 3) (4 5)))

 (case "shorthand-and-typos"
   "Omar is a lawyer on the person's team. The board deck is for the March board meeting."
   ("omar perf review draft"
    "write Omar's performance review"
    "Omars review - start draft"
    "board deck legal slide"
    "legal update slide for March board deck"
    "review Omar's draft of the privacy notice")
   ((1 2 3) (4 5)))

 (case "different-actions-same-document"
   "The Wingtip license agreement is one document."
   ("read Wingtip license agreement"
    "send Wingtip license agreement to Priya for review"
    "Wingtip license - read it"
    "sign off on Wingtip license once Priya is done"
    "forward Wingtip license to Priya")
   ((1 3) (2 5)))

 (case "no-duplicates"
   ""
   ("renew bar membership"
    "CLE credits for this year"
    "update conflicts database for Litware"
    "approve Priya's PTO"
    "draft holding statement for Litware incident")
   ()))
