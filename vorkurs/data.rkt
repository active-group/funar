#lang deinprogramm/sdp/beginner
; Datendefinition
; Haustier ist eins der folgenden:
; - Hund       -ODER-
; - Katze      -ODER-
; - Schlange
; Fallunterscheidung
; hier: Aufzählung
(define pet
  (signature (enum "dog" "cat" "snake")))
   
; Haustier niedlich?
(: cute? (pet -> boolean))

(check-expect (cute? "dog")
              #t)
(check-expect (cute? "cat")
              #t)
(check-expect (cute? "snake")
              #f)

(define cute?
  (lambda (pet)
    ...))