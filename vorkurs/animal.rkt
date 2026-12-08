#lang deinprogramm/sdp/beginner
; Tier (auf dem texanischen Highway) ist eins der folgenden:
; - Gürteltier -ODER-
; - Papagei
; Fallunterscheidung, gemischten Daten, Summe
(define animal
  (signature (mixed dillo parrot)))


; Gürteltier hat folgende Eigenschaften:
; - lebendig?  -UND-
; - Gewicht
(define-record dillo
  make-dillo
  dillo? ; Prädikat
  (dillo-alive? boolean)
  (dillo-weight number))

(: make-dillo (boolean number -> dillo))
(: dillo? (any -> boolean))

; lebendiges Gürteltier, 10kg
(define dillo1 (make-dillo #t 10))
; totes Gürteltier, 8kg
(define dillo2 (make-dillo #f 8))

; Gürteltier überfahren
(: run-over-dillo (dillo -> dillo))

(check-expect (run-over-dillo dillo1)
              (make-dillo #f 10))
(check-expect (run-over-dillo dillo2)
              dillo2)

(define run-over-dillo
  (lambda (dillo)
    (make-dillo #f (dillo-weight dillo))))

; Gürteltier füttern, Futtermenge variabel
(: feed-dillo (dillo number -> dillo))

(check-expect (feed-dillo dillo1 5)
              (make-dillo #t 15))
(check-expect (feed-dillo dillo2 5)
              dillo2)


#;(define feed-dillo
  (lambda (dillo amount)
    (make-dillo (dillo-alive? dillo)
                (cond
                  ((dillo-alive? dillo)
                   (+ (dillo-weight dillo) amount))
                  ((not (dillo-alive? dillo))
                   (dillo-weight dillo))))))


(define feed-dillo
  (lambda (dillo amount)
    (define alive? (dillo-alive? dillo))
    (define weight (dillo-weight dillo))
    (make-dillo alive?
                (if alive?
                    (+ weight amount)
                    weight))))

; Papagei hat folgende Eigenschaften:
; - Satz    -UND-
; - Gewicht
(define-record parrot
  make-parrot
  parrot?
  (parrot-sentence string)
  (parrot-weight number))

; Begrüßungs-Papagei, 1kg
(define parrot1 (make-parrot "Welcome!" 1))
; Verabschiedungs-Papagei, 2kg
(define parrot2 (make-parrot "Au revoir!" 2))

; Papagei überfahren
(: run-over-parrot (parrot -> parrot))

(check-expect (run-over-parrot parrot1)
              (make-parrot "" 1))

(define run-over-parrot
  (lambda (parrot)
    (make-parrot "" (parrot-weight parrot))))

; Tier überfahren
(: run-over-animal (animal -> animal))

(check-expect (run-over-animal dillo1)
              (make-dillo #f 10))
(check-expect (run-over-animal parrot1)
              (make-parrot "" 1))

; Schablone:
#;(define run-over-animal
  (lambda (animal)
    (cond
      ((dillo? animal) ...)
      ((parrot? animal) ...))))


(define run-over-animal
  (lambda (animal)
    (cond
      ((dillo? animal) (run-over-dillo animal))
      ((parrot? animal) (run-over-parrot animal)))))

; Eine Liste ist eins folgenden:
; - die leere Liste  -ODER-
; - eine Cons-Liste bestehend aus erstem Element und Rest-Liste
;                                                         ^^^^^
(: list-of (signature -> signature))

(define list-of
  (lambda (element) ; element ist Signatur
    (signature (mixed empty-list
                      (cons-list-of element)))))

(define-singleton empty-list empty empty?)

; Eine Cons-Liste besteht aus:
; - erstes Element  -UND-
; - Rest-Liste
(define-record (cons-list-of element) ; macht im Hintergrund lambda
  cons
  cons?
  (first element)
  (rest (list-of element)))

; 1elementige Liste: 5
(define list1 (cons 5 empty))
; 2elementige Liste: 2 5
(define list2 (cons 2 (cons 5 empty)))
; 3elementige Liste:   2 5 7
(define list3         (cons 2 (cons 5 (cons 7 empty))))
; 4elementige Liste: 3 2 5 7
(define list4 (cons 3 list3))

(define list-of-numbers (signature (list-of number)))

; Liste aufsummieren
(: list-sum ((list-of number) -> number))

(check-expect (list-sum list4)
              17)

; Schablone:
#;(define list-sum
  (lambda (list)
    (cond
      ((empty? list) ...)
      ((cons? list)
       ...
       (first list)
       (list-sum (rest list))
       ...
       ))))

(define list-sum
  (lambda (list)
    (cond
      ((empty? list) 0) ; "das neutrale Element der Gruppe der ganzen Zahlen"
      ((cons? list)
       (+ (first list)
          (list-sum (rest list)))))))

; Liste aufmultiplizieren
(: list-product (list-of-numbers -> number))

(check-expect (list-product list4)
              210)

(define list-product
  (lambda (list)
    (cond
      ((empty? list) 1)
      ((cons? list)
       (* (first list)
          (list-product (rest list)))))))

; Aus Liste alle ungeraden Zahlen extrahieren
(: extract-odds (list-of-numbers -> list-of-numbers))

(check-expect (extract-odds list4)
              (cons 3 (cons 5 (cons 7 empty))))

(define extract-odds
  (lambda (list)
    (cond
      ((empty? list) empty)
      ((cons? list)
       (if (odd? (first list))
           (cons (first list) (extract-odds (rest list)))
           (extract-odds (rest list)))))))

(define extract-odds2
  (lambda (list)
    (list-fold
     (lambda (first-list rec-call-result)
       (if (odd? first-list)
           (cons first-list rec-call-result)
           rec-call-result))
     empty
     list)))

; Abstraktion:
; - 2 ähnliche Codestellen
; - kopieren (letztes Mal)
; - ggf. umbenennen, an rekursive Aufrufe denken
; - Unterschiede durch (abstrakte) Namen ersetzen
; - Namen in lambda aufnehmen, an rekursive Aufrufe denken
;(: extract ((number -> boolean) list-of-numbers -> list-of-numbers))
; %element: Signaturvariable
(: extract ((%element -> boolean) (list-of %element) -> (list-of %element)))

(check-expect (extract even? list4)
              (cons 2 empty))
(check-expect (extract odd? list4)
              (cons 3 (cons 5 (cons 7 empty))))

(define extract
  (lambda (p? list)
    (cond
      ((empty? list) empty)
      ((cons? list)
       (if (p? (first list))
           (cons (first list) (extract p? (rest list)))
           (extract p? (rest list)))))))

(define dillos (cons dillo1 (cons dillo2 empty)))

; Alle Tiere überfahren
(: run-over-animals ((list-of animal) -> (list-of animal)))

(check-expect (run-over-animals dillos)
              (cons (run-over-animal dillo1)
                    (cons (run-over-animal dillo2)
                          empty)))

(define run-over-animals
  (lambda (list)
    (cond
      ((empty? list) empty)
      ((cons? list)
       (cons
        (run-over-animal (first list))
        (run-over-animals (rest list)))))))

(: list-map ((%a -> %b) (list-of %a) -> (list-of %b)))

(define list-map
  (lambda (f list)
    (cond
      ((empty? list) empty)
      ((cons? list)
       (cons
        (f (first list))
        (list-map f (rest list)))))))

; Liste "zusammenfalten"
(: list-fold ((%a %b -> %b) %b (list-of %a) -> %b))

(check-expect (list-fold + 0 list4)
              17)
(check-expect (list-fold * 1 list4)
              210)

(define list-fold
  (lambda (fun one list)
    (cond
      ((empty? list) one)
      ((cons? list)
       (fun
        (first list)
        (list-fold fun one (rest list)))))))
      






