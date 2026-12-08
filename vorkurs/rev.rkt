#lang deinprogramm/sdp

; Liste umdrehen
(: rev ((list-of %a) -> (list-of %a)))

(check-expect (rev (list 1 2 3 4))
              (list 4 3 2 1))

(define rev
  (lambda (list)
    (cond
      ((empty? list) empty)
      ((cons? list)
       (add-element ; Kontext (des Aufrufs von rev)
        (rev (rest list))
        (first list))))))

(: rev2 ((list-of %a) (list-of %a) -> (list-of %a)))
;                     ^^^^^^^^^^^^ Zwischenergebnis

(check-expect (rev2 (list 1 2 3 4) empty)
              (list 4 3 2 1))

(define rev2
  (lambda (list acc)
    (cond
      ((empty? list) acc)
      ((cons? list)
       (rev2 (rest list) ; kein Kontext: tail call, endrekursiver Aufruf
             (cons (first list) acc))))))

; JVM: auch bei tail calls wird Stack-Platz verbraucht
; "keine proper tail calls"
; Scala: @tailrec -> Schleife, Kotlin: tailrec
; Clojure: loop


; Element hinten an Liste anhängen
(: add-element ((list-of %a) %a -> (list-of %a)))

(check-expect (add-element (list 1 2 3) 4)
              (list 1 2 3 4))

(define add-element
  (lambda (list element)
    (cond
      ((empty? list) (cons element empty))
      ((cons? list)
       (cons
        (first list)
        (add-element (rest list) element))))))