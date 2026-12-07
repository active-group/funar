#lang deinprogramm/sdp/beginner
(require deinprogramm/sdp/image)
  
(define x
  (+ 23
     (* 2 21)))

(define circle1 (circle 50 "solid" "red"))
(define square1 (square 100 "outline" "blue"))
(define star1 (star 50 "solid" "green"))
(define overlay1 (overlay star1 circle1))

#;(above
 (beside circle1 star1)
 (beside star1 circle1))

#;(above
 (beside square1 circle1)
 (beside circle1 square1))

; Konstruktionsanleitungen / "design recipes"

; Abstraktion
; - 2 Code-Stellen, ähnlich mit Unterschieden
; - (ein letztes Mal) kopieren
; - Unterschiede durch (abstrakte) Namen ersetzen
; - Namen in lambda aufnehmen

; Kurzbeschreibung:
; quadratisches Kachelmuster aus 2 Bildern zusammensetzen

; Signatur-Deklaration
(: tile (image image -> image))

; Beispiel

(check-expect (tile star1 circle1)
              (above
               (beside star1 circle1)
               (beside circle1 star1)))

(define tile
  (lambda (image1 image2)
    (above
     (beside image1 image2)
     (beside image2 image1))))



#|
class C {
   static int f(int x) {
     ... x ...
     x = x + 1;
     ... x ...
   }
}

int y;
... C.f(y) ... ->
{
     ... 42 ...
     ... 42 ...
}

|#
(check-expect (< 1 2)
              #t)