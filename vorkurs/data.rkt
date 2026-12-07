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

; Gerüst
#;(define cute?
  (lambda (pet)
    ...))

; Schablone
#;(define cute?
  (lambda (pet)
    ; Verzweigung
    (cond
      ; 1 Zweig pro Fall
      ; (<Bedingung> <Ergebnis>)
      ((equal? pet "dog") ...)
      ((equal? pet "cat") ...)
      ((equal? pet "snake") ...))))

(define cute?
  (lambda (pet)
    ; Verzweigung
    (cond
      ; 1 Zweig pro Fall
      ; (<Bedingung> <Ergebnis>)
      ((equal? pet "dog") #t)
      ((equal? pet "cat") #t)
      ((equal? pet "snake") #f))))

; Uhrzeit hat folgende Eigenschaften / besteht aus:
; - Stunde   -UND-
; - Minute
; zusammengesetzte Daten
; Produkt
(define-record time ; Signatur
  make-time ; Konstruktor
  (time-hour natural) ; Selektor, "Getter-Funktion"
  (time-minute natural))

#|
record Time(int hour, int minute) {}
|#

(: make-time (natural natural -> time))
(: time-hour (time -> natural))
(: time-minute (time -> natural))

; 11 Uhr 33 Minuten
(define time1 (make-time 11 33))
; 14:07
(define time2 (make-time 14 07))

; Minuten seit Mitternacht
(: msm (time -> natural))

(check-expect (msm time1)
              693)
(check-expect (msm time2)
              847)

; Schablone
#;(define msm
  (lambda (time)
    ... (time-hour time) ...
    ... (time-minute time) ...))

(define msm
  (lambda (time)
   (+ (* 60 (time-hour time))
      (time-minute time))))

(define-record mittagessen
  make-mittagessen
  (mittagessen-hour natural)
  (mittagessen-minute natural))

; Aus Minuten-seit-Mitternacht die Uhrzeit machen