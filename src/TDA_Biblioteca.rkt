#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;Constructores 
(define (crear-biblioteca libros usuarios prestamos max-libros dias-max tasa-multa limite-deuda dias-retraso fecha-inicial) ;RF05
  ;Crea un tipo de dato que representa una biblioteca con su configuracion, el ultimo dato representa la fecha actual
  (list libros usuarios prestamos max-libros dias-max tasa-multa limite-deuda dias-retraso fecha-inicial fecha-inicial)) 

;Selectores
(define (get-fecha biblioteca) ;RF11
  (list-ref biblioteca 9))

;Modificadores

;Pertenencia

;Abstraccion