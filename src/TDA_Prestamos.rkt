#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;Constructores 
(define (crear-prestamo id id-usuario id-libro fecha-prestamo dias-solicitados) ;RF04
  ;Crea un tipo de dato que es una lista con los factores que componen un prestamos
  (list id id-usuario id-libro fecha-prestamo dias-solicitados))
  
;Selectores

;Modificadores

;Pertenencia

;Abstraccion