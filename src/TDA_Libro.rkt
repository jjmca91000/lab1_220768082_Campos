#lang scheme
(require "TDA_Otros.rkt")

;__________________ DEFINICIONES______________________

;Constructores 
(define (crear-libro id titulo autor) ;RF03
  ;un libro es una lista en donde los elementos son id titulo y autor.
  (list id (string-downcase titulo) (string-downcase autor)))

;Selectores

;Modificadores
(define (agregar-libro biblioteca libro) ;RF06
  (if((bookfind (car biblioteca) (car libro)))
     (cons libro (car biblioteca))
     biblioteca))


  
;Pertenencia

;Abstraccion