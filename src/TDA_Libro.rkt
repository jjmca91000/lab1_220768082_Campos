#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;Constructores 
(define (crear-libro id titulo autor) ;RF03
  ;un libro es una lista en donde los elementos son id titulo y autor.
  (list id (string-downcase titulo) (string-downcase autor)))

;Selectores

;Modificadores
(require "TDA_Biblioteca.rkt")
(define (agregar-libro biblioteca libro) ;RF06
  ;Si no se encuentra un libro en la biblioteca (usando la funcion propia book-find) se crea una biblioteca identica pero metiendo el libro en el inicio de la lista (si se encuentra no se hace) esto con el fin de modificar la biblioteca.
  (if (not (book-find (car biblioteca) (car libro)))
     (crear-biblioteca (cons libro (car biblioteca)) (list-ref biblioteca 1) (list-ref biblioteca 2) (list-ref biblioteca 3) (list-ref biblioteca 4) (list-ref biblioteca 5) (list-ref biblioteca 6) (list-ref biblioteca 7) (list-ref biblioteca 8))  
     biblioteca))
  
;Pertenencia
 
;Otros
(define (book-find booklst id)
  ;Funcion propia que tiene por recorrido un booleano en la cual para retornarlo filtra dentro de una lista de libros todos los libros que se encuentren con el mismo identificador.
  (if (not(eq? (filter (lambda (x) (= id (car x))) booklst) '()))
      #t
      #f))

;Abstraccion