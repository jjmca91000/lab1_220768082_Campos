#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones
;__________________ DEFINICIONES______________________

;Constructores 
(define (crear-usuario id nombre)
  ;un usuario es una lista en donde el primer elemento es el identificador, el segundo el nombre, el tercero su deuda y lo ultimo su estado.
  (list id nombre 0 #t))

;Selectores

;Modificadores
(require "TDA_Biblioteca.rkt")
(define (registrar-usuario biblioteca usuario) ;RF07
  (if (not (user-find (list-ref biblioteca 1) (car usuario)))
     (crear-biblioteca (list-ref biblioteca 0) (store-user (list-ref biblioteca 1) usuario)   (list-ref biblioteca 2) (list-ref biblioteca 3) (list-ref biblioteca 4) (list-ref biblioteca 5) (list-ref biblioteca 6) (list-ref biblioteca 7) (list-ref biblioteca 8))  
     biblioteca))

;Pertenencia

;Otros
(define (store-user userlst user) ;falta debug
  (if (null? (cdr userlst))
      (cons userlst user)
      (store-user (cdr userlst) user)))

(define (user-find userlst id)
  (if (filter (lambda (x) (= id (car x))) userlst)
      #t
      #f))

;Abstraccion