#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;Constructores 
(define (crear-usuario id nombre) ;RF02
  ;un usuario es una lista en donde el primer elemento es el identificador, el segundo el nombre, el tercero su deuda y lo ultimo su estado.
  (list id nombre 0 #f))

;Selectores
(define (obtener-usuario biblioteca id) ;RF08
  ;Busca usuario dentro de una biblioteca mediante su id, "filter" retorna null si no se encuentra
  (filter (lambda (x) (= id (car x))) (list-ref biblioteca 1)))

(define (obtener-deuda usuario);RF14
  (list-ref usuario 2))
 
;Modificadores
(require "TDA_Biblioteca.rkt")
(define (registrar-usuario biblioteca usuario) ;RF07
  (if (not (user-find (list-ref biblioteca 1) (car usuario)))
     (crear-biblioteca (list-ref biblioteca 0) (store-user (list-ref biblioteca 1) usuario) (list-ref biblioteca 2) (list-ref biblioteca 3) (list-ref biblioteca 4) (list-ref biblioteca 5) (list-ref biblioteca 6) (list-ref biblioteca 7) (list-ref biblioteca 8))  
     biblioteca
     ))

;Pertenencia
(define (usuario-suspendido? usuario) ;RF13
  (list-ref usuario 3))

;Otros
(define (user-find userlst id)
  ;Funcion propia que tiene por recorrido un booleano en la cual para retornarlo filtra dentro de una lista de usuarios todos los usuarios que se encuentren con el mismo identificador.
  (if (not(eq? (filter (lambda (x) (= id (car x))) userlst) '()))
      #t
      #f))

(define (store-user userlst user)
  ;Almacena al final de una lista un usuario utilizando recursion natural encapsulando los datos del usuario en una lista.
  (if (null? userlst)
      (list user)
      (cons (car userlst) (store-user (cdr userlst) user))))



;Abstraccion