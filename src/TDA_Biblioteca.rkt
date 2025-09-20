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
(define (agregar-libro biblioteca libro) ;RF06
  ;Si no se encuentra un libro en la biblioteca (usando la funcion propia book-find) se crea una biblioteca identica pero metiendo el libro en el inicio de la lista (si se encuentra no se hace) esto con el fin de modificar la biblioteca.
  (if (not (book-find (car biblioteca) (car libro)))
     (crear-biblioteca (cons libro (car biblioteca)) (list-ref biblioteca 1) (list-ref biblioteca 2) (list-ref biblioteca 3) (list-ref biblioteca 4) (list-ref biblioteca 5) (list-ref biblioteca 6) (list-ref biblioteca 7) (list-ref biblioteca 8))  
     biblioteca))

(define (registrar-usuario biblioteca usuario) ;RF07
  (if (not (user-find (list-ref biblioteca 1) (car usuario)))
     (crear-biblioteca (list-ref biblioteca 0) (store-user (list-ref biblioteca 1) usuario) (list-ref biblioteca 2) (list-ref biblioteca 3) (list-ref biblioteca 4) (list-ref biblioteca 5) (list-ref biblioteca 6) (list-ref biblioteca 7) (list-ref biblioteca 8))  
     biblioteca
     ))
;Pertenencia

;Otros
(define (book-find booklst id)
  ;Funcion propia que tiene por recorrido un booleano en la cual para retornarlo filtra dentro de una lista de libros todos los libros que se encuentren con el mismo identificador.
  (if (not(eq? (filter (lambda (x) (= id (car x))) booklst) '()))
      #t
      #f))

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
