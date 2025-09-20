#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones
(require "TDA_Prestamos.rkt")
(require "TDA_Libro.rkt")
(require "TDA_Usuario.rkt")

;__________________ DEFINICIONES______________________

;Constructores 
(define (crear-biblioteca libros usuarios prestamos max-libros dias-max tasa-multa limite-deuda dias-retraso fecha-inicial) ;RF05
  ;Crea un tipo de dato que representa una biblioteca con su configuracion, el ultimo dato representa la fecha actual
  (list libros usuarios prestamos max-libros dias-max tasa-multa limite-deuda dias-retraso fecha-inicial fecha-inicial)) 

;Selectores
(define (libros biblioteca)
  (list-ref biblioteca 0))

(define (usuarios biblioteca)
  (list-ref biblioteca 1))

(define (prestamos biblioteca)
  (list-ref biblioteca 2))

(define (max-libros biblioteca)
  (list-ref biblioteca 3))

(define (dias-max biblioteca)
  (list-ref biblioteca 4))

(define (tasa-multa biblioteca)
  (list-ref biblioteca 5))

(define (limite-deuda biblioteca)
  (list-ref biblioteca 6))

(define (dias-retraso biblioteca)
  (list-ref biblioteca 7))

(define (fecha-inicial biblioteca)
  (list-ref biblioteca 8))

(define (get-fecha biblioteca) ;RF11
  (list-ref biblioteca 9))

;Modificadores
(define (agregar-libro biblioteca libro) ;RF06
  ;Si no se encuentra un libro en la biblioteca (usando la funcion propia book-find) se crea una biblioteca identica pero metiendo el libro en el inicio de la lista (si se encuentra no se hace) esto con el fin de modificar la biblioteca.
  (if (not (id-find (car biblioteca) (car libro)))
     (crear-biblioteca (cons libro (car biblioteca)) (list-ref biblioteca 1) (list-ref biblioteca 2) (list-ref biblioteca 3) (list-ref biblioteca 4) (list-ref biblioteca 5) (list-ref biblioteca 6) (list-ref biblioteca 7) (list-ref biblioteca 8) (list-ref biblioteca 9))  
     biblioteca))

(define (registrar-usuario biblioteca usuario) ;RF07
  (if (not (id-find (list-ref biblioteca 1) (car usuario)))
     (crear-biblioteca (list-ref biblioteca 0) (store-end (usuarios biblioteca) usuario) (list-ref biblioteca 2) (list-ref biblioteca 3) (list-ref biblioteca 4) (list-ref biblioteca 5) (list-ref biblioteca 6) (list-ref biblioteca 7) (list-ref biblioteca 8) (list-ref biblioteca 9))  
     biblioteca
     ))

(define (tomar-prestamo biblioteca id-usuario id-libro dias-solicitados fecha-actual);RF18
  (if (and (libro-disponible? (buscar-libro biblioteca "id" id-usuario)) (not (usuario-suspendido? (obtener-usuario biblioteca id-usuario))) (< (obtener-deuda (obtener-usuario biblioteca id-usuario)) (limite-deuda biblioteca)))
      (crear-biblioteca (libros biblioteca) (usuarios biblioteca) (store-end (prestamos biblioteca) (crear-prestamo (tomar-id (prestamos biblioteca)) id-usuario id-libro fecha-actual dias-solicitados)) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca) (get-fecha biblioteca))
      biblioteca))


;Pertenencia

;Otros
(define (tomar-id lst)
  ;Funcion propia que genera un id que este disponible en la lista dada usando recursion por fuerza bruta
  (define (recTomar-id lst i)
    (if (not (id-find lst i))
        i
        (recTomar-id lst (+ i 1))))
    (recTomar-id lst 0))
        
       
(define (id-find lst id)
  ;Funcion propia que tiene por recorrido un booleano en la cual para retornarlo filtra dentro de una lista de libros todos los libros que se encuentren con el mismo identificador.
  (if (not(eq? (filter (lambda (x) (= id (car x))) lst) '()))
      #t
      #f))

(define (store-end lst element)
  ;Almacena al final de una lista un usuario utilizando recursion natural encapsulando los datos del usuario en una lista.
  (if (null? lst)
      (list element)
      (cons (car lst) (store-end (cdr lst) element))))
