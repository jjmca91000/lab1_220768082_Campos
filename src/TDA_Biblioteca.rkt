#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones
(require "TDA_Prestamos.rkt")
(require "TDA_Libro.rkt")
(require "TDA_Usuario.rkt")

;__________________ DEFINICIONES______________________

;.........Constructores.........
(define (crear-biblioteca libros usuarios prestamos max-libros dias-max tasa-multa limite-deuda dias-retraso fecha-inicial) ;RF05
  ;DOM= ;REC= ;DESC= Crea un tipo de dato que representa una biblioteca con su configuracion, el ultimo dato representa la fecha actual
  (list libros usuarios prestamos max-libros dias-max tasa-multa limite-deuda dias-retraso fecha-inicial fecha-inicial)) 

;.........Selectores.........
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
  ;DOM= ;REC= ;DESC=
  (list-ref biblioteca 9))

(define (obtener-usuario biblioteca id) ;RF08
  ;DOM= ;REC= ;DESC= Busca usuario dentro de una biblioteca mediante su id, "filter" retorna null si no se encuentra
  (filter (lambda (x) (= id (car x))) (usuarios biblioteca)))

(define (buscar-libro biblioteca criterio valor) ;RF09
  ;DOM= ;REC= ;DESC=
  (cond [(equal? (string-downcase criterio) "id")
          (car (filter (lambda (x) (= valor (car x))) (libros biblioteca)))]
        [(equal? (string-downcase criterio) "autor")
          (car (filter (lambda (x) (in-string? (string-downcase valor) (list-ref x 2)) (libros biblioteca))))]
        [(equal? (string-downcase criterio) "titulo")
          (car (filter (lambda (x) (in-string? (string-downcase valor) (list-ref x 1)) (libros biblioteca))))]))

(define (get-prestamo-bylibro prestamos id-libro)
  ;DOM= prestamo X id-libro ;REC= prestamo ;DESC= Busca un prestamo por id de libro en lista prestamos.
  (car (filter (lambda (x) (= id-libro (get-id-libro-prestamo x))) prestamos)))

;.........Modificadores.........

;FUNCIONES GENERALES
(define (store-end lst element)
  ;DOM= ;REC= ;DESC= Almacena al final de una lista un usuario utilizando recursion natural encapsulando los datos del usuario en una lista.
  (if (null? lst)
      (list element)
      (cons (car lst) (store-end (cdr lst) element))))

;FUNCIONES PARA MODIFICAR LIBROS
(define (agregar-libro biblioteca libro) ;RF06
  ;DOM= ;REC= ;DESC= Si no se encuentra un libro en la biblioteca (usando la funcion propia id-find) se crea una biblioteca identica pero metiendo el libro en el inicio de la lista (si se encuentra no se hace) esto con el fin de modificar la biblioteca.
  (if (not (id-find (libros biblioteca) (car libro)))
     (crear-biblioteca (store-end (libros biblioteca) libro) (usuarios biblioteca) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca) (get-fecha biblioteca))  
     biblioteca))

(define (eliminar-libro booklst bookid)
  ;DOM= lista del libros X id del libro ;REC= lista de libros; DESC=
  (filter (lambda (x) (not (= bookid (get-libro-id x)))) booklst))

(define (prestar-libro booklst libro)
  ;DOM= lista del libros X libro ;REC= lista de libros ;DESC= Funcion propia que crea una nueva lista con el libro no disponible
  (store-end (eliminar-libro booklst (get-libro-id libro)) (list (get-libro-id libro) (titulo libro) (autor libro) #f)))

(define (disponibiliza-libro booklst libro)
  ;DOM= lista del libros Xlibro ;REC= lista de libros ;DESC= Funcion propia que crea una nueva lista con el libro disponible.
  (store-end (eliminar-libro booklst (get-libro-id libro)) (list (get-libro-id libro) (titulo libro) (autor libro) #t)))

;FUNCIONES PARA MODIFICAR USUARIOS
(define (registrar-usuario biblioteca usuario) ;RF07
  ;DOM= ;REC= ;DESC=
  (if (not (id-find (list-ref biblioteca 1) (car usuario)))
     (crear-biblioteca (libros biblioteca) (store-end (usuarios biblioteca) usuario) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca) (get-fecha biblioteca))  
     biblioteca))

(define (eliminar-usuario userlst userid)
  ;DOM= lista del libros X id del libro ;REC= lista de libros; DESC=
  (filter (lambda (x) (not (= userid (obtener-id x)))) userlst))

(define (suspender-usuario biblioteca id-usuario);RF21
  ;DOM= lista de usuario X id del usuario a suspender ;REC= lista de usuarios con el usuario suspendido ;DESC= a partir de una lista devuelve la misma lista pero con el usuario del id suspendido y.
  (if (not (usuario-suspendido? (obtener-usuario biblioteca id-usuario)))
      (crear-biblioteca (libros biblioteca) (store-end (eliminar-usuario (usuarios biblioteca) id-usuario) (list id-usuario (obtener-nombre (obtener-usuario biblioteca id-usuario)) (obtener-deuda (obtener-usuario biblioteca id-usuario)) #t))  (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca) (get-fecha biblioteca))
      biblioteca))

;FUNCIONES PARA MODIFICAR PRESTAMOS
(define (tomar-prestamo biblioteca id-usuario id-libro dias-solicitados fecha-actual);RF18
  ;DOM= ;REC= ;DESC=
  (if (and (libro-disponible? (buscar-libro biblioteca "id" id-libro)) (not (usuario-suspendido? (obtener-usuario biblioteca id-usuario))) (< (obtener-deuda (obtener-usuario biblioteca id-usuario)) (limite-deuda biblioteca)))
      (crear-biblioteca (prestar-libro (libros biblioteca) (buscar-libro biblioteca "id" id-libro)) (usuarios biblioteca) (store-end (prestamos biblioteca) (crear-prestamo (tomar-id (prestamos biblioteca)) id-usuario id-libro fecha-actual dias-solicitados)) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca) (get-fecha biblioteca))
      biblioteca))

(define (actualiza-deuda biblioteca id-usuario id-libro fecha-actual)
  ;DOM= ;REC= ;DESC=
  (crear-biblioteca (libros biblioteca) (store-end (eliminar-usuario (usuarios biblioteca) id-usuario) (list id-usuario (obtener-nombre (obtener-usuario biblioteca id-usuario)) (+ (calcular-multa (get-prestamo-bylibro (prestamos biblioteca) id-libro) fecha-actual (tasa-multa biblioteca)) (obtener-deuda (obtener-usuario biblioteca id-usuario))) (obtener-estado (obtener-usuario biblioteca id-usuario))))))

(define (devolver-libro biblioteca id-usuario id-libro fecha-actual) ;RF19
  ;DOM= ;REC= ;DESC=
  (if (< (limite-deuda biblioteca) ((lambda (x) (+ (calcular-multa (get-prestamo-bylibro (prestamos biblioteca) id-libro) fecha-actual (tasa-multa biblioteca)) x)) (obtener-deuda (obtener-usuario biblioteca id-usuario))))
      (actualiza-deuda (suspender-usuario (crear-biblioteca (disponibiliza-libro (libros biblioteca) (buscar-libro biblioteca "id" id-libro)) (usuarios biblioteca) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca) (get-fecha biblioteca)) id-usuario) id-usuario id-libro fecha-actual)
      (actualiza-deuda (crear-biblioteca (disponibiliza-libro (libros biblioteca) (buscar-libro biblioteca "id" id-libro)) (usuarios biblioteca) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca) (get-fecha biblioteca)) id-usuario id-libro fecha-actual)))
      
;.........Pertenencia.........
(define (libro-disponible? biblioteca id-libro) ;RF12
  ;DOM= ;REC= ;DESC= 
  (if (eq? (buscar-libro biblioteca "id" id-libro) '())
      #f
      (list-ref (buscar-libro biblioteca "id" id-libro) 3)))

(define (debe-suspenderse? biblioteca id-usuario fecha-actual) ;RF20
  ;DOM= ;REC= ;DESC=
  (null? (filter "que todos sean distintos de falso" (map (lambda (x) (if (and (< (limite-deuda biblioteca) (+ (calcular-multa x fecha-actual (tasa-multa biblioteca)) (obtener-deuda (obtener-usuario biblioteca id-usuario)))) (= (calcular-dias-retraso (obtener-fecha-vencimiento x) fecha-actual) 0)))) (filter (lambda (x) (not (= id-usuario ("OBTENER ID DE USUARIO PRESTAMO" x)))) (prestamos biblioteca))
           
  

;.........Otros.........
(define (tomar-id lst)
  ;DOM= ;REC= ;DESC= Funcion propia que genera un id que este disponible en la lista dada usando recursion por fuerza bruta
  (define (recTomar-id lst i)
    (if (not (id-find lst i))
        i
        (recTomar-id lst (+ i 1))))
    (recTomar-id lst 0))
        
       
(define (id-find lst id)
  ;DOM= ;REC= ;DESC= Funcion propia que tiene por recorrido un booleano en la cual para retornarlo filtra dentro de una lista de libros todos los libros que se encuentren con el mismo identificador.
  (if (not(eq? (filter (lambda (x) (= id (car x))) lst) '()))
      #t
      #f))

