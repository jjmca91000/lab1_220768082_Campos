#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;.........Constructores......... 
(define (crear-usuario id nombre) ;RF02
  ;DOM= ;REC= ;DESC= un usuario es una lista en donde el primer elemento es el identificador, el segundo el nombre, el tercero su deuda y lo ultimo si esta suspendido o no.
  (list id nombre 0 #f))

;.........Selectores.........
(define (obtener-id usuario)
  ;DOM= ;REC= ;DESC= 
  (list-ref usuario 0))

(define (obtener-nombre usuario)
  ;DOM= ;REC= ;DESC= 
  (list-ref usuario 1))

(define (obtener-deuda usuario);RF14
  ;DOM= ;REC= ;DESC= 
  (list-ref usuario 2))

(define (obtener-estado usuario);RF14
  ;DOM= ;REC= ;DESC= 
  (list-ref usuario 3))

;.........Modificadores.........
;LAS MODIFICACIONES DEL USUARIO SE HACEN DENTRO DE LA BIBLIOTECA

;.........Pertenencia.........
(define (usuario-suspendido? usuario) ;RF13
  (list-ref usuario 3))