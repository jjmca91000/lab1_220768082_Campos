#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;Constructores 
(define (crear-usuario id nombre) ;RF02
  ;un usuario es una lista en donde el primer elemento es el identificador, el segundo el nombre, el tercero su deuda y lo ultimo si esta suspendido o no.
  (list id nombre 0 #f))

;Selectores
(define (obtener-usuario biblioteca id) ;RF08
  ;Busca usuario dentro de una biblioteca mediante su id, "filter" retorna null si no se encuentra
  (filter (lambda (x) (= id (car x))) (list-ref biblioteca 1)))

(define (obtener-deuda usuario);RF14
  (list-ref usuario 2))
 
;Modificadores

;Pertenencia
(define (usuario-suspendido? usuario) ;RF13
  (list-ref usuario 3))