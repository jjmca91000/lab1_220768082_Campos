#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;.........Constructores......... 
(define (crear-usuario id nombre) ;RF02
  ;DOM= int × string ;REC= Usuario ;DESC= Crea usuario con deuda 0 y activo, donde activo es que no esta suspendido (#f).
  (list id nombre 0 #f))

(define (marcar-suspendido usuario)
  ;DOM= Usuario ;REC= Usuario ;DESC= Crea un clon del usuario pero suspendido.
  (list (obtener-id usuario) (obtener-nombre usuario) (obtener-deuda usuario) #t))

;.........Selectores.........
(define (obtener-id usuario)
  ;DOM= Usuario ;REC= int ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref usuario 0))

(define (obtener-nombre usuario)
  ;DOM= Usuario ;REC= string ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref usuario 1))

(define (obtener-deuda usuario);RF14
 ;DOM= Usuario ;REC= int ;DESC= Retorna deuda acumulada.
  (list-ref usuario 2))

;.........Modificadores.........
;LAS MODIFICACIONES DEL USUARIO SE HACEN DENTRO DE LA BIBLIOTECA

;.........Pertenencia.........
(define (usuario-suspendido? usuario) ;RF13
  ;DOM= Usuario ;REC= boolean ;DESC= Lee estado de suspensión del usuario.
  (list-ref usuario 3))