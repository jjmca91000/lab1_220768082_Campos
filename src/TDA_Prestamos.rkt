#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;Constructores 
(define (crear-prestamo id id-usuario id-libro fecha-prestamo dias-solicitados) ;RF04
  ;Crea un tipo de dato que es una lista con los factores que componen un prestamos
  (list id id-usuario id-libro fecha-prestamo dias-solicitados))
  
;Selectores
(define (dia fecha)
    ;Funcion propia que toma una fecha (string) y devuelve el componente como un numero (int)
    (string->number (list->string (list (car (string->list fecha)) (car (cdr (string->list fecha)))))))

(define (mes fecha)
    ;Funcion propia que toma una fecha (string) y devuelve el componente como un numero (int)
    (string->number (list->string (list (list-ref (string->list fecha) 3) (list-ref (string->list fecha) 4)))))

(define (obtener-fecha-vencimiento prestamo);RF15 Falta Debug
  (define (recursiveExpirationDate fecha-prestamo dias-solicitados)
    (if (>= 30 (+ (dia fecha-prestamo) dias-solicitados))
        (list->string (list (+ (dia fecha-prestamo) dias-solicitados) "/" (mes fecha-prestamo)))
        (recursiveExpirationDate (list->string (list (- (dia fecha-prestamo) 30) "/" (+ (mes fecha-prestamo) 1))) (- dias-solicitados 30))))
  (recursiveExpirationDate (list-ref prestamo 3) (list-ref prestamo 4)))
;Modificadores

;Pertenencia

;Abstraccion