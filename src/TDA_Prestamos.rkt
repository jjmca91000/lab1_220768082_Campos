#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;.........Constructores......... 
(define (crear-prestamo id id-usuario id-libro fecha-prestamo dias-solicitados) ;RF04
  ;DOM= ;REC= ;DESC= Crea un tipo de dato que es una lista con los factores que componen un prestamos
  (list id id-usuario id-libro fecha-prestamo dias-solicitados #t))
  
;.........Selectores.........
(define (get-id-prestamo prestamo)
  (list-ref prestamo 0))

(define (get-id-usuario-prestamo prestamo)
  (list-ref prestamo 1))

(define (get-id-libro-prestamo prestamo)
  (list-ref prestamo 2))

(define (get-dias-solicitados-prestamo prestamo)
  (list-ref prestamo 4))

(define (dia fecha)
    ;DOM= ;REC= ;DESC= Funcion propia que toma una fecha (string) y devuelve el componente como un numero (int)
    (string->number (list->string (list (car (string->list fecha)) (car (cdr (string->list fecha)))))))

(define (mes fecha)
    ;DOM= ;REC= ;DESC= Funcion propia que toma una fecha (string) y devuelve el componente como un numero (int)
    (string->number (list->string (list (list-ref (string->list fecha) 3) (list-ref (string->list fecha) 4)))))

(define (get-componente entero)
  ;DOM= ;REC= ;DESC= Funcion propia que toma una numero y lo formatea como un componente de una fecha (mes o dia)
  (if (> 10 entero)
      (append (string->list "0") (string->list (number->string entero)))
      (string->list (number->string entero))))

(define (obtener-fecha-vencimiento prestamo);RF15
  ;DOM= ;REC= ;DESC= 
  (define (recursiveExpirationDate fecha-prestamo dias-solicitados)
      
    (if (>= 30 (+ (dia fecha-prestamo) dias-solicitados))
        (list->string (append (get-componente (+ (dia fecha-prestamo) dias-solicitados)) (string->list "/") (get-componente (mes fecha-prestamo))))

        (if (<= dias-solicitados 30)
            (if (= (+ (mes fecha-prestamo) 1) 13)
                (list->string (append (get-componente (- (+ (dia fecha-prestamo) dias-solicitados) 30)) (string->list "/") (get-componente 1)))
                (list->string (append (get-componente (- (+ (dia fecha-prestamo) dias-solicitados) 30)) (string->list "/") (get-componente (+ (mes fecha-prestamo) 1)))))

            (if (= (+ (mes fecha-prestamo) 1) 13)
                (recursiveExpirationDate (list->string (append (get-componente (dia fecha-prestamo)) (string->list "/") (get-componente 1))) (- dias-solicitados 30))
                (recursiveExpirationDate (list->string (append (get-componente (dia fecha-prestamo)) (string->list "/") (get-componente (+ (mes fecha-prestamo) 1)))) (- dias-solicitados 30))))))
  
  (recursiveExpirationDate (list-ref prestamo 3) (list-ref prestamo 4)))

(define (calcular-dias-retraso fecha-venc fecha-actual);RF16
  ;DOM= ;REC= ;DESC=
  (define (recursiveDelayDays fecha-venc fecha-actual dias)
    (if (= (mes fecha-venc) (mes fecha-actual))
        (+ dias (- (dia fecha-actual) (dia fecha-venc)))
        (recursiveDelayDays fecha-venc (list->string (append (get-componente (dia fecha-actual)) (string->list "/") (get-componente (- (mes fecha-actual) 1)))) (+ dias 30))))

   (if (or (> (mes fecha-venc) (mes fecha-actual)) (and (= (mes fecha-venc) (mes fecha-actual)) (> (dia fecha-venc) (dia fecha-actual))))
       0
       (recursiveDelayDays fecha-venc fecha-actual 0)))

(define (calcular-multa prestamo fecha-actual tasa);RF17
  ;DOM= ;REC= ;DESC=
  (* (calcular-dias-retraso (obtener-fecha-vencimiento prestamo) fecha-actual) tasa))

;.........Modificadores.........
;LAS MODIFICACIONES DEL PRESTAMO SE HACEN DENTRO DE LA BIBLIOTECA
;.........Pertenencia.........
(define (prestamo-activo? prestamo)
  ;DOM= ;REC= ;DESC= 
  (list-ref prestamo 5))