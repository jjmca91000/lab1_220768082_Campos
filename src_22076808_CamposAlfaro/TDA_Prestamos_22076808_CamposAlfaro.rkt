#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;.........Constructores......... 
(define (crear-prestamo id id-usuario id-libro fecha-prestamo dias-solicitados) ;RF04
  ;DOM= int × int × int × string × int ;REC= Prestamo ;DESC= Crea un tipo de dato que es una lista con los factores que componen un prestamos
  (list id id-usuario id-libro fecha-prestamo dias-solicitados #t))
  
;.........Selectores.........
(define (get-id-prestamo prestamo)
   ;DOM= Prestamo ;REC= int ;DESC= Selector para obtener informacion clave del TDA. 
  (list-ref prestamo 0))

(define (get-id-usuario-prestamo prestamo)
  ;DOM= Prestamo ;REC= int ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref prestamo 1))

(define (get-id-libro-prestamo prestamo)
  ;DOM= Prestamo ;REC= int ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref prestamo 2))

(define (get-fecha-prestamo prestamo)
  ;DOM= Prestamo ;REC= string ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref prestamo 3))

(define (get-dias-solicitados-prestamo prestamo)
  ;DOM= Prestamo ;REC= int ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref prestamo 4))

(define (dia fecha)
    ;DOM= string ;REC= int ;DESC= Funcion propia que toma una fecha (string) y devuelve el componente seleccionado como un numero (int)
    (string->number (list->string (list (car (string->list fecha)) (car (cdr (string->list fecha)))))))

(define (mes fecha)
    ;DOM= string ;REC= int ;DESC= Funcion propia que toma una fecha (string) y devuelve el componente seleccionado como un numero (int)
    (string->number (list->string (list (list-ref (string->list fecha) 3) (list-ref (string->list fecha) 4)))))

(define (get-componente entero)
  ;DOM= int ;REC= string ;DESC= Funcion propia que toma una numero y lo formatea como un componente de una fecha (mes o dia)
  (if (> 10 entero)
      (append (string->list "0") (string->list (number->string entero)))
      (string->list (number->string entero))))

 (define (recursiveExpirationDate fecha-prestamo dias-solicitados)
    ;DOM= string × int ;REC= string ;DESC= Helper de RF15, Utiliza Recursion de Cola para sumar dias a una fecha y luego devolverlo nuevamente como fecha, se reinicia al pasar de año aunque no se tiene en cuenta el año en el que se esta. 
    (if (>= 30 (+ (dia fecha-prestamo) dias-solicitados))
        (list->string (append (get-componente (+ (dia fecha-prestamo) dias-solicitados)) (string->list "/") (get-componente (mes fecha-prestamo))))

        (if (<= dias-solicitados 30)
            (if (= (+ (mes fecha-prestamo) 1) 13)
                (list->string (append (get-componente (- (+ (dia fecha-prestamo) dias-solicitados) 30)) (string->list "/") (get-componente 1)))
                (list->string (append (get-componente (- (+ (dia fecha-prestamo) dias-solicitados) 30)) (string->list "/") (get-componente (+ (mes fecha-prestamo) 1)))))

            (if (= (+ (mes fecha-prestamo) 1) 13)
                (recursiveExpirationDate (list->string (append (get-componente (dia fecha-prestamo)) (string->list "/") (get-componente 1))) (- dias-solicitados 30))
                (recursiveExpirationDate (list->string (append (get-componente (dia fecha-prestamo)) (string->list "/") (get-componente (+ (mes fecha-prestamo) 1)))) (- dias-solicitados 30))))))


(define (obtener-fecha-vencimiento prestamo);RF15
  ;DOM= Prestamo ;REC= string ;DESC= Suma Fecha préstamo + días solicitados (30 días/mes) y utiliza recursion de cola.
  (recursiveExpirationDate (get-fecha-prestamo prestamo) (get-dias-solicitados-prestamo prestamo)))

(define (calcular-dias-retraso fecha-venc fecha-actual);RF16
  ;DOM= string × string ;REC= int ;DESC= Funcion que calcula los Días que fecha actual supera al vencimiento (<=0) mediante recursion de cola.
  (define (recursiveDelayDays fecha-venc fecha-actual dias)
    (if (= (mes fecha-venc) (mes fecha-actual))
        (+ dias (- (dia fecha-actual) (dia fecha-venc)))
        (recursiveDelayDays fecha-venc (list->string (append (get-componente (dia fecha-actual)) (string->list "/") (get-componente (- (mes fecha-actual) 1)))) (+ dias 30))))

   (if (or (> (mes fecha-venc) (mes fecha-actual)) (and (= (mes fecha-venc) (mes fecha-actual)) (> (dia fecha-venc) (dia fecha-actual))))
       0
       (recursiveDelayDays fecha-venc fecha-actual 0)))

(define (calcular-multa prestamo fecha-actual tasa);RF17
  ;DOM= Prestamo × string × int ;REC= int ;DESC= Días de retraso × tasa diaria (0 si no hay retraso).
  (* (calcular-dias-retraso (obtener-fecha-vencimiento prestamo) fecha-actual) tasa))

;.........Modificadores.........
;LAS MODIFICACIONES DEL PRESTAMO SE HACEN DENTRO DE LA BIBLIOTECA
;.........Pertenencia.........
(define (prestamo-activo? prestamo)
  ;DOM= Prestamo ;REC= booleano ;DESC= Revista el estado de un prestamo y lo retorna como booleano 
  (list-ref prestamo 5))