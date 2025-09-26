#lang scheme
;______________ DEFINICIONES ____________________
(define (in-string? ref inp) 
  (define (in-string?rec reference input aux)
    (if (null? input)
        #t
        (if (null? reference)
            #f
            (if (char=? (car reference) (car input))
                (in-string?rec (cdr reference) (cdr input) aux)
                (in-string?rec (cdr reference) aux aux)))))
  (in-string?rec (string->list ref) (string->list inp) (string->list inp)))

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
    (if (>= 30 (+ (dia fecha-prestamo) dias-solicitados))
        (list->string (append (get-componente (+ (dia fecha-prestamo) dias-solicitados)) (string->list "/") (get-componente (mes fecha-prestamo))))

        (if (<= dias-solicitados 30)
            (if (= (+ (mes fecha-prestamo) 1) 13)
                (list->string (append (get-componente (- (+ (dia fecha-prestamo) dias-solicitados) 30)) (string->list "/") (get-componente 1)))
                (list->string (append (get-componente (- (+ (dia fecha-prestamo) dias-solicitados) 30)) (string->list "/") (get-componente (+ (mes fecha-prestamo) 1)))))

            (if (= (+ (mes fecha-prestamo) 1) 13)
                (recursiveExpirationDate (list->string (append (get-componente (dia fecha-prestamo)) (string->list "/") (get-componente 1))) (- dias-solicitados 30))
                (recursiveExpirationDate (list->string (append (get-componente (dia fecha-prestamo)) (string->list "/") (get-componente (+ (mes fecha-prestamo) 1)))) (- dias-solicitados 30))))))

(define (historial lista)
  ;DOM= ;REC= ;DESC=
  (apply string-append (map (lambda (x) (string-append (list->string (apply append (map (lambda (y) (cond [(eq? (list-ref x 3) y) (append (string->list y) (string->list " "))] [(eq? (list-ref x 5) y) (if (eq? y #t) (string->list "Activo") (string->list "Inactivo"))] [else (append (string->list (number->string y)) (string->list " "))])) x))) "\n")) lista)))
;____________________EJEMPLOS_________________________

(display "============ in-string? =============") (newline)
(display "Deberia marcar #t-->") (display (in-string? "aaab" "aab")) (newline)
(display "============ recursiveExpirationDate =============") (newline)
(display "Deberia pasar de 30/12 a 01/01-->") (display (recursiveExpirationDate "30/12" 1)) (newline)
(display "============ historial ===============") (newline)
(display "Deberia mostrar:\n0 1 1 01/01 2 Activo\n0 1 2 01/01 2 Activo") (newline) (display (historial '((0 1 1 "01/01" 2 #t) (0 1 2 "01/01" 2 #t))))

