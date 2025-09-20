#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;Constructores 
(define (crear-libro id titulo autor) ;RF03
  ;un libro es una lista en donde los elementos son id, titulo, autor y disponibilidad. (titulo y autor insensitive)
  (list id (string-downcase titulo) (string-downcase autor) #t))

;Selectores
(define (buscar-libro biblioteca criterio valor) ;RF09
  (cond [(equal? (string-downcase criterio) "id")
          (car (filter (lambda (x) (= valor (car x))) (list-ref biblioteca 3)))]
        [(equal? (string-downcase criterio) "autor")
          (car (filter (lambda (x) (in-string? (string-downcase valor) (list-ref x 2)) (list-ref biblioteca 3))))]
        [(equal? (string-downcase criterio) "titulo")
          (car (filter (lambda (x) (in-string? (string-downcase valor) (list-ref x 1)) (list-ref biblioteca 3))))]))

(define (get-libro-id libro) ;RF10
  (car libro))
  

;Modificadores

;Pertenencia
(define (libro-disponible? biblioteca id-libro) ;RF12
  (if (eq? (buscar-libro biblioteca "id" id-libro) '()) #f #t))

;Otros
(define (in-string? ref inp) ;falta verificar algunos casos de la funcion como por ejemplo ABCA VS ABA pero funciona para la mayoria de casos
  (define (in-string?rec reference input aux)
    (if (null? input)
        #t
        (if (null? reference)
            #f
            (if (char=? (car reference) (car input))
                (in-string?rec (cdr reference) (cdr input) aux)
                (in-string?rec (cdr reference) aux aux)))))
  (in-string?rec (string->list ref) (string->list inp) (string->list inp)))

  
  
  

;Abstraccion