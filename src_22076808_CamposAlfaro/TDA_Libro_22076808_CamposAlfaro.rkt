#lang scheme
(provide (all-defined-out)) ;Funcion que importa todas las definiciones

;__________________ DEFINICIONES______________________

;.........Constructores......... 
(define (crear-libro id titulo autor) ;RF03
  ;DOM= int × string × string ;REC= Libro ;DESC= un libro es una lista en donde los elementos son id, titulo, autor y disponibilidad. (titulo y autor insensitive)
  (list id (string-downcase titulo) (string-downcase autor) #t))

;.........Selectores.........
(define (get-libro-id libro) ;RF10
  ;DOM= Libro ;REC= int ;DESC= Retorna ID del libro.
  (car libro))

(define (titulo libro)
  (list-ref libro 1))

(define (autor libro)
  (list-ref libro 2))
  

;.........Modificadores.........
;LAS MODIFICACIONES DEL LIBRO SE HACEN DENTRO DE LA BIBLIOTECA
;.........Pertenencia.........

;.........Otros.........
(define (in-string? ref inp) 
  ;DOM= ;REC= ;DESC= 
  (define (in-string?rec reference input aux)
    (if (null? input)
        #t
        (if (null? reference)
            #f
            (if (char=? (car reference) (car input))
                (in-string?rec (cdr reference) (cdr input) aux)
                (in-string?rec (cdr reference) aux aux)))))
  (in-string?rec (string->list ref) (string->list inp) (string->list inp)))

  