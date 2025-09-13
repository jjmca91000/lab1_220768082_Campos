#lang scheme
;EXPORTACIONES
(require "TDA_Libro.rkt" "TDA_Usuario.rkt" "TDA_Prestamos.rkt" "TDA_Biblioteca.rkt")

;MAIN
(agregar-libro (crear-biblioteca '((1 "Autobiografia de miguel carrera" "Miguel Carrera") (2 "Zorros" "Miguel Carrera")) '() '()  2 3 100 1000 1 "01/1") '(1 "Autobiografia de miguel carrera" "Miguel Carrera")) 
 
;(display (not (book-find '((1 "Autobiografia de miguel carrera" "Miguel Carrera") (2 "Zorros" "Miguel Carrera")) 1)))



