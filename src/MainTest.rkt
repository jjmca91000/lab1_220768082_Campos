#lang scheme
;EXPORTACIONES
(require "TDA_Libro.rkt" "TDA_Usuario.rkt" "TDA_Prestamos.rkt" "TDA_Biblioteca.rkt")

;MAIN
(agregar-libro (crear-biblioteca '((1 "Autobiografia de miguel carrera" "Miguel Carrera") (2 "Zorros" "Miguel Carrera")) '() '()  2 3 100 1000 1 "01/1") '(4 "Autobiografia de miguel carrera" "Miguel Carrera")) 
(registrar-usuario (crear-biblioteca '((1 "Autobiografia de miguel carrera" "Miguel Carrera") (2 "Zorros" "Miguel Carrera")) '((1 "Juan Jose" 0 #t) (2 "Camila" 0 #t)) '()  2 3 100 1000 1 "01/1") '(4 "dsfgfdb" 0 #t))
(obtener-usuario (crear-biblioteca '((1 "Autobiografia de miguel carrera" "Miguel Carrera") (2 "Zorros" "Miguel Carrera")) '((1 "Juan Jose" 0 #t) (2 "Camila" 0 #t)) '()  2 3 100 1000 1 "01/1") 5)
