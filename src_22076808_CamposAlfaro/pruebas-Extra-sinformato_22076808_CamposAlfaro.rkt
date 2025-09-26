#lang scheme
(require "main_22076808_CamposAlfaro.rkt")

;; --- Setup mínimo para que las RF corran con argumentos válidos ---
(define u1 (crear-usuario 1 "Jose"))
(define u2 (crear-usuario 2 "Carlos"))
(define l1 (crear-libro 101 "El Hobbit" "J.R.R. Tolkien"))
(define l2 (crear-libro 102 "1984" "George Orwell"))
(define l3 (crear-libro 103 "Ficciones" "Jorge Luis Borges"))

(define B0 (crear-biblioteca '() '() '() 2 3 100 1000 1 "01/01"))
(define B1 (agregar-libro B0 l1))
(define B2 (agregar-libro B1 l2))
(define B3 (agregar-libro B2 l3))
(define B4 (registrar-usuario B3 u1))
(define B5 (registrar-usuario B4 u2))
;; préstamo base de u1 sobre 101 por 3 días
(define B6 (tomar-prestamo B5 1 101 3 "01/01"))
;; préstamo “demo” externo para RF15–17
(define Pdemo (crear-prestamo 9001 1 101 "01/01" 3))

;; ===================== Tests por RF (formato solicitado) =====================

;RF01
(display 'TDAs_definidos) (newline)

;RF02
(display (crear-usuario 99 "Test")) (newline)

;RF03
(display (crear-libro 999 "Prueba" "Autor")) (newline)

;RF04
(display (crear-prestamo 9002 1 102 "01/01" 2)) (newline)

;RF05
(display (crear-biblioteca '() '() '() 1 5 10 100 2 "01/01")) (newline)

;RF06
(display (agregar-libro B5 (crear-libro 104 "Neuromancer" "William Gibson"))) (newline)

;RF07
(display (registrar-usuario B5 (crear-usuario 3 "Ana"))) (newline)

;RF08
(display (obtener-usuario B5 1)) (newline)

;RF09
(display (buscar-libro B5 "titulo" "hobbit")) (newline)

;RF10
(display (get-libro-id l1)) (newline)

;RF11
(display (get-fecha B6)) (newline)

;RF12
(display (libro-disponible? B6 101)) (newline)

;RF13
(display (usuario-suspendido? (obtener-usuario B6 1))) (newline)

;RF14
(display (obtener-deuda (obtener-usuario B6 1))) (newline)

;RF15
(display (obtener-fecha-vencimiento Pdemo)) (newline)

;RF16
(display (calcular-dias-retraso (obtener-fecha-vencimiento Pdemo) "05/01")) (newline)

;RF17
(display (calcular-multa Pdemo "05/01" 100)) (newline)

;RF18
(display (tomar-prestamo B5 2 102 2 "01/01")) (newline)

;RF19
(display (devolver-libro B6 1 101 "04/01")) (newline)

;RF20
(display (debe-suspenderse? B6 1 "05/01")) (newline)

;RF21
(display (suspender-usuario B6 1)) (newline)

;RF22  
(define ID_PRESTAMO 9001) 
(display ((((renovar-prestamo B6) ID_PRESTAMO) 0) (get-fecha B6))) (newline)

;RF23
(display (pagar-deuda B6 1 50)) (newline)

;RF24
(display (historial-prestamos-usuario B6 1)) (newline)

;RF25
(display (historial-prestamos-sistema B6)) (newline)

;RF26
(display (procesar-dia B6)) (newline)
