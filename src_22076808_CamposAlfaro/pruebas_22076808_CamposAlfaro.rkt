#lang scheme
;EXPORTACIONES
(require "main_22076808_CamposAlfaro.rkt")

;MAIN
(display "===== BIBLIOTECA VIRTUAL - Script de Pruebas =====\n\n")


;; Configuración inicial


;; Crear usuarios
(define u1 (crear-usuario 1 "Jose"))
(define u2 (crear-usuario 2 "Carlos"))


;; Crear libros (solo 2)
(define l1 (crear-libro 101 "El Hobbit" "J.R.R. Tolkien"))
(define l2 (crear-libro 102 "1984" "George Orwell"))


;; Crear biblioteca con fecha inicial 01/01
;; max-dias: 3, tasa-multa: 100/día, dias-max-retraso: 1
(define b1 (crear-biblioteca '()    ; sin libros inicialmente
                            '()    ; sin usuarios inicialmente
                            '()    ; sin préstamos inicialmente
                            2      ; max libros por usuario
                            3      ; max días por préstamo
                            100    ; tasa multa por día
                            1000   ; deuda máxima
                            1      ; días máx de retraso antes de suspensión
                            "01/01")) ; fecha inicial del sistema


;; Agregar libros
(define b2 (agregar-libro b1 l1))
(define b3 (agregar-libro b2 l2))

;; Registrar usuarios
(define b4 (registrar-usuario b3 u1))
(define b5 (registrar-usuario b4 u2))



(display "Sistema configurado: 2 libros, 2 usuarios\n")
(display "Configuración: máx 3 días préstamo, multa $100/día, suspensión tras 1 día retraso\n")
(display "Fecha inicial: ") (display (get-fecha b5)) (newline)
(newline)


;; -------------------------------------------------
;; Caso de prueba principal
;; -------------------------------------------------


(display "=== DÍA 01/01 ===\n")
(display "Jose toma prestado 'El Hobbit' por 3 días\n")
(define b6 (tomar-prestamo b5 1 101 3 "01/01"))
(display "Préstamo realizado - debe devolver el 04/01\n\n")


;; Avanzar día por día
(display "=== PROCESAR DÍA ===\n")
(define b7 (procesar-dia b6))
(display "Fecha actual: ") (display (get-fecha b7)) (display " (02/01)\n\n")

(display "=== PROCESAR DÍA ===\n")
(define b8 (procesar-dia b7))
(display "Fecha actual: ") (display (get-fecha b8)) (display " (03/01)\n")
(display "Carlos intenta tomar 'El Hobbit' que tiene Jose\n")
(define b8-intento (tomar-prestamo b8 2 101 2 (get-fecha b8)))
(display "¿Logró tomarlo? ")
(display (eq? b8 b8-intento))
(display " (#t = No, libro ocupado)\n\n")

(display "=== PROCESAR DÍA ===\n")
(define b9 (procesar-dia b8))
(display "Fecha actual: ") (display (get-fecha b9)) (display " (04/01)\n")
(display "Hoy vence el préstamo de Jose\n\n")


(display "=== PROCESAR DÍA ===\n")
(define b10 (procesar-dia b9))
(display "Fecha actual: ") (display (get-fecha b10)) (display " (05/01)\n")
(display "Jose tiene 1 día de retraso - Multa: $100\n\n")


(display "=== PROCESAR DÍA ===\n")
(define b11 (procesar-dia b10))
(display "Fecha actual: ") (display (get-fecha b11)) (display " (06/01)\n")
(display "Jose tiene 2 días de retraso - Multa acumulada: $200\n")
(display "Jose devuelve 'El Hobbit'\n")
(define b12 (devolver-libro b11 1 101 (get-fecha b11)))
(define jose-deudor (obtener-usuario b12 1))
(display "Deuda de Jose: $") (display (obtener-deuda jose-deudor)) (newline)
(display "¿Suspendido? ") (display (usuario-suspendido? jose-deudor))
(display " (Sí - excedió días de retraso)\n\n")


(display "=== INTENTO DE PAGO PARCIAL ===\n")
(display "Jose paga $50\n")
(define b13 (pagar-deuda b12 1 50))
(define jose-parcial (obtener-usuario b13 1))
(display "Deuda restante: $") (display (obtener-deuda jose-parcial)) (newline)
(display "¿Sigue suspendido? ") (display (usuario-suspendido? jose-parcial))
(display " (Sí - debe pagar TODO)\n\n")


(display "=== JOSE SUSPENDIDO INTENTA TOMAR LIBRO ===\n")
(define b13-falla (tomar-prestamo b13 1 102 2 (get-fecha b13)))
(display "¿Puede tomar '1984'? ")
(display (eq? b13 b13-falla))
(display " (#t = No puede, está suspendido)\n\n")


(display "=== CARLOS TOMA EL LIBRO DEVUELTO ===\n")
(display "Carlos toma 'El Hobbit' (ya disponible)\n")
(define b14 (tomar-prestamo b13 2 101 3 (get-fecha b13)))
(display "Préstamo exitoso para Carlos\n\n")


(display "=== JOSE PAGA TODA SU DEUDA ===\n")
(display "Jose paga los $150 restantes\n")
(define b15 (pagar-deuda b14 1 150))
(define jose-libre (obtener-usuario b15 1))
(display "Deuda: $") (display (obtener-deuda jose-libre)) (newline)
(display "¿Suspendido? ") (display (usuario-suspendido? jose-libre))
(display " (No - pagó todo)\n\n")


(display "=== JOSE REACTIVO TOMA LIBRO ===\n")
(display "Jose toma '1984'\n")
(define b16 (tomar-prestamo b15 1 102 3 (get-fecha b15)))
(display "✓ Préstamo exitoso - Jose activo nuevamente\n\n")

;; ================================================
;; 1) RF09 — buscar-libro (por id y por título)
;; ================================================
(display "=== BUSCAR LIBRO (RF09) ===\n")
(display "Por id 101 → ") (display (buscar-libro b16 "id" 101)) (newline)
(display "Por titulo 'hob' → ") (display (buscar-libro b16 "titulo" "hob")) (newline) (newline)

;; ================================================
;; 2) RF12 — libro-disponible?
;;    (sobre el estado actual del sistema)
;; ================================================
(display "=== LIBRO DISPONIBLE? (RF12) ===\n")
(display "'El Hobbit' (101) disponible? → ")
(display (libro-disponible? b16 101)) (newline)
(display "'1984' (102) disponible? → ")
(display (libro-disponible? b16 102)) (newline) (newline)

;; ==============================================================
;; 3) RF04 + RF15 + RF16 + RF17 — paquete fechas y multa
;;    (Creamos un préstamo aislado con RF04 para testear RF15–17)
;; ==============================================================
(display "=== FECHAS/MULTA (RF04+RF15+RF16+RF17) ===\n")
(define p-demo (crear-prestamo 999 1 101 "01/01" 3)) ; (ajusta firma si difiere)
(define venc-demo (obtener-fecha-vencimiento p-demo)) ; RF15
(define atras-demo (calcular-dias-retraso venc-demo "05/01")) ; RF16
(display "Vencimiento p-demo: ") (display venc-demo) (newline)
(display "Atraso al 05/01: ") (display atras-demo) (display " dia(s)\n") (newline)

;; ================================================
;; RF22 — renovar-prestamo (curried)
;; Firma usada: (((renovar-prestamo b) id-prestamo) dias-extra) fecha-actual -> Biblioteca
;; ================================================
(display "=== RENOVAR PRÉSTAMO (RF22) ===\n")
(define idp  ;; id del préstamo existente a renovar
  101001)    

;; Renovación válida (0 días extra, sin atraso)
(define bR ((((renovar-prestamo b16) idp) 0) (get-fecha b16)))
(display "Renovación (0 días extra) aplicada? ") (display (not (eq? bR b16))) (newline)

;; Rechazo por atraso (> 0): avanza 1 día y vuelve a intentar
(define bLate (procesar-dia bR))  ; RF26
(define bR2 ((((renovar-prestamo bLate) idp) 0) (get-fecha bLate)))
(display "Rechazo por atraso (bR2 = bLate): ") (display (eq? bR2 bLate)) (newline) (newline)


;; ================================================
;; 5) RF25 — historial-prestamos-sistema
;; ================================================
(display "=== HISTORIAL SISTEMA (RF25) ===\n")

(display (historial-prestamos-sistema b16))

(display "\n===== FIN DEL SCRIPT =====\n")
