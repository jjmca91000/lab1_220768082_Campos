#lang scheme
(provide

crear-usuario
crear-libro
crear-prestamo
crear-biblioteca
calcular-multa
debe-suspenderse?
devolver-libro
agregar-libro
registrar-usuario
obtener-usuario
buscar-libro
get-libro-id
get-fecha
libro-disponible?
usuario-suspendido?
obtener-deuda
obtener-fecha-vencimiento
calcular-dias-retraso
tomar-prestamo
suspender-usuario
renovar-prestamo
pagar-deuda
historial-prestamos-usuario
historial-prestamos-sistema
procesar-dia
) 
(require "TDA_Prestamos_22076808_CamposAlfaro.rkt")
(require "TDA_Libro_22076808_CamposAlfaro.rkt")
(require "TDA_Usuario_22076808_CamposAlfaro.rkt")

;__________________ DEFINICIONES______________________

;.........Constructores.........
(define (crear-biblioteca libros usuarios prestamos max-libros dias-max tasa-multa limite-deuda dias-retraso fecha-inicial) ;RF05
  ;DOM= Lista(Libro) × Lista(Usuario) × Lista(Prestamo) × int × int × int × int × int × string × string ;REC= Biblioteca ;DESC= Crea un tipo de dato que representa una biblioteca con su configuracion, el ultimo dato representa la fecha actual
  (list libros usuarios prestamos max-libros dias-max tasa-multa limite-deuda dias-retraso fecha-inicial fecha-inicial)) 

;.........Selectores.........
(define (libros biblioteca)
  ;DOM= biblioteca ;REC= Lista(Libros) ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref biblioteca 0))

(define (usuarios biblioteca)
  ;DOM= biblioteca ;REC= Lista(Usuarios) ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref biblioteca 1))

(define (prestamos biblioteca)
  ;DOM= biblioteca ;REC= Lista(Prestamos) ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref biblioteca 2))

(define (max-libros biblioteca)
  ;DOM= biblioteca ;REC= int ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref biblioteca 3))

(define (dias-max biblioteca)
  ;DOM= biblioteca ;REC= int ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref biblioteca 4))

(define (tasa-multa biblioteca)
  ;DOM= biblioteca ;REC= int ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref biblioteca 5))

(define (limite-deuda biblioteca)
  ;DOM= biblioteca ;REC= int ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref biblioteca 6))

(define (dias-retraso biblioteca)
  ;DOM= biblioteca ;REC= int ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref biblioteca 7))

(define (fecha-inicial biblioteca)
  ;DOM= biblioteca ;REC= string ;DESC= Selector para obtener informacion clave del TDA.
  (list-ref biblioteca 8))

(define (get-fecha biblioteca) ;RF11
  ;DOM= Biblioteca ;REC= string ;DESC= Retorna la fecha actual del sistema.
  (list-ref biblioteca 9))

(define (obtener-usuario biblioteca id) ;RF08
  ;DOM= Biblioteca × int ;REC= Usuario/NULL ;DESC= Busca usuario dentro de una biblioteca mediante su id, "filter" retorna null si no se encuentra
  (car (filter (lambda (x) (= id (obtener-id x))) (usuarios biblioteca))))

(define (buscar-libro biblioteca criterio valor) ;RF09
 ;DOM= Biblioteca × string × (string/int) ;REC= Libro/NULL ;DESC= Busca por id/título/autor; parcial e insensible en strings, exacta en id.
  (define (find-books biblioteca criterio valor)
  (cond [(equal? (string-downcase criterio) "id")
          (filter (lambda (x) (= valor (get-libro-id x))) (libros biblioteca))]
        [(equal? (string-downcase criterio) "autor")
          (filter (lambda (x) (in-string? (autor x) (string-downcase valor))) (libros biblioteca))]
        [(equal? (string-downcase criterio) "titulo")
          (filter (lambda (x) (in-string? (titulo x) (string-downcase valor))) (libros biblioteca))]))
  (if (null? (find-books biblioteca criterio valor))
      '()
      (car (find-books biblioteca criterio valor))))

(define (get-prestamos-bylibro prestamos id-libro)
  ;DOM= Lista(Prestamos) × int ;REC= Prestamo ;DESC= Busca un prestamo por id de libro en lista prestamos.
  (car (filter (lambda (x) (and (= id-libro (get-id-libro-prestamo x)) (prestamo-activo? x))) prestamos)))

(define (get-prestamos-byusuario prestamos id-usuario)
  ;DOM= Lista(Prestamos) × int ;REC= Lista(Prestamos) ;DESC= encuentra una lista de prestamos activos por id de usuario en lista prestamos.
  (filter (lambda (x) (and (= id-usuario (get-id-usuario-prestamo x)) (prestamo-activo? x))) prestamos))

(define (get-prestamo-byid prestamos id-prestamo)
  ;DOM= Lista(Prestamos) × int ;REC= Lista(Prestamos) ;DESC= encuentra una lista de prestamos activos por id de prestamo en lista prestamos.
  (filter (lambda (x) (and (= id-prestamo (get-id-prestamo x)) (prestamo-activo? x))) prestamos))

;.........Modificadores.........

;FUNCIONES GENERALES
(define (store-end lst element)
  ;DOM= Lista × TDA ;REC= Lista ;DESC= Almacena al final de una lista un TDA utilizando recursion natural encapsulando los datos del usuario en una lista.
  (if (null? lst)
      (list element)
      (cons (car lst) (store-end (cdr lst) element))))

(define (cambiar-fecha-actual biblioteca fecha-actual)
  (list (libros biblioteca) (usuarios biblioteca) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca) fecha-actual))

;FUNCIONES PARA MODIFICAR LIBROS
(define (agregar-libro biblioteca libro) ;RF06
  ;DOM= Biblioteca × Libro ;REC= Biblioteca ;DESC= Si no se encuentra un libro en la biblioteca (usando la funcion propia id-find?) se crea una biblioteca identica pero metiendo el libro en el inicio de la lista (si se encuentra no se hace) esto con el fin de modificar la lista de libros en una biblioteca.
  (if (not (id-find? (libros biblioteca) (car libro)))
     (crear-biblioteca (store-end (libros biblioteca) libro) (usuarios biblioteca) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca))  
     biblioteca))

(define (eliminar-libro booklst bookid)
  ;DOM= Lista(Libros) × int ;REC= Lista(Libros) ;DESC= Elimina un usuario por id de la lista de Libros. 
  (filter (lambda (x) (not (= bookid (get-libro-id x)))) booklst))

(define (prestar-libro booklst libro)
  ;DOM= Lista(Libros) × libro ;REC= Lista(Libros) ;DESC= Funcion propia que crea una nueva lista con el libro no disponible
  (store-end (eliminar-libro booklst (get-libro-id libro)) (list (get-libro-id libro) (titulo libro) (autor libro) #f)))

(define (disponibiliza-libro booklst libro)
  ;DOM= Lista(Libros) × libro ;REC= Lista(Libros) ;DESC= Funcion propia que crea una nueva lista con el libro disponible.
  (store-end (eliminar-libro booklst (get-libro-id libro)) (list (get-libro-id libro) (titulo libro) (autor libro) #t)))

;FUNCIONES PARA MODIFICAR USUARIOS
(define (registrar-usuario biblioteca usuario) ;RF07
  ;DOM= Biblioteca × Usuario ;REC= Biblioteca ;DESC= Registra usuario al final si ID no existe.
  (if (not (id-find? (list-ref biblioteca 1) (car usuario)))
     (crear-biblioteca (libros biblioteca) (store-end (usuarios biblioteca) usuario) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca))  
     biblioteca))

(define (eliminar-usuario userlst userid)
  ;DOM= Lista(Usuarios) × int ;REC= Lista(Usuarios) ;DESC= Elimina un usuario por id de la lista de Usuarios. 
  (filter (lambda (x) (not (= userid (obtener-id x)))) userlst))

(define (suspender-usuario biblioteca id-usuario);RF21
  ;DOM= lista(Usuarios) × int ;REC= Lista(Usuarios) ;DESC= a partir de una lista devuelve la misma lista pero con el usuario del id suspendido y.
  (if (not (usuario-suspendido? (obtener-usuario biblioteca id-usuario)))
      (crear-biblioteca (libros biblioteca) (store-end (eliminar-usuario (usuarios biblioteca) id-usuario) (list id-usuario (obtener-nombre (obtener-usuario biblioteca id-usuario)) (obtener-deuda (obtener-usuario biblioteca id-usuario)) #t)) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca))
      biblioteca))

(define (pagar-deuda biblioteca id-usuario monto) ;RF23
  ;DOM= Biblioteca × int × int ;REC= Biblioteca ;DESC= Reduce deuda; reactiva solo si deuda=0 y sin atrasos.
  (let ([usuario (obtener-usuario biblioteca id-usuario)])
    (if (and (<= (- (obtener-deuda usuario) monto) 0) (null? (filter (lambda (x) (if (< 0 (calcular-dias-retraso (obtener-fecha-vencimiento x) (get-fecha biblioteca))) #t #f)) (get-prestamos-byusuario (prestamos biblioteca) id-usuario)))) 
          (crear-biblioteca (libros biblioteca) (store-end (eliminar-usuario (usuarios biblioteca) id-usuario) (list id-usuario (obtener-nombre usuario) 0 #f)) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca))  
          (crear-biblioteca (libros biblioteca) (store-end (eliminar-usuario (usuarios biblioteca) id-usuario) (list id-usuario (obtener-nombre usuario) (- (obtener-deuda usuario) monto) #t)) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca)))))
  
;FUNCIONES PARA MODIFICAR PRESTAMOS
(define (tomar-prestamo biblioteca id-usuario id-libro dias-solicitados fecha-actual);RF18
  ;DOM= Biblioteca × int × int × int × string ;REC= Biblioteca ;DESC= Otorga préstamo si pasa todas las validaciones.
  (if (and (libro-disponible? biblioteca id-libro) (not (usuario-suspendido? (obtener-usuario biblioteca id-usuario))) (< (length (get-prestamos-byusuario (prestamos biblioteca) id-usuario)) (max-libros biblioteca)) (<= dias-solicitados (dias-max biblioteca)) (< (obtener-deuda (obtener-usuario biblioteca id-usuario)) (limite-deuda biblioteca)))
      (crear-biblioteca (prestar-libro (libros biblioteca) (buscar-libro biblioteca "id" id-libro)) (usuarios biblioteca) (store-end (prestamos biblioteca) (crear-prestamo (tomar-id (prestamos biblioteca)) id-usuario id-libro fecha-actual dias-solicitados)) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca))
      biblioteca))

(define (actualiza-deuda biblioteca id-usuario id-libro fecha-actual)
  ;DOM= Biblioteca × int × int × string ;REC= Biblioteca ;DESC= Funcion que "Modifica" la biblioteca y actualiza la deuda del id-usuario del id-libro calculado con une fecha
  (crear-biblioteca (libros biblioteca) (store-end (eliminar-usuario (usuarios biblioteca) id-usuario) (list id-usuario (obtener-nombre (obtener-usuario biblioteca id-usuario)) (+ (calcular-multa (get-prestamos-bylibro (prestamos biblioteca) id-libro) fecha-actual (tasa-multa biblioteca)) (obtener-deuda (obtener-usuario biblioteca id-usuario))) (usuario-suspendido? (obtener-usuario biblioteca id-usuario)))) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca)))

(define (devolver-libro biblioteca id-usuario id-libro fecha-actual) ;RF19
  ;DOM= Biblioteca × int × int × string ;REC= Biblioteca ;DESC= Devuelve libro, calcula multa y actualiza deuda/estado.
  (if (< (limite-deuda biblioteca) ((lambda (x) (+ (calcular-multa (get-prestamos-bylibro (prestamos biblioteca) id-libro) fecha-actual (tasa-multa biblioteca)) x)) (obtener-deuda (obtener-usuario biblioteca id-usuario))))
      (actualiza-deuda (suspender-usuario (crear-biblioteca (disponibiliza-libro (libros biblioteca) (buscar-libro biblioteca "id" id-libro)) (usuarios biblioteca) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca)) id-usuario) id-usuario id-libro fecha-actual)
      (actualiza-deuda (crear-biblioteca (disponibiliza-libro (libros biblioteca) (buscar-libro biblioteca "id" id-libro)) (usuarios biblioteca) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca)) id-usuario id-libro fecha-actual)))

(define (eliminar-prestamo prestamos id-prestamo)
   ;DOM= Lista(Prestamos) × int ;REC= Lista(Prestamos) ;DESC= Elimina un prestamo por id de la lista de prestamos. 
  (filter (lambda (x) (not (= id-prestamo (get-id-prestamo x)))) prestamos))

(define (renovar-prestamo biblioteca) (lambda (id-prestamo) (lambda (dias-extra) (lambda (fecha-actual) ;RF22
  ;DOM= Biblioteca × int × int × string ;REC= Biblioteca ;DESC= Renueva préstamo (usa currificación y valida sin atraso).
  (let ([prestamo (get-prestamo-byid (prestamos biblioteca) id-prestamo)])
  (if (or (not (prestamo-existe? id-prestamo (prestamos biblioteca))) (usuario-suspendido? (obtener-usuario biblioteca (get-id-usuario-prestamo prestamo))) (not (= (calcular-dias-retraso (obtener-fecha-vencimiento prestamo) fecha-actual) 0)) (> (+ dias-extra (get-dias-solicitados-prestamo prestamo)) (dias-max biblioteca)))
    biblioteca
    (crear-biblioteca (libros biblioteca) (usuarios biblioteca) (store-end (eliminar-prestamo (prestamos biblioteca) id-prestamo) (crear-prestamo id-prestamo (get-id-usuario-prestamo prestamo) (get-id-libro-prestamo prestamo) fecha-actual (+ dias-extra (get-dias-solicitados-prestamo prestamo)))) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca) (get-fecha biblioteca))))))))

                     
;.........Pertenencia.........
(define (libro-disponible? biblioteca id-libro) ;RF12
  ;DOM= Biblioteca × int ;REC= boolean ;DESC= #t si existe y no está prestado.
  (if (eq? (buscar-libro biblioteca "id" id-libro) '())
      #f
      (list-ref (buscar-libro biblioteca "id" id-libro) 3)))

(define (debe-suspenderse? biblioteca id-usuario fecha-actual) ;RF20
  ;DOM= Biblioteca × int × string ;REC= boolean ;DESC= #t si deuda > límite o retraso > máximo permitido.
  (if (null? (filter (lambda (x) (eq? x #t)) (map (lambda (x) (if (or (< (limite-deuda biblioteca) (+ (calcular-multa x fecha-actual (tasa-multa biblioteca)) (obtener-deuda (obtener-usuario biblioteca id-usuario)))) (> (calcular-dias-retraso (obtener-fecha-vencimiento x) fecha-actual) (dias-retraso biblioteca))) #t #f)) (get-prestamos-byusuario (prestamos biblioteca) id-usuario))))
      #t
      #f))
           
(define (id-find? lst id)
  ;DOM= Lista × int ;REC= booleano ;DESC= Funcion propia que tiene por recorrido un booleano en la cual para retornarlo filtra dentro de una lista de libros todos los libros que se encuentren con el mismo identificador.
  (if (not(eq? (filter (lambda (x) (= id (car x))) lst) '()))
      #t
      #f))

(define (prestamo-existe? id-prestamo prestamos)
  ;DOM= int × Lista(Prestamos) ;REC= booleano ;DESC= Funcion propia que revisa si ya existe un prestamo con el mismo id en una lista de prestamos y retorna un Booleano.
    (if (null? (filter (lambda (x) (= id-prestamo (car x))) prestamos))
      #f
      #t))

;.........Otros.........
(define (tomar-id lst)
  ;DOM= Lista ;REC= int ;DESC= Funcion propia que genera un id que este disponible en la lista dada usando recursion por fuerza bruta
  (define (recTomar-id lst i)
    (if (not (id-find? lst i))
        i
        (recTomar-id lst (+ i 1))))
    (recTomar-id lst 0))

(define (todos-prestamos-usuario prestamos id-usuario) 
  ;DOM= prestamos X id-usuario ;REC= prestamo ;DESC= encuentra una lista de prestamos por id de usuario en lista prestamos.
  (filter (lambda (x) (= id-usuario (get-id-usuario-prestamo x))) prestamos))

(define (historial lista)
  ;DOM= Lista ;REC= string ;DESC= Convierte en historial la lista de listas con la que llames a la funcion
  (apply string-append (map (lambda (x) (string-append (list->string (apply append (map (lambda (y) (cond [(eq? (list-ref x 3) y) (append (string->list y) (string->list " "))] [(eq? (list-ref x 5) y) (if (eq? y #t) (string->list "Activo") (string->list "Inactivo"))] [else (append (string->list (number->string y)) (string->list " "))])) x))) "\n")) lista)))

(define (historial-prestamos-usuario biblioteca id-usuario) ;RF24
  ;DOM= Biblioteca × int ;REC= string ;DESC= Formatea historial del usuario (id, libro, fechas, estado).
  (if (or (not (id-find? (usuarios biblioteca) id-usuario)) (null? (todos-prestamos-usuario (prestamos biblioteca) id-usuario)))
      ""
      (historial (todos-prestamos-usuario (prestamos biblioteca) id-usuario))))
        
(define (historial-prestamos-sistema biblioteca) ;RF25
  ;DOM= Biblioteca ;REC= string ;DESC= Formatea todos los préstamos (id, usuario, libro, fecha, días, estado).
  (historial (prestamos biblioteca)))

(define (procesar-dia biblioteca) ;RF26
;DOM= Biblioteca ;REC= Biblioteca ;DESC= Avanza fecha +1 día (30→01/mes sig.) y procesa estados/multas.
(let ([fecha-actual (recursiveExpirationDate (get-fecha biblioteca) 1)])
  (cambiar-fecha-actual (crear-biblioteca (libros biblioteca) (map (lambda (x) (if (debe-suspenderse? biblioteca (obtener-id x) fecha-actual) (marcar-suspendido x) x)) (usuarios biblioteca)) (prestamos biblioteca) (max-libros biblioteca) (dias-max biblioteca) (tasa-multa biblioteca) (limite-deuda biblioteca) (dias-retraso biblioteca) (fecha-inicial biblioteca)) fecha-actual))) 
