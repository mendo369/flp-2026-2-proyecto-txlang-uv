#lang eopl
;Autores: Luis David Mendoza Manzano 2067621

#|
  TAD almacén y pila de transacciones: celdas que se reservan con ref, se
  leen con deref y se escriben con set, más el soporte transaccional para
  bloques atomic anidables.

  Interfaz del almacén
    inicializar-almacen!         deja el almacén y la pila de transacciones vacíos
    nueva-ref! v                 reserva una celda con el valor v y devuelve su referencia
    leer-ref r                   contenido de la celda r
    escribir-ref! r v            escribe v en la celda r (registrando si hay transacción)
    tamano-almacen               cantidad de celdas reservadas actualmente

  Interfaz de transacciones
    abrir-transaccion!           abre un marco nuevo en la pila de transacciones
    confirmar-transaccion!       confirma la transacción actual (propaga al padre si existe)
    revertir-transaccion!        revierte escrituras en orden inverso y descarta celdas nuevas
    en-transaccion?              #t si hay al menos una transacción abierta

  Una referencia es la posición de la celda en un vector que crece al doble
  cuando se llena. Cada marco de la pila de transacciones guarda:
    (list tamano-inicial registro)
  donde tamano-inicial es siguiente-ref al entrar al bloque y registro es una
  lista de pares (ref . valor-anterior) en orden inverso cronológico, guardando
  únicamente el valor previo a la primera escritura sobre cada celda preexistente.

  Este módulo no necesita conocer qué guarda cada celda, por lo que no
  depende de valores.rkt.
|#

(define capacidad-inicial 16)

(define the-store 'almacen-sin-inicializar)
(define siguiente-ref 0)
(define pila-tx '())

(define inicializar-almacen!
  (lambda ()
    (begin
      (set! the-store (make-vector capacidad-inicial 0))
      (set! siguiente-ref 0)
      (set! pila-tx '()))))

(define tamano-almacen
  (lambda () siguiente-ref))

(define en-transaccion?
  (lambda () (not (null? pila-tx))))

;; Duplica la capacidad del vector conservando el contenido.
(define crecer-almacen!
  (lambda ()
    (let* ((viejo the-store)
           (nuevo (make-vector (* 2 (vector-length viejo)) 0)))
      (letrec ((copiar (lambda (i)
                         (if (< i (vector-length viejo))
                             (begin (vector-set! nuevo i (vector-ref viejo i))
                                    (copiar (+ i 1)))
                             'listo))))
        (begin (copiar 0)
               (set! the-store nuevo))))))

(define nueva-ref!
  (lambda (v)
    (begin
      (if (= siguiente-ref (vector-length the-store))
          (crecer-almacen!)
          'sin-cambio)
      (let ((r siguiente-ref))
        (begin
          (vector-set! the-store r v)
          (set! siguiente-ref (+ siguiente-ref 1))
          r)))))

(define verificar-ref
  (lambda (quien r)
    (if (and (integer? r) (>= r 0) (< r siguiente-ref))
        r
        (eopl:error quien "referencia inválida: ~s" r))))

(define leer-ref
  (lambda (r)
    (begin
      (verificar-ref 'leer-ref r)
      (vector-ref the-store r))))

;; Registra el valor anterior de la celda r en la transacción actual, siempre
;; que r existiera antes de abrirla y aún no haya sido registrada en ella.
(define registrar-escritura!
  (lambda (r valor-anterior)
    (if (null? pila-tx)
        'sin-transaccion
        (let* ((marco (car pila-tx))
               (tam-ini (car marco))
               (reg (cadr marco)))
          (if (and (< r tam-ini) (not (assv r reg)))
              (set! pila-tx
                    (cons (list tam-ini (cons (cons r valor-anterior) reg))
                          (cdr pila-tx)))
              'ya-registrada)))))

(define escribir-ref!
  (lambda (r v)
    (begin
      (verificar-ref 'escribir-ref! r)
      (registrar-escritura! r (vector-ref the-store r))
      (vector-set! the-store r v))))

;;; ==========================================================
;;; Pila de transacciones
;;; ==========================================================

(define abrir-transaccion!
  (lambda ()
    (set! pila-tx (cons (list siguiente-ref '()) pila-tx))))

;; Propaga al registro de la transacción padre las entradas de una transacción
;; hija que se confirma, preservando el valor que cada celda tenía antes de la
;; primera modificación dentro del padre.
(define propagar-al-padre
  (lambda (entradas-cronologicas tam-padre reg-padre)
    (if (null? entradas-cronologicas)
        reg-padre
        (let* ((par (car entradas-cronologicas))
               (r (car par)))
          (if (and (< r tam-padre) (not (assv r reg-padre)))
              (propagar-al-padre (cdr entradas-cronologicas)
                                 tam-padre
                                 (cons par reg-padre))
              (propagar-al-padre (cdr entradas-cronologicas)
                                 tam-padre
                                 reg-padre))))))

(define confirmar-transaccion!
  (lambda ()
    (if (null? pila-tx)
        (eopl:error 'confirmar-transaccion! "no hay ninguna transacción abierta")
        (let ((hija (car pila-tx))
              (resto (cdr pila-tx)))
          (if (null? resto)
              (set! pila-tx '())
              (let* ((padre (car resto))
                     (tam-padre (car padre))
                     (reg-padre (cadr padre))
                     (nuevo-reg (propagar-al-padre (reverse (cadr hija))
                                                   tam-padre
                                                   reg-padre)))
                (set! pila-tx (cons (list tam-padre nuevo-reg) (cdr resto)))))))))

;; Limpia las posiciones descartadas al revertir celdas creadas dentro del bloque.
(define limpiar-celdas-desde!
  (lambda (desde hasta)
    (if (< desde hasta)
        (begin
          (vector-set! the-store desde 0)
          (limpiar-celdas-desde! (+ desde 1) hasta))
        'listo)))

(define revertir-transaccion!
  (lambda ()
    (if (null? pila-tx)
        (eopl:error 'revertir-transaccion! "no hay ninguna transacción abierta")
        (let* ((marco (car pila-tx))
               (tam-ini (car marco))
               (reg (cadr marco)))
          (begin
            (set! pila-tx (cdr pila-tx))
            ;; reg está en orden inverso al de las escrituras: se restaura de cabeza a cola.
            (letrec ((restaurar (lambda (pares)
                                  (if (null? pares)
                                      'listo
                                      (begin
                                        (vector-set! the-store (caar pares) (cdar pares))
                                        (restaurar (cdr pares)))))))
              (restaurar reg))
            (limpiar-celdas-desde! tam-ini siguiente-ref)
            (set! siguiente-ref tam-ini))))))

(provide (all-defined-out))
