#lang eopl
;Autores: Luis David Mendoza Manzano 2067621

#|
  Chequeador estático de tipos de TxLang-UV.

  Recorre el árbol de sintaxis abstracta antes de evaluar y asigna un tipo
  a cada expresión usando un ambiente de tipos y la tabla de declaraciones
  de registros, sin consultar el almacén. Si detecta una incompatibilidad,
  aborta con eopl:error indicando qué tipo esperaba y cuál encontró.
|#

(require "sintaxis.rkt")

;;; ==========================================================
;;; 1. TAD tipo-val (tipos internos del chequeador)
;;; ==========================================================

(define-datatype tipo-val tipo-val?
  (t-int)
  (t-float)
  (t-bool)
  (t-string)
  (t-char)
  (t-unit)
  (t-ref (interno tipo-val?))
  (t-proc (args (list-of tipo-val?)) (ret tipo-val?))
  (t-registro (nombre symbol?))
  ;; Tipo de abort(E): compatible con cualquier tipo esperado porque no regresa.
  (t-bottom))

(define unir-textos
  (lambda (sep textos)
    (cond ((null? textos) "")
          ((null? (cdr textos)) (car textos))
          (else (string-append (car textos) sep (unir-textos sep (cdr textos)))))))

(define tipo->texto
  (lambda (t)
    (cases tipo-val t
      (t-int () "int")
      (t-float () "float")
      (t-bool () "bool")
      (t-string () "string")
      (t-char () "char")
      (t-unit () "unit")
      (t-ref (interno) (string-append "ref(" (tipo->texto interno) ")"))
      (t-proc (args ret)
        (string-append "(" (unir-textos ", " (map tipo->texto args))
                       " -> " (tipo->texto ret) ")"))
      (t-registro (nombre) (symbol->string nombre))
      (t-bottom () "bottom"))))

(define t-bottom?
  (lambda (t)
    (cases tipo-val t
      (t-bottom () #t)
      (else #f))))

(define tipos-compatibles?
  (lambda (t1 t2)
    (cond ((or (t-bottom? t1) (t-bottom? t2)) #t)
          (else
           (cases tipo-val t1
             (t-int () (cases tipo-val t2 (t-int () #t) (else #f)))
             (t-float () (cases tipo-val t2 (t-float () #t) (else #f)))
             (t-bool () (cases tipo-val t2 (t-bool () #t) (else #f)))
             (t-string () (cases tipo-val t2 (t-string () #t) (else #f)))
             (t-char () (cases tipo-val t2 (t-char () #t) (else #f)))
             (t-unit () (cases tipo-val t2 (t-unit () #t) (else #f)))
             (t-ref (a)
               (cases tipo-val t2
                 (t-ref (b) (tipos-compatibles? a b))
                 (else #f)))
             (t-proc (as1 r1)
               (cases tipo-val t2
                 (t-proc (as2 r2)
                   (and (= (length as1) (length as2))
                        (todos-compatibles? as1 as2)
                        (tipos-compatibles? r1 r2)))
                 (else #f)))
             (t-registro (n1)
               (cases tipo-val t2
                 (t-registro (n2) (eqv? n1 n2))
                 (else #f)))
             (t-bottom () #t))))))

(define todos-compatibles?
  (lambda (l1 l2)
    (cond ((null? l1) #t)
          ((tipos-compatibles? (car l1) (car l2))
           (todos-compatibles? (cdr l1) (cdr l2)))
          (else #f))))

(define verificar-tipo!
  (lambda (quien esperado obtenido)
    (if (tipos-compatibles? esperado obtenido)
        'ok
        (eopl:error quien "se esperaba tipo ~a y se encontró ~a"
                    (tipo->texto esperado) (tipo->texto obtenido)))))

(define combinar-tipos!
  (lambda (quien t1 t2)
    (cond ((t-bottom? t1) t2)
          ((t-bottom? t2) t1)
          ((tipos-compatibles? t1 t2) t1)
          (else
           (eopl:error quien "se esperaba tipo ~a y se encontró ~a"
                       (tipo->texto t1) (tipo->texto t2))))))

;;; ==========================================================
;;; 2. TAD ambiente de tipos
;;; ==========================================================

(define-datatype amb-tipos amb-tipos?
  (amb-tipos-vacio)
  (amb-tipos-extendido
   (ids (list-of symbol?))
   (tipos (list-of tipo-val?))
   (resto amb-tipos?)))

(define aplicar-amb-tipos
  (lambda (amb id)
    (cases amb-tipos amb
      (amb-tipos-vacio ()
        (eopl:error 'chequear-tipos "identificador no ligado: ~s" id))
      (amb-tipos-extendido (ids tipos resto)
        (letrec ((buscar (lambda (is ts)
                           (cond ((null? is) (aplicar-amb-tipos resto id))
                                 ((eqv? (car is) id) (car ts))
                                 (else (buscar (cdr is) (cdr ts)))))))
          (buscar ids tipos))))))

;;; ==========================================================
;;; 3. Conversión de tipos sintácticos y tabla de registros
;;; ==========================================================

(define lista-tiene-duplicados?
  (lambda (lista)
    (cond ((null? lista) #f)
          ((memq (car lista) (cdr lista)) #t)
          (else (lista-tiene-duplicados? (cdr lista))))))

(define sintaxis->tipo-val
  (lambda (t nombres-reg)
    (cases tipo t
      (int-tipo () (t-int))
      (float-tipo () (t-float))
      (bool-tipo () (t-bool))
      (string-tipo () (t-string))
      (char-tipo () (t-char))
      (unit-tipo () (t-unit))
      (ref-tipo (interno) (t-ref (sintaxis->tipo-val interno nombres-reg)))
      (proc-tipo (args ret)
        (t-proc (map (lambda (a) (sintaxis->tipo-val a nombres-reg)) args)
                (sintaxis->tipo-val ret nombres-reg)))
      (registro-tipo (nombre)
        (if (memq nombre nombres-reg)
            (t-registro nombre)
            (eopl:error 'chequear-tipos "tipo de registro no declarado: ~s" nombre))))))

;; Devuelve una tabla ((nombre . ((campo . tipo-val) ...)) ...).
(define construir-tabla-tipos-registros
  (lambda (decls)
    (let ((nombres
           (map (lambda (d)
                  (cases decl-registro d
                    (una-decl-registro (nombre campos tipos) nombre)))
                decls)))
      (begin
        (if (lista-tiene-duplicados? nombres)
            (eopl:error 'chequear-tipos "hay declaraciones de registro duplicadas")
            'ok)
        (map (lambda (d)
               (cases decl-registro d
                 (una-decl-registro (nombre campos tipos)
                   (cond
                     ((null? campos)
                      (eopl:error 'chequear-tipos "el registro ~s debe declarar al menos un campo" nombre))
                     ((lista-tiene-duplicados? campos)
                      (eopl:error 'chequear-tipos "el registro ~s tiene campos duplicados" nombre))
                     (else
                      (cons nombre
                            (map (lambda (c t)
                                   (cons c (sintaxis->tipo-val t nombres)))
                                 campos tipos)))))))
             decls)))))

;;; ==========================================================
;;; 4. Chequeo de programa y expresiones
;;; ==========================================================

(define tipo-de-programa
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls cuerpo)
        (let* ((tabla-reg (construir-tabla-tipos-registros decls))
               (nombres-reg (map car tabla-reg)))
          (chequear-exp cuerpo (amb-tipos-vacio) tabla-reg nombres-reg))))))

(define chequear-programa
  (lambda (pgm)
    (begin
      (tipo-de-programa pgm)
      pgm)))

(define chequear-exp
  (lambda (exp amb tabla-reg nombres-reg)
    (cases expresion exp
      (entero-exp (n) (t-int))
      (flotante-exp (f) (t-float))
      (cadena-exp (s) (t-string))
      (caracter-exp (c) (t-char))
      (true-exp () (t-bool))
      (false-exp () (t-bool))
      (unit-exp () (t-unit))
      (var-exp (id) (aplicar-amb-tipos amb id))

      (let-exp (ids exps cuerpo)
        (let ((tipos-exps (map (lambda (e) (chequear-exp e amb tabla-reg nombres-reg)) exps)))
          (chequear-exp cuerpo
                        (amb-tipos-extendido ids tipos-exps amb)
                        tabla-reg nombres-reg)))

      (ref-exp (e)
        (let ((t (chequear-exp e amb tabla-reg nombres-reg)))
          (if (t-bottom? t) (t-bottom) (t-ref t))))

      (deref-exp (e)
        (let ((t (chequear-exp e amb tabla-reg nombres-reg)))
          (cases tipo-val t
            (t-ref (interno) interno)
            (t-bottom () (t-bottom))
            (else (eopl:error 'deref "se esperaba tipo ref(T) y se encontró ~a"
                              (tipo->texto t))))))

      (set-exp (destino valor-exp)
        (let ((td (chequear-exp destino amb tabla-reg nombres-reg))
              (tv (chequear-exp valor-exp amb tabla-reg nombres-reg)))
          (cases tipo-val td
            (t-ref (interno)
              (begin
                (verificar-tipo! 'set interno tv)
                (t-unit)))
            (t-bottom () (t-bottom))
            (else (eopl:error 'set "se esperaba tipo ref(T) y se encontró ~a"
                              (tipo->texto td))))))

      (begin-exp (primera resto)
        (letrec ((rec (lambda (es)
                        (let ((t (chequear-exp (car es) amb tabla-reg nombres-reg)))
                          (if (null? (cdr es))
                              t
                              (rec (cdr es)))))))
          (rec (cons primera resto))))

      (if-exp (prueba entonces pruebas-elif entonces-elif sino)
        (let ((todas-pruebas (cons prueba pruebas-elif))
              (todas-ramas (append (cons entonces entonces-elif) (list sino))))
          (begin
            (for-each (lambda (p)
                        (verificar-tipo! 'if (t-bool)
                                         (chequear-exp p amb tabla-reg nombres-reg)))
                      todas-pruebas)
            (let ((tipos-ramas (map (lambda (r) (chequear-exp r amb tabla-reg nombres-reg))
                                    todas-ramas)))
              (letrec ((combinar (lambda (acc ts)
                                   (if (null? ts)
                                       acc
                                       (combinar (combinar-tipos! 'if acc (car ts))
                                                 (cdr ts))))))
                (combinar (car tipos-ramas) (cdr tipos-ramas)))))))

      (while-exp (prueba cuerpo)
        (begin
          (verificar-tipo! 'while (t-bool) (chequear-exp prueba amb tabla-reg nombres-reg))
          (chequear-exp cuerpo amb tabla-reg nombres-reg)
          (t-unit)))

      (prim-exp (prim args)
        (chequear-primitiva prim
                            (map (lambda (e) (chequear-exp e amb tabla-reg nombres-reg)) args)))

      (proc-exp (ids tipos cuerpo)
        (let* ((ts-args (map (lambda (t) (sintaxis->tipo-val t nombres-reg)) tipos))
               (t-cuerpo (chequear-exp cuerpo
                                       (amb-tipos-extendido ids ts-args amb)
                                       tabla-reg nombres-reg)))
          (t-proc ts-args t-cuerpo)))

      (apply-exp (operador operandos)
        (let ((t-op (chequear-exp operador amb tabla-reg nombres-reg))
              (ts-args (map (lambda (e) (chequear-exp e amb tabla-reg nombres-reg)) operandos)))
          (cases tipo-val t-op
            (t-proc (ts-esperados t-ret)
              (if (= (length ts-esperados) (length ts-args))
                  (begin
                    (for-each (lambda (esp obt) (verificar-tipo! 'apply esp obt))
                              ts-esperados ts-args)
                    t-ret)
                  (eopl:error 'apply "el procedimiento espera ~s argumento(s) y recibió ~s"
                              (length ts-esperados) (length ts-args))))
            (t-bottom () (t-bottom))
            (else (eopl:error 'apply "se esperaba tipo de procedimiento y se encontró ~a"
                              (tipo->texto t-op))))))

      (letrec-exp (tipos-ret nombres idss tiposs cuerpos cuerpo)
        (let* ((ts-ret (map (lambda (t) (sintaxis->tipo-val t nombres-reg)) tipos-ret))
               (tss-args (map (lambda (ts)
                                (map (lambda (t) (sintaxis->tipo-val t nombres-reg)) ts))
                              tiposs))
               (ts-procs (map (lambda (args ret) (t-proc args ret)) tss-args ts-ret))
               (amb-rec (amb-tipos-extendido nombres ts-procs amb)))
          (begin
            (letrec ((chequear-defs
                      (lambda (is targs cs tret)
                        (if (null? is)
                            'ok
                            (let ((t-obtenido
                                   (chequear-exp (car cs)
                                                 (amb-tipos-extendido (car is) (car targs) amb-rec)
                                                 tabla-reg nombres-reg)))
                              (begin
                                (verificar-tipo! 'letrec (car tret) t-obtenido)
                                (chequear-defs (cdr is) (cdr targs) (cdr cs) (cdr tret))))))))
              (chequear-defs idss tss-args cuerpos ts-ret))
            (chequear-exp cuerpo amb-rec tabla-reg nombres-reg))))

      (atomic-exp (cuerpo id manejador)
        (let ((t-cuerpo (chequear-exp cuerpo amb tabla-reg nombres-reg))
              (t-manejador (chequear-exp manejador
                                         (amb-tipos-extendido (list id) (list (t-string)) amb)
                                         tabla-reg nombres-reg)))
          (combinar-tipos! 'atomic t-cuerpo t-manejador)))

      (abort-exp (e)
        (begin
          (verificar-tipo! 'abort (t-string) (chequear-exp e amb tabla-reg nombres-reg))
          (t-bottom)))

      (new-exp (nombre campos-dados exps)
        (let ((entrada (assq nombre tabla-reg)))
          (if (not entrada)
              (eopl:error 'new "registro no declarado: ~s" nombre)
              (let ((campos-tipos-decl (cdr entrada)))
                (begin
                  (if (lista-tiene-duplicados? campos-dados)
                      (eopl:error 'new "campos duplicados al construir el registro ~s" nombre)
                      'ok)
                  (let ((ts-dados (map (lambda (e) (chequear-exp e amb tabla-reg nombres-reg)) exps)))
                    (let ((pares-dados (map cons campos-dados ts-dados)))
                      (begin
                        ;; Verificar que no sobren campos y que cada tipo coincida.
                        (for-each
                         (lambda (par)
                           (let ((decl (assq (car par) campos-tipos-decl)))
                             (if (not decl)
                                 (eopl:error 'new "el campo ~s no pertenece al registro ~s"
                                             (car par) nombre)
                                 (verificar-tipo! 'new (cdr decl) (cdr par)))))
                         pares-dados)
                        ;; Verificar que no falten campos.
                        (for-each
                         (lambda (decl)
                           (if (not (assq (car decl) pares-dados))
                               (eopl:error 'new "falta el campo ~s al construir el registro ~s"
                                           (car decl) nombre)
                               'ok))
                         campos-tipos-decl)
                        (t-registro nombre)))))))))

      (field-exp (e campo)
        (let ((t (chequear-exp e amb tabla-reg nombres-reg)))
          (cases tipo-val t
            (t-registro (nombre)
              (let* ((entrada (assq nombre tabla-reg))
                     (campo-decl (and entrada (assq campo (cdr entrada)))))
                (if campo-decl
                    (cdr campo-decl)
                    (eopl:error 'field "el registro ~s no tiene el campo ~s" nombre campo))))
            (t-bottom () (t-bottom))
            (else (eopl:error 'field "se esperaba un registro y se encontró ~a"
                              (tipo->texto t)))))))))

;;; ==========================================================
;;; 5. Chequeo de primitivas
;;; ==========================================================

(define verificar-aridad-tipo!
  (lambda (nombre n ts)
    (if (= (length ts) n)
        'ok
        (eopl:error 'primitiva "~a espera ~s operando(s) y recibió ~s"
                    nombre n (length ts)))))

(define tipo-numerico?
  (lambda (t)
    (cases tipo-val t
      (t-int () #t)
      (t-float () #t)
      (t-bottom () #t)
      (else #f))))

(define chequear-par-numerico
  (lambda (nombre ts)
    (begin
      (verificar-aridad-tipo! nombre 2 ts)
      (let ((t1 (car ts))
            (t2 (cadr ts)))
        (cond
          ((not (tipo-numerico? t1))
           (eopl:error 'primitiva "~a esperaba int o float y se encontró ~a"
                       nombre (tipo->texto t1)))
          ((not (tipo-numerico? t2))
           (eopl:error 'primitiva "~a esperaba int o float y se encontró ~a"
                       nombre (tipo->texto t2)))
          (else (combinar-tipos! 'primitiva t1 t2)))))))

(define chequear-primitiva
  (lambda (prim ts)
    (cases primitiva prim
      (suma-prim () (chequear-par-numerico "+" ts))
      (resta-prim () (chequear-par-numerico "-" ts))
      (mult-prim () (chequear-par-numerico "*" ts))
      (div-prim () (chequear-par-numerico "/" ts))
      (mod-prim ()
        (begin
          (verificar-aridad-tipo! "%" 2 ts)
          (verificar-tipo! '% (t-int) (car ts))
          (verificar-tipo! '% (t-int) (cadr ts))
          (t-int)))
      (mayor-prim () (begin (chequear-par-numerico ">" ts) (t-bool)))
      (menor-prim () (begin (chequear-par-numerico "<" ts) (t-bool)))
      (mayor-igual-prim () (begin (chequear-par-numerico ">=" ts) (t-bool)))
      (menor-igual-prim () (begin (chequear-par-numerico "<=" ts) (t-bool)))
      (igual-prim ()
        (begin
          (verificar-aridad-tipo! "==" 2 ts)
          (combinar-tipos! '== (car ts) (cadr ts))
          (t-bool)))
      (distinto-prim ()
        (begin
          (verificar-aridad-tipo! "!=" 2 ts)
          (combinar-tipos! '!= (car ts) (cadr ts))
          (t-bool)))
      (and-prim ()
        (begin
          (verificar-aridad-tipo! "and" 2 ts)
          (verificar-tipo! 'and (t-bool) (car ts))
          (verificar-tipo! 'and (t-bool) (cadr ts))
          (t-bool)))
      (or-prim ()
        (begin
          (verificar-aridad-tipo! "or" 2 ts)
          (verificar-tipo! 'or (t-bool) (car ts))
          (verificar-tipo! 'or (t-bool) (cadr ts))
          (t-bool)))
      (not-prim ()
        (begin
          (verificar-aridad-tipo! "not" 1 ts)
          (verificar-tipo! 'not (t-bool) (car ts))
          (t-bool)))
      (concat-prim ()
        (begin
          (verificar-aridad-tipo! "concat" 2 ts)
          (verificar-tipo! 'concat (t-string) (car ts))
          (verificar-tipo! 'concat (t-string) (cadr ts))
          (t-string)))
      (length-prim ()
        (begin
          (verificar-aridad-tipo! "length" 1 ts)
          (verificar-tipo! 'length (t-string) (car ts))
          (t-int)))
      (to-string-prim ()
        (begin
          (verificar-aridad-tipo! "to-string" 1 ts)
          (cases tipo-val (car ts)
            (t-proc (a r)
              (eopl:error 'to-string "se esperaba un tipo convertible a string y se encontró ~a"
                          (tipo->texto (car ts))))
            (t-registro (n)
              (eopl:error 'to-string "se esperaba un tipo convertible a string y se encontró ~a"
                          (tipo->texto (car ts))))
            (else (t-string)))))
      (to-number-prim ()
        (begin
          (verificar-aridad-tipo! "to-number" 1 ts)
          (verificar-tipo! 'to-number (t-string) (car ts))
          (t-float)))
      (print-prim ()
        (begin
          (verificar-aridad-tipo! "print" 1 ts)
          (t-unit))))))

(provide (all-defined-out))
