#lang eopl
;Autores: Luis David Mendoza Manzano 2067621

#|
  Fachada del interpretador de TxLang-UV.
  Proyecto final del curso Fundamentos de Interpretación y Compilación de
  Lenguajes de Programación, Universidad del Valle.

  Reúne los ocho módulos de src/ y los vuelve a exportar para que las
  baterías de pruebas (pruebas-txlang.rkt y ejemplos-anexo.rkt) solo
  requieran este archivo.
|#

(require "src/sintaxis.rkt")
(require "src/unparse.rkt")
(require "src/valores.rkt")
(require "src/ambiente.rkt")
(require "src/almacen.rkt")
(require "src/tipos.rkt")
(require "src/interprete.rkt")
(require "src/interfaz.rkt")

(provide (all-from-out "src/sintaxis.rkt")
         (all-from-out "src/unparse.rkt")
         (all-from-out "src/valores.rkt")
         (all-from-out "src/ambiente.rkt")
         (all-from-out "src/almacen.rkt")
         (all-from-out "src/tipos.rkt")
         (all-from-out "src/interprete.rkt")
         (all-from-out "src/interfaz.rkt"))
