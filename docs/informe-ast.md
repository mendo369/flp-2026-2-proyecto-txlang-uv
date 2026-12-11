# Informe de AST — Proyecto final: TxLang-UV

**Curso:** Fundamentos de Interpretación y Compilación de Lenguajes de Programación — Universidad del Valle, Sede Tuluá.

**Integrantes del grupo:**

| Nombre | Código | Correo institucional |
|--------|--------|----------------------|
| Luis David Mendoza Manzano | 2067621 | mendoza.luis@correounivalle.edu.co |

---

## 1. Gramática considerada

A continuación se presenta la gramática BNF de **TxLang-UV** junto con los nombres exactos de los constructores generados por SLLGEN en `src/sintaxis.rkt`:

```bnf
<programa> ::= { <decl-registro> }* <expresion>
               un-programa(decls, cuerpo)

<decl-registro> ::= "record" <identificador> "{" { <identificador> ":" <tipo> }+(,) "}"
                    una-decl-registro(nombre, campos, tipos)

<tipo> ::= "int"                                  int-tipo()
       ::= "float"                                float-tipo()
       ::= "bool"                                 bool-tipo()
       ::= "string"                               string-tipo()
       ::= "char"                                 char-tipo()
       ::= "unit"                                 unit-tipo()
       ::= "ref" "(" <tipo> ")"                   ref-tipo(interno)
       ::= "(" { <tipo> }*(,) "->" <tipo> ")"     proc-tipo(args, ret)
       ::= <identificador>                        registro-tipo(nombre)

<expresion> ::= <numero>                          entero-exp(n)
            ::= <flotante>                        flotante-exp(f)
            ::= <cadena>                          cadena-exp(lexema)
            ::= <caracter>                        caracter-exp(lexema)
            ::= "true"                            true-exp()
            ::= "false"                           false-exp()
            ::= "unit"                            unit-exp()
            ::= <identificador>                   var-exp(id)
            ::= "let" { <id> "=" <exp> }+(,) "in" <exp> "end"
                let-exp(ids, exps, cuerpo)
            ::= "ref" "(" <exp> ")"               ref-exp(e)
            ::= "deref" "(" <exp> ")"             deref-exp(e)
            ::= "set" <exp> ":=" <exp>            set-exp(destino, valor)
            ::= "begin" <exp> { ";" <exp> }* "end"
                begin-exp(primera, resto)
            ::= "if" <exp> "then" <exp> { "elif" <exp> "then" <exp> }* "else" <exp> "end"
                if-exp(prueba, entonces, pruebas-elif, entonces-elif, sino)
            ::= "while" <exp> "do" <exp> "end"    while-exp(prueba, cuerpo)
            ::= <primitiva> "(" { <exp> }+(,) ")" prim-exp(prim, args)
            ::= "proc" "(" { <id> ":" <tipo> }*(,) ")" <exp> "end"
                proc-exp(ids, tipos, cuerpo)
            ::= "apply" <exp> "(" { <exp> }*(,) ")"
                apply-exp(operador, operandos)
            ::= "letrec" { <tipo> <id> "(" { <id> ":" <tipo> }*(,) ")" "=" <exp> }+ "in" <exp> "end"
                letrec-exp(tipos-ret, nombres, idss, tiposs, cuerpos, cuerpo)
            ::= "atomic" <exp> "onfail" "(" <id> ")" <exp> "end"
                atomic-exp(cuerpo, id, manejador)
            ::= "abort" "(" <exp> ")"             abort-exp(e)
            ::= "new" <id> "{" { <id> "=" <exp> }+(,) "}"
                new-exp(nombre, campos, exps)
            ::= "field" "(" <exp> "," <id> ")"    field-exp(e, campo)

<primitiva> ::= "+" suma-prim | "-" resta-prim | "*" mult-prim | "/" div-prim | "%" mod-prim
            ::= ">" mayor-prim | "<" menor-prim | ">=" mayor-igual-prim | "<=" menor-igual-prim
            ::= "==" igual-prim | "!=" distinto-prim
            ::= "and" and-prim | "or" or-prim | "not" not-prim
            ::= "concat" concat-prim | "length" length-prim
            ::= "to-string" to-string-prim | "to-number" to-number-prim | "print" print-prim
```

---

## 2. Ejemplos de AST

### 2.1 Literales, primitivas y `let`

#### Ejemplo 1 — Expresión aritmética anidada

**Expresión concreta:**

```text
-(10, *(2, 3))
```

**AST:**

```mermaid
graph TD
  P["un-programa (decls: [])"] --> E1["prim-exp"]
  E1 --> OP1["resta-prim"]
  E1 --> A1["entero-exp (10)"]
  E1 --> E2["prim-exp"]
  E2 --> OP2["mult-prim"]
  E2 --> A2["entero-exp (2)"]
  E2 --> A3["entero-exp (3)"]
```

**Explicación:** `un-programa` envuelve sin declaraciones de registro un `prim-exp` de resta cuyo segundo operando es otro `prim-exp` de multiplicación con dos literales enteros.

---

#### Ejemplo 2 — Primitiva de cadenas y conversión

**Expresión concreta:**

```text
concat("n=", to-string(7))
```

**AST:**

```mermaid
graph TD
  P["un-programa (decls: [])"] --> E1["prim-exp"]
  E1 --> OP1["concat-prim"]
  E1 --> S1["cadena-exp ('n=')"]
  E1 --> E2["prim-exp"]
  E2 --> OP2["to-string-prim"]
  E2 --> N1["entero-exp (7)"]
```

**Explicación:** La primitiva `concat-prim` recibe un literal de cadena y una subexpresión `prim-exp` que aplica `to-string-prim` sobre `entero-exp(7)`.

---

#### Ejemplo 3 — Ligaduras simultáneas con `let`

**Expresión concreta:**

```text
let a = 1, b = 2 in +(a, b) end
```

**AST:**

```mermaid
graph TD
  P["un-programa (decls: [])"] --> L["let-exp"]
  L --> ID1["id: a"]
  L --> EX1["entero-exp (1)"]
  L --> ID2["id: b"]
  L --> EX2["entero-exp (2)"]
  L --> C["prim-exp"]
  C --> OP["suma-prim"]
  C --> V1["var-exp (a)"]
  C --> V2["var-exp (b)"]
```

**Explicación:** `let-exp` almacena las listas paralelas de identificadores `(a b)` y expresiones `(entero-exp(1) entero-exp(2))`, y su cuerpo es una suma de dos `var-exp`.

---

### 2.2 Condicionales, secuencias y ciclos

#### Ejemplo 4 — Condicional `if / elif / else`

**Expresión concreta:**

```text
if ==(x, 0) then 1 elif <(x, 0) then -1 else 2 end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> I["if-exp"]
  I --> P1["prueba: prim-exp (igual-prim, var-exp x, entero-exp 0)"]
  I --> T1["entonces: entero-exp (1)"]
  I --> P2["elif-prueba: prim-exp (menor-prim, var-exp x, entero-exp 0)"]
  I --> T2["elif-entonces: entero-exp (-1)"]
  I --> E["sino: entero-exp (2)"]
```

**Explicación:** `if-exp` guarda la prueba y rama principal, las listas paralelas de pruebas y ramas `elif`, y la rama `else` obligatoria.

---

#### Ejemplo 5 — Secuencia `begin`

**Expresión concreta:**

```text
begin print("ok"); true; unit end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> B["begin-exp"]
  B --> E1["primera: prim-exp (print-prim, cadena-exp 'ok')"]
  B --> R1["resto[0]: true-exp"]
  B --> R2["resto[1]: unit-exp"]
```

**Explicación:** `begin-exp` separa obligatoriamente la primera expresión de la lista `resto` (cero o más expresiones separadas por `;`).

---

#### Ejemplo 6 — Ciclo `while`

**Expresión concreta:**

```text
while <(deref(i), 5) do set i := +(deref(i), 1) end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> W["while-exp"]
  W --> COND["prim-exp (menor-prim)"]
  COND --> D1["deref-exp"] --> V1["var-exp (i)"]
  COND --> N5["entero-exp (5)"]
  W --> BODY["set-exp"]
  BODY --> DST["var-exp (i)"]
  BODY --> VAL["prim-exp (suma-prim)"]
  VAL --> D2["deref-exp"] --> V2["var-exp (i)"]
  VAL --> N1["entero-exp (1)"]
```

**Explicación:** `while-exp` contiene la condición booleana y el cuerpo imperativo `set-exp`, que modifica la celda referenciada por `i`.

---

### 2.3 Referencias explícitas (`ref`, `deref`, `set`)

#### Ejemplo 7 — Creación de celda con `ref`

**Expresión concreta:**

```text
let c = ref(0) in deref(c) end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> L["let-exp (ids: [c])"]
  L --> R["ref-exp"] --> Z["entero-exp (0)"]
  L --> D["deref-exp"] --> V["var-exp (c)"]
```

**Explicación:** `ref-exp` reserva una celda inicializada en `0`, se liga a `c`, y el cuerpo lee su contenido con `deref-exp`.

---

#### Ejemplo 8 — Escritura en celda con `set`

**Expresión concreta:**

```text
set c := +(deref(c), 1)
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> S["set-exp"]
  S --> DST["destino: var-exp (c)"]
  S --> VAL["valor: prim-exp (suma-prim)"]
  VAL --> D["deref-exp"] --> V["var-exp (c)"]
  VAL --> N["entero-exp (1)"]
```

**Explicación:** `set-exp` tiene dos hijos: la expresión destino (que evalúa a una referencia) y la expresión cuyo valor se escribirá en esa celda.

---

#### Ejemplo 9 — Referencia pasada como argumento

**Expresión concreta:**

```text
proc (r: ref(int)) set r := 0 end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> PR["proc-exp (ids: [r])"]
  PR --> T["ref-tipo"] --> TI["int-tipo"]
  PR --> S["set-exp"]
  S --> V["var-exp (r)"]
  S --> Z["entero-exp (0)"]
```

**Explicación:** El parámetro `r` lleva la anotación de tipo compuesto `ref-tipo(int-tipo)`, lo que permite al chequeador verificar estáticamente el `set-exp` interno.

---

### 2.4 Procedimientos, aplicación y recursión (`proc`, `apply`, `letrec`)

#### Ejemplo 10 — Procedimiento y aplicación

**Expresión concreta:**

```text
apply proc (x: int) +(x, 1) end (5)
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> AP["apply-exp"]
  AP --> PR["proc-exp (ids: [x])"]
  PR --> T["int-tipo"]
  PR --> C["prim-exp (suma-prim, var-exp x, entero-exp 1)"]
  AP --> ARG["entero-exp (5)"]
```

**Explicación:** `apply-exp` recibe como operador un `proc-exp` anónimo y como lista de operandos `(entero-exp(5))`.

---

#### Ejemplo 11 — Procedimiento de orden superior

**Expresión concreta:**

```text
proc (f: (int -> int), v: int) apply f (v) end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> PR["proc-exp (ids: [f, v])"]
  PR --> TF["proc-tipo"]
  TF --> TA["args: [int-tipo]"]
  TF --> TR["ret: int-tipo"]
  PR --> TV["int-tipo"]
  PR --> AP["apply-exp"]
  AP --> VF["var-exp (f)"]
  AP --> VV["var-exp (v)"]
```

**Explicación:** El primer parámetro tiene tipo funcional `proc-tipo([int-tipo], int-tipo)`, que representa una función de `int` en `int`.

---

#### Ejemplo 12 — Recursión con `letrec`

**Expresión concreta:**

```text
letrec int fact (n: int) = if ==(n, 0) then 1 else *(n, apply fact (-(n, 1))) end in apply fact (5) end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> LR["letrec-exp"]
  LR --> DEF["def: int-tipo, fact, (n: int-tipo)"]
  DEF --> IF["if-exp"]
  IF --> PR["prim-exp (igual-prim, var-exp n, entero-exp 0)"]
  IF --> TH["entero-exp (1)"]
  IF --> EL["prim-exp (mult-prim)"]
  EL --> VN["var-exp (n)"]
  EL --> REC["apply-exp (var-exp fact)"]
  REC --> SUB["prim-exp (resta-prim, var-exp n, entero-exp 1)"]
  LR --> BODY["cuerpo: apply-exp (var-exp fact, entero-exp 5)"]
```

**Explicación:** `letrec-exp` agrupa las listas paralelas de tipos de retorno, nombres de funciones, parámetros, tipos de parámetros y cuerpos recursivos, más la expresión final tras `in`.

---

### 2.5 Registros (`record`, `new`, `field`)

#### Ejemplo 13 — Declaración y construcción de registro

**Expresión concreta:**

```text
record Punto { x: int, y: int }
new Punto { x = 3, y = 4 }
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> D["una-decl-registro (Punto)"]
  D --> C1["x : int-tipo"]
  D --> C2["y : int-tipo"]
  P --> N["new-exp (Punto)"]
  N --> F1["x = entero-exp (3)"]
  N --> F2["y = entero-exp (4)"]
```

**Explicación:** `un-programa` guarda la declaración `una-decl-registro` en su lista `decls` y el cuerpo es un `new-exp` con las asignaciones de campos.

---

#### Ejemplo 14 — Acceso a campo con `field`

**Expresión concreta:**

```text
record Punto { x: int }
let p = new Punto { x = 9 } in field(p, x) end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> D["una-decl-registro (Punto, [x: int-tipo])"]
  P --> L["let-exp (ids: [p])"]
  L --> N["new-exp (Punto, [x = entero-exp 9])"]
  L --> F["field-exp (campo: x)"]
  F --> VP["var-exp (p)"]
```

**Explicación:** `field-exp` recibe la expresión que evalúa al registro (`var-exp(p)`) y el símbolo del campo (`x`).

---

#### Ejemplo 15 — Registro con campo mutable `ref(int)`

**Expresión concreta:**

```text
record Cuenta { saldo: ref(int) }
deref(field(c, saldo))
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> D["una-decl-registro (Cuenta)"]
  D --> CS["saldo : ref-tipo(int-tipo)"]
  P --> DR["deref-exp"]
  DR --> F["field-exp (campo: saldo)"]
  F --> VC["var-exp (c)"]
```

**Explicación:** El campo `saldo` tiene tipo `ref-tipo(int-tipo)`. Al acceder con `field-exp` se obtiene la referencia, sobre la cual opera `deref-exp`.

---

### 2.6 Transacciones (`atomic`, `abort` y anidamiento)

#### Ejemplo 16 — Bloque `atomic` que confirma

**Expresión concreta:**

```text
atomic begin set c := 5; deref(c) end onfail (m) -1 end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> AT["atomic-exp (id: m)"]
  AT --> B["cuerpo: begin-exp"]
  B --> S["set-exp (var-exp c, entero-exp 5)"]
  B --> D["deref-exp (var-exp c)"]
  AT --> H["manejador: entero-exp (-1)"]
```

**Explicación:** `atomic-exp` almacena el cuerpo transaccional, el identificador `m` del manejador y la expresión manejadora `onfail`.

---

#### Ejemplo 17 — Bloque `atomic` con `abort` condicional

**Expresión concreta:**

```text
atomic if <(deref(s), 0) then abort("sin fondos") else 0 end onfail (m) length(m) end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> AT["atomic-exp (id: m)"]
  AT --> I["cuerpo: if-exp"]
  I --> PR["prim-exp (menor-prim, deref-exp s, entero-exp 0)"]
  I --> AB["abort-exp"] --> MSG["cadena-exp ('sin fondos')"]
  I --> EL["entero-exp (0)"]
  AT --> H["manejador: prim-exp (length-prim, var-exp m)"]
```

**Explicación:** `abort-exp` envuelve la expresión de tipo `string` cuyo resultado se ligará al identificador `m` del manejador cuando ocurra la reversión.

---

#### Ejemplo 18 — Transacciones anidadas

**Expresión concreta:**

```text
atomic
  begin
    set a := 2;
    atomic abort("hija") onfail (m) print(m) end
  end
onfail (e) print(e)
end
```

**AST:**

```mermaid
graph TD
  P["un-programa"] --> AT1["atomic-exp (id: e)"]
  AT1 --> B["begin-exp"]
  B --> S["set-exp (var-exp a, entero-exp 2)"]
  B --> AT2["atomic-exp (id: m)"]
  AT2 --> AB["abort-exp (cadena-exp 'hija')"]
  AT2 --> H2["prim-exp (print-prim, var-exp m)"]
  AT1 --> H1["prim-exp (print-prim, var-exp e)"]
```

**Explicación:** El segundo `atomic-exp` es hijo directo del `begin-exp` dentro del primer `atomic-exp`, formando la estructura sintáctica de transacciones anidadas.

---

## 3. Traza de evaluación

**Expresión a evaluar:**

```text
let x = 10 in
  let f = proc (y: int) +(x, y) end in
    let x = 100 in
      apply f (1)
    end
  end
end
```

**Ambiente inicial:** $\rho_0 = \text{amb-vacio}$.

**Pasos de la traza:**

1. $\text{value-of}(\text{let } x = 10 \text{ in } \dots, \rho_0)$ evalúa $10 \to \text{entero-val}(10)$ y construye $\rho_1 = [x = 10]\rho_0$.
2. $\text{value-of}(\text{let } f = \text{proc}(y:\text{int})\ +(x, y)\text{ end in } \dots, \rho_1)$ crea la clausura $c_f = \text{clausura}([y], +(x, y), \rho_1)$ (capturando $\rho_1$) y construye $\rho_2 = [f = c_f]\rho_1$.
3. $\text{value-of}(\text{let } x = 100 \text{ in apply } f(1), \rho_2)$ construye $\rho_3 = [x = 100]\rho_2$.
4. $\text{value-of}(\text{apply } f(1), \rho_3)$ busca $f$ en $\rho_3 \to c_f$, evalúa $1 \to \text{entero-val}(1)$ y aplica $c_f$ extendiendo su **ambiente de definición** $\rho_1$ (no $\rho_3$): $\rho_4 = [y = 1]\rho_1$.
5. $\text{value-of}(+(x, y), \rho_4)$ busca $x$ en $\rho_4 \to 10$ (en $\rho_1$) y $y$ en $\rho_4 \to 1$, devolviendo $\text{entero-val}(11)$.

**Diagrama de la cadena de ambientes:**

```mermaid
graph LR
  E3["ρ3: x = 100"] -->|extiende| E2["ρ2: f = clausura(y, +(x,y), ρ1)"]
  E2 -->|extiende| E1["ρ1: x = 10"]
  E4["ρ4: y = 1 (aplicación de f)"] -->|extiende| E1
  E1 -->|extiende| V["amb-vacio"]
  classDef empty fill:#eee,stroke:#888,color:#555;
  class V empty;
```

---

## 4. Estado del almacén en una transacción

**Programa:**

```text
let saldo = ref(100), comision = ref(5) in
  begin
    atomic
      begin
        set saldo := -(deref(saldo), 150);
        let temp = ref(999) in
          if <(deref(saldo), 0)
            then abort("fondos insuficientes")
            else deref(temp)
          end
        end
      end
    onfail (m) -1
    end;
    deref(saldo)
  end
end
```

**Antes de entrar al bloque `atomic` (`siguiente-ref = 2`, `pila-tx = []`):**

```mermaid
graph LR
  subgraph almacen_0 ["Almacén al entrar (tamaño = 2)"]
    c0["#0 (saldo): 100"]
    c1["#1 (comision): 5"]
  end
```

**Dentro del bloque, tras `set saldo := -50` y `let temp = ref(999)` (`siguiente-ref = 3`):**

```mermaid
graph LR
  subgraph almacen_1 ["Almacén dentro del bloque (tamaño = 3)"]
    d0["#0 (saldo): -50"]
    d1["#1 (comision): 5"]
    d2["#2 (temp): 999"]
  end
  subgraph diario ["Marco tope en pila-tx (tam-ini = 2)"]
    r0["#0 -> 100"]
  end
  classDef nuevo fill:#fff3cd,stroke:#b8860b;
  class d0,d2 nuevo;
```

**Después de revertir tras `abort("fondos insuficientes")` (`siguiente-ref = 2`, `pila-tx = []`):**

```mermaid
graph LR
  subgraph almacen_2 ["Almacén tras revertir (tamaño = 2)"]
    e0["#0 (saldo): 100"]
    e1["#1 (comision): 5"]
  end
```

**Explicación:** Al entrar al bloque `atomic`, el almacén tenía tamaño `2` (`#0 = 100`, `#1 = 5`), por lo que el marco de transacción guarda `tam-ini = 2`. Al escribir `-50` en `#0`, como `0 < 2` y `#0` no estaba registrada, el diario guarda `(#0 . 100)` antes de sobrescribir; dentro del bloque `deref(saldo)` observa el valor tentativo `-50`. Al crear `temp = ref(999)` se reserva `#2` (`siguiente-ref = 3`), sin entrar al diario porque `2 >= tam-ini`. Cuando se ejecuta `abort("fondos insuficientes")`, `revertir-transaccion!` recorre el diario en orden inverso restaurando `#0 <- 100`, limpia la celda `#2` y restablece `siguiente-ref = 2`, dejando el almacén exactamente idéntico al estado previo a entrar al bloque.

---

## 5. Referencias

- Friedman, D. P., & Wand, M. *Essentials of Programming Languages*, 3.ª ed., MIT Press, 2008. Secciones 2.4 (`define-datatype` y ASTs), 2.2 (ambientes), 3.3–3.4 (clausuras y `letrec`) y 4.2 (almacén y referencias explícitas).
- Delgado S., C. A. *Enunciado del proyecto final: Construcción interpretador TxLang-UV*, Universidad del Valle, 2026.
