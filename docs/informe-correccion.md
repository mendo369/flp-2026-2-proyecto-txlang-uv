# Informe de corrección — Proyecto final: TxLang-UV

**Curso:** Fundamentos de Interpretación y Compilación de Lenguajes de Programación — Universidad del Valle, Sede Tuluá.

**Integrantes del grupo:**

| Nombre | Código | Correo institucional |
|--------|--------|----------------------|
| Luis David Mendoza Manzano | 2067621 | mendoza.luis@correounivalle.edu.co |

---

## 1. Marco formal

### 1.1 Corrección de programas recursivos

Sea $f : A \to B$ una función y $A$ un conjunto definido recursivamente. Sea $P_f$ un programa recursivo en Racket que pretende calcular $f$. Decimos que $P_f$ es correcto con respecto a su especificación si se cumple:

$$
\forall a \in A \,:\, P_f(a) = f(a)
$$

La estrategia de demostración es la **inducción estructural** sobre $A$:

- **Caso base:** para cada valor básico $a_0 \in A$ se verifica $P_f(a_0) = f(a_0)$.
- **Caso inductivo:** asumiendo la **hipótesis de inducción** $P_f(a') = f(a')$ para las subestructuras $a'$ que forman $a$, se demuestra $P_f(a) = f(a)$.
- **Terminación:** existe una medida $\mu : A \to \mathbb{N}$ que decrece estrictamente en cada llamada recursiva ($\mu(a') < \mu(a)$).

### 1.2 Corrección de programas iterativos

Para un programa iterativo (como la evaluación de `while` o los recorridos con acumulador) se formalizan:

- Un estado $s$ con componentes relevantes (almacén $\sigma$, pila de transacciones $\tau$, índices).
- Un estado inicial $s_0$.
- Un estado final reconocido por un predicado $\text{es-final?}(s)$.
- Una **invariante** $\text{Inv}(s)$ que se mantiene entre pasos.
- Una transformación $\text{transformar}(s)$.

La corrección se argumenta demostrando:

1. $\text{Inv}(s_0)$ se cumple al inicio.
2. $\text{Inv}(s) \land \lnot\text{es-final?}(s) \Rightarrow \text{Inv}(\text{transformar}(s))$.
3. $\text{Inv}(s) \land \text{es-final?}(s) \Rightarrow \text{respuesta}(s) = f(\text{entrada})$.
4. Terminación mediante una función de cota estrictamente decreciente sobre $\mathbb{N}$.

---

## 2. Funciones analizadas

### 2.1 Especificación léxica y gramatical (`src/sintaxis.rkt`)

**Diseño léxico.** El analizador léxico en SLLGEN reconoce espacios en blanco (`skip`), comentarios de línea (`//` hasta `#\newline`), comentarios de bloque (`#| ... |#`), identificadores, enteros exactos con signo opcional, flotantes inexactos con signo opcional, cadenas entre comillas dobles y caracteres entre comillas simples.

- **Comentarios de bloque:** se expresan como `("#|" (arbno (not #\|)) "|#")` porque el lenguaje regular de SLLGEN solo permite negar un carácter individual (`not`), no una secuencia de dos caracteres; por ello el carácter `|` no se admite dentro de un comentario de bloque.
- **Desempate con palabras reservadas:** SLLGEN añade automáticamente los literales de la gramática (`let`, `atomic`, `to-string`, `record`, etc.) como terminales con prioridad sobre `identificador` ante un empate de longitud.
- **Representación interna de cadenas y caracteres:** el árbol conserva el lexema emitido por SLLGEN; las funciones auxiliares `token->cadena` y `token->caracter` extraen el contenido (`string` y `char` de Racket) y `cadena->token` / `caracter->token` restauran las comillas en `unparse`.

**Decisiones gramaticales LL(1).** SLLGEN genera un analizador descendente predictivo con un símbolo de anticipación:

1. El acceso a campos se escribe `field(e, campo)` en lugar de `e.campo` para evitar recursión izquierda en `<expresion>`.
2. La construcción de registros lleva la palabra reservada `new` al inicio (`new Nombre { ... }`) para distinguir con un solo token de anticipación entre una variable (`var-exp`) y una construcción de registro (`new-exp`).

---

### 2.2 Corrección de `unparse` (`src/unparse.rkt`)

**Especificación.**

- **Tipo:** `unparse : programa -> string` (apoyada en `unparse-decl-registro`, `unparse-tipo`, `unparse-expresion` y `unparse-primitiva`).
- **Pre-condición:** $\text{Pre}(p) \equiv \text{programa?}(p)$ (árbol sintáctico válido generado por SLLGEN).
- **Post-condición:** $\text{Post}(p, s) \equiv \text{scan\&parse}(s) = p$, es decir, $s$ es una cadena válida de TxLang-UV cuyo análisis vuelve a producir el mismo AST $p$ con todas sus anotaciones de tipo.

**Código (extracto principal).**

```racket
(define unparse
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls cuerpo)
        (unir-con " "
                  (append (map unparse-decl-registro decls)
                          (list (unparse-expresion cuerpo))))))))
```

**Estrategia de demostración:** inducción estructural sobre los datatypes `programa`, `decl-registro`, `tipo`, `expresion` y `primitiva`.

**Demostración.**

- **Casos base:**
  - Para `entero-exp(n)`: `unparse-expresion` retorna `(number->string n)`, que el léxico de `numero` reconoce exactamente como `n`, produciendo `entero-exp(n)`.
  - Análogamente para `flotante-exp(f)`, `cadena-exp(s)` (vía `cadena->token`), `caracter-exp(c)` (vía `caracter->token`), `true-exp`, `false-exp`, `unit-exp`, `var-exp(id)`, tipos básicos (`int-tipo`, …, `registro-tipo`) y todas las 19 variantes de `primitiva`.
- **Casos inductivos:** asumiendo la hipótesis de inducción $\text{scan\&parse}(\text{unparse-expresion}(e_i)) = e_i$ y $\text{scan\&parse}(\text{unparse-tipo}(t_i)) = t_i$ para todas las subexpresiones y subtipos:
  - En `let-exp(ids, exps, cuerpo)`: se concatena `"let "`, las ligaduras separadas por `", "` (`id = unparse(e)`), `" in "`, `unparse(cuerpo)` y `" end"`. Esta forma coincide exactamente con la producción de `let-exp`, luego volver a parsear reconstruye los mismos `ids`, `exps` y `cuerpo`.
  - En `proc-exp`, `letrec-exp`, `una-decl-registro`: se conservan explícitamente todas las anotaciones de tipo mediante `unparse-pares-tipados` y `unparse-tipo`.
  - En `atomic-exp`, `abort-exp`, `new-exp`, `field-exp`, `if-exp`, `while-exp`, `begin-exp`, `ref-exp`, `deref-exp`, `set-exp`, `apply-exp` y `prim-exp`: cada constructor emite los terminales exactos de su producción en el mismo orden.
- **Terminación:** la medida $\mu(t)$ es el número de nodos del AST. Cada llamada recursiva actúa sobre hijos estrictos con $\mu(t') < \mu(t)$ y $\mu(t) \ge 1$, por lo que siempre termina.

**Conclusión:** `unparse` es correcta y cumple la propiedad de ida y vuelta verificada en `pruebas-txlang.rkt`.

---

### 2.3 Corrección de `aplicar-amb` (`src/ambiente.rkt`)

**Especificación.**

- **Tipo:** `aplicar-amb : ambiente x symbol -> valor`
- **Pre-condición:** $\text{Pre}(\rho, x) \equiv \text{ambiente?}(\rho) \land \text{symbol?}(x)$.
- **Post-condición:** si $x \in \text{dom}(\rho)$, devuelve el valor asociado a la ligadura más reciente de $x$ en $\rho$ (propiedad de *shadowing*); si $x \notin \text{dom}(\rho)$, lanza `eopl:error`.

**Código.**

```racket
(define aplicar-amb
  (lambda (amb id)
    (cases ambiente amb
      (amb-vacio ()
        (eopl:error 'aplicar-amb "variable no ligada: ~s" id))
      (amb-extendido (ids vals resto)
        (let ((pos (posicion id ids)))
          (if pos
              (list-ref vals pos)
              (aplicar-amb resto id))))
      (amb-extendido-rec (nombres idss cuerpos resto)
        (let ((pos (posicion id nombres)))
          (if pos
              (proc-val (clausura (list-ref idss pos) (list-ref cuerpos pos) amb))
              (aplicar-amb resto id)))))))
```

**Representación y comparación con EOPL.** Se eligió una representación basada en `define-datatype` (sintaxis abstracta de ambientes, EOPL §2.2.2) en lugar de la representación procedural (EOPL §2.2.3), porque facilita la inspección en depuración y el análisis estructural con `cases`. Para `letrec`, `amb-extendido-rec` evita la circularidad en memoria almacenando las definiciones `(nombres, idss, cuerpos)` y fabricando la clausura bajo demanda con el propio marco `amb` completo; así todas las funciones del bloque se ven entre sí (recursión directa y mutua). Además, en `let`, todas las expresiones de las ligaduras se evalúan en el ambiente exterior `amb` antes de construir `amb-extendido`, garantizando que no se vean entre sí.

**Demostración por inducción estructural sobre $\rho$.**

- **Caso base** ($\rho = \text{amb-vacio}$): $\text{dom}(\rho) = \emptyset$, luego $x \notin \text{dom}(\rho)$ y la función invoca `eopl:error`, cumpliendo la especificación.
- **Caso inductivo 1** ($\rho = \text{amb-extendido}(ids, vals, \rho')$): si $x$ aparece en $ids$ en la posición $k$, `(posicion x ids)` devuelve $k$ y `(list-ref vals k)` retorna el valor más reciente ligado a $x$. Si no aparece, se delega a `(aplicar-amb resto x)`, que es correcto por hipótesis de inducción sobre $\rho'$.
- **Caso inductivo 2** ($\rho = \text{amb-extendido-rec}(nombres, idss, cuerpos, \rho')$): si $x$ es el $k$-ésimo nombre, retorna `(proc-val (clausura idss[k] cuerpos[k] amb))`, cuya clausura captura el marco recursivo completo `amb`. Si no, delega en $\rho'$ por hipótesis de inducción.
- **Terminación:** la profundidad del ambiente $\text{prof}(\rho) \in \mathbb{N}$ decrece estrictamente en cada llamada recursiva ($\text{prof}(\rho') = \text{prof}(\rho) - 1$) hasta llegar a `amb-vacio` ($\text{prof} = 0$).

---

### 2.4 Corrección del TAD almacén (`src/almacen.rkt`)

**Especificación.**

- `nueva-ref! : valor -> referencia`: reserva la posición $\ell = |\sigma|$, escribe $v$ en $\sigma[\ell]$, incrementa $|\sigma|$ en $1$ y devuelve $\ell$.
- `leer-ref : referencia -> valor`: si $0 \le \ell < |\sigma|$, devuelve $\sigma[\ell]$; de lo contrario, lanza `eopl:error`.
- `escribir-ref! : referencia x valor -> void`: si $0 \le \ell < |\sigma|$, registra el valor previo en la transacción tope (si existe y $\ell$ es preexistente y no registrada aún) y escribe $\sigma[\ell] \leftarrow v$; de lo contrario, lanza `eopl:error`.

**Código (extracto de `escribir-ref!` y `revertir-transaccion!`).**

```racket
(define escribir-ref!
  (lambda (r v)
    (begin
      (verificar-ref 'escribir-ref! r)
      (registrar-escritura! r (vector-ref the-store r))
      (vector-set! the-store r v))))
```

**Demostración.** `verificar-ref` comprueba $0 \le r < \text{siguiente-ref}$ antes de acceder al vector `the-store`, garantizando ausencia de accesos fuera de rango y detección inmediata de referencias descartadas tras un aborto. En `crecer-almacen!`, el bucle iterativo `copiar` mantiene el invariante $\forall j \in [0, i) \,:\, \text{nuevo}[j] = \text{viejo}[j]$ con cota $n - i \ge 0$, preservando intactas todas las celdas al duplicar la capacidad.

---

### 2.5 Corrección de `aplicar-primitiva` (`src/interprete.rkt`)

**Especificación.**

- **Tipo:** `aplicar-primitiva : primitiva x (list-of valor) -> valor`
- **Pre-condición:** `vals` es la lista de argumentos ya evaluados de izquierda a derecha.
- **Post-condición:** calcula el resultado definido por la semántica de TxLang-UV o reporta `eopl:error` en casos de error de ejecución (división o módulo por cero, `to-number` sobre cadena no numérica).

**Casos límite y decisiones de diseño.**

1. **Primitivas numéricas (`+`, `-`, `*`, `/`, `%`):** distinguen enteros exactos (`entero?`) de flotantes inexactos (`flotante?`) exigiendo que ambos operandos pertenezcan a la misma clase. La división entre enteros usa `quotient` (división entera truncada); `%` solo acepta enteros y usa `remainder`. Tanto `/` como `%` verifican `(= y 0)` antes de operar y reportan `eopl:error` para evitar excepciones no controladas (incluyendo `0.0` en flotantes).
2. **Primitivas relacionales y booleanas (`>`, `<`, `>=`, `<=`, `==`, `!=`, `and`, `or`, `not`):** los operadores de orden exigen operandos del mismo tipo numérico y devuelven `booleano-val`. `==` y `!=` comparan valores de la misma clase (`entero`, `flotante`, `cadena`, `caracter`, `booleano`, `unit`, `ref`); `and`, `or`, `not` exigen `booleano-val` (en TxLang-UV todos los argumentos se evalúan antes de invocar la primitiva, por lo que no hay cortocircuito).
3. **Cadenas, conversión y `print`:** las cadenas se representan internamente como `(cadena-val s)` donde `s` es un `string` de Racket sin comillas delimitadoras (extraídas por `token->cadena`). `concat` usa `string-append`, `length` usa `string-length`, `to-string` convierte tipos escalares mediante `valor->salida` (sin comillas extra), `to-number` usa `string->number` distinguiendo entero exacto vs. flotante inexacto y fallando si no es número válido, y `print` escribe `(valor->salida v)` en consola seguido de salto de línea y devuelve `(unit-val)`.

---

### 2.6 Corrección de `value-of` (`src/interprete.rkt`)

**Especificación.**

- **Tipo:** `value-of : expresion x ambiente -> valor` (con estado implícito en el almacén $\sigma$, la pila de transacciones $\tau$ y la pila de continuaciones de aborto $\kappa$).
- **Pre-condición:** la expresión pasó el chequeador estático de tipos y `tabla-registros` fue construida a partir de las declaraciones `record`.
- **Post-condición:** evalúa `exp` bajo alcance léxico y devuelve el valor expresado resultante (o transfiere el control al bloque `atomic` más interno en caso de `abort`).

**Flujo de control (`if`/`elif`/`else` y `while`).**

- En `if-exp`, `evaluar-if` recorre las pruebas en orden; cada prueba pasa por `condicion->booleano`, que exige explícitamente `(booleano-val b)` y levanta `eopl:error` si no lo es (sin delegar en el `if` de Racket, donde todo valor distinto de `#f` sería verdadero). Solo se evalúa la primera rama cuya prueba sea `#t`, o la rama `else` obligatoria si todas son `#f`.
- En `while-exp`, el ciclo evalúa `prueba` con `condicion->booleano`; mientras sea `#t`, evalúa `cuerpo` por su efecto sobre el almacén y repite; cuando es `#f`, termina y retorna `(unit-val)`.
  - **Invariante del ciclo `while`:** tras cada iteración $k$, el almacén refleja exactamente la composición secuencial de $k$ ejecuciones del cuerpo desde el estado inicial; la terminación depende de que el programa de usuario haga decrecer una medida en el almacén hasta falsificar la condición.

**Procedimientos, recursión y registros.**

- `proc-exp` captura `(clausura ids cuerpo amb)` garantizando alcance léxico. `apply-exp` evalúa primero el operador, luego los argumentos de izquierda a derecha y extiende `amb-clausura` con los parámetros.
- `letrec-exp` extiende el ambiente con `amb-extendido-rec`.
- `new-exp` valida existencia del registro, ausencia de duplicados, ausencia de campos sobrantes y presencia de todos los campos declarados (en cualquier orden), construyendo `(registro-val nombre campos-decl vals-ordenados)`. `field-exp` busca el campo en el registro y falla con mensaje claro si no existe.

**Transacciones (`atomic` y `abort`).**

```racket
(atomic-exp (cuerpo id manejador)
  (let ((resultado
         (call-with-current-continuation
          (lambda (k)
            (begin
              (abrir-transaccion!)
              (set! pila-abortos (cons k pila-abortos))
              (let ((v (value-of cuerpo amb)))
                (begin
                  (set! pila-abortos (cdr pila-abortos))
                  (confirmar-transaccion!)
                  (cons 'ok v))))))))
    (if (eq? (car resultado) 'ok)
        (cdr resultado)
        (value-of manejador
                  (amb-extendido (list id) (list (cdr resultado)) amb)))))
```

Al capturar `k` con `call-with-current-continuation`, si `cuerpo` termina normalmente se desapila `k`, se confirma la transacción y se devuelve `v`. Si se evalúa `abort(e)`, se evalúa `e` (viendo escrituras tentativas si `e` lee el almacén), se desapila `k`, se llama a `revertir-transaccion!` y se invoca `(k (cons 'abort msg))`. El manejador se evalúa **ya fuera** de la transacción revertida, con `id` ligado a `msg`; si el manejador ejecuta un nuevo `abort`, el tope de `pila-abortos` es la continuación de la transacción padre, que lo atrapa automáticamente.

**Terminación.** Para el sublenguaje sin ciclos ni recursión divergente, `value-of` termina por inducción estructural sobre el tamaño del AST. Con `while` y `letrec`, el lenguaje es Turing-completo y la terminación depende de la expresión evaluada.

---

### 2.7 Corrección de `chequear-exp` y reglas de tipado (`src/tipos.rkt`)

**Especificación.**

- **Tipo:** `chequear-exp : expresion x amb-tipos x tabla-reg x (list-of symbol) -> tipo-val`
- **Pre-condición:** `tabla-reg` contiene las declaraciones `record` válidas del programa.
- **Post-condición:** devuelve $T$ si y solo si $\Gamma \vdash e : T$ bajo las reglas formales; de lo contrario aborta con `eopl:error` indicando el tipo esperado y el encontrado, antes de ejecutar `value-of`.

**Reglas de tipado formal ($\Gamma \vdash e : T$).**

- **Literales y variables:**
  $$\Gamma \vdash n : \text{int} \qquad \Gamma \vdash f : \text{float} \qquad \Gamma \vdash s : \text{string} \qquad \Gamma \vdash c : \text{char} \qquad \Gamma \vdash \text{true}/\text{false} : \text{bool} \qquad \Gamma \vdash \text{unit} : \text{unit}$$
  $$\frac{\Gamma(x) = T}{\Gamma \vdash x : T}$$
- **Ligaduras `let`:**
  $$\frac{\Gamma \vdash e_1 : T_1 \quad \cdots \quad \Gamma \vdash e_n : T_n \quad \Gamma[x_1 : T_1, \dots, x_n : T_n] \vdash e : T}{\Gamma \vdash \text{let } x_1 = e_1, \dots, x_n = e_n \text{ in } e \text{ end} : T}$$
- **Referencias y asignación:**
  $$\frac{\Gamma \vdash e : T}{\Gamma \vdash \text{ref}(e) : \text{ref}(T)} \qquad \frac{\Gamma \vdash e : \text{ref}(T)}{\Gamma \vdash \text{deref}(e) : T} \qquad \frac{\Gamma \vdash e_1 : \text{ref}(T) \quad \Gamma \vdash e_2 : T}{\Gamma \vdash \text{set } e_1 := e_2 : \text{unit}}$$
- **Secuencia, condicional y ciclo:**
  $$\frac{\Gamma \vdash e_1 : T_1 \quad \cdots \quad \Gamma \vdash e_n : T_n}{\Gamma \vdash \text{begin } e_1; \dots; e_n \text{ end} : T_n}$$
  $$\frac{\forall i,\, \Gamma \vdash p_i : \text{bool} \quad \forall i,\, \Gamma \vdash e_i : T \quad \Gamma \vdash e_{\text{else}} : T}{\Gamma \vdash \text{if } p_1 \text{ then } e_1 \text{ elif } \dots \text{ else } e_{\text{else}} \text{ end} : T} \qquad \frac{\Gamma \vdash p : \text{bool} \quad \Gamma \vdash e : T}{\Gamma \vdash \text{while } p \text{ do } e \text{ end} : \text{unit}}$$
- **Procedimientos, aplicación y recursión:**
  $$\frac{\Gamma[x_1 : T_1, \dots, x_n : T_n] \vdash e : T}{\Gamma \vdash \text{proc}(x_1:T_1, \dots, x_n:T_n)\, e \text{ end} : (T_1, \dots, T_n \to T)}$$
  $$\frac{\Gamma \vdash e_0 : (T_1, \dots, T_n \to T) \quad \Gamma \vdash e_1 : T_1 \quad \cdots \quad \Gamma \vdash e_n : T_n}{\Gamma \vdash \text{apply } e_0(e_1, \dots, e_n) : T}$$
  $$\frac{\Gamma' = \Gamma[f_i : (\vec{T}_i \to R_i)] \quad \forall i,\, \Gamma'[\vec{x}_i : \vec{T}_i] \vdash c_i : R_i \quad \Gamma' \vdash e : T}{\Gamma \vdash \text{letrec } \{R_i\, f_i(\vec{x}_i:\vec{T}_i) = c_i\}^+ \text{ in } e \text{ end} : T}$$
- **Transacciones y aborto ($\bot$ compatible con cualquier tipo $T$):**
  $$\frac{\Gamma \vdash e : \text{string}}{\Gamma \vdash \text{abort}(e) : \bot} \qquad \frac{\Gamma \vdash e_1 : T \quad \Gamma[m : \text{string}] \vdash e_2 : T}{\Gamma \vdash \text{atomic } e_1 \text{ onfail }(m)\, e_2 \text{ end} : T}$$
- **Registros:**
  $$\frac{\text{record } R\{c_1:T_1, \dots, c_k:T_k\} \quad \{d_1,\dots,d_k\} = \{c_1,\dots,c_k\} \quad \forall i,\, \Gamma \vdash e_i : T_{\pi(i)}}{\Gamma \vdash \text{new } R\{d_1 = e_1, \dots, d_k = e_k\} : R}$$
  $$\frac{\Gamma \vdash e : R \quad \text{record } R\{\dots, c : T, \dots\}}{\Gamma \vdash \text{field}(e, c) : T}$$
- **Primitivas:** aritméticas ($+,-,*,$ `/`) exigen $(\text{int},\text{int}) \to \text{int}$ o $(\text{float},\text{float}) \to \text{float}$; `%` exige $(\text{int},\text{int}) \to \text{int}$; relacionales de orden exigen par numérico igual y devuelven $\text{bool}$; `==`/`!=` exigen dos tipos compatibles y devuelven $\text{bool}$; `and`/`or`/`not` exigen y devuelven $\text{bool}$; `concat` exige $(\text{string},\text{string}) \to \text{string}$; `length` exige $\text{string} \to \text{int}$; `to-string` convierte escalares a $\text{string}$; `to-number` exige $\text{string}$ y se tipa como $\text{float}$ (tipo numérico más general); `print` acepta cualquier tipo y devuelve $\text{unit}$.

**Demostración y terminación.** Por inducción estructural sobre `exp`, cada cláusula de `chequear-exp` implementa fielmente su regla de inferencia y usa `combinar-tipos!` para absorber `t-bottom` ($\bot$). Como cada llamada recursiva desciende a subexpresiones estrictas del AST, la medida $|\text{AST}|$ decrece estrictamente y el chequeador siempre termina.

---

## 3. Propiedades adicionales

### 3.1 Invariante del almacén

**Propiedad.** Sea $\sigma$ un almacén válido con dominio $\{0, 1, \dots, |\sigma| - 1\}$.

1. Si $\sigma' = \text{escribir-ref!}(\sigma, \ell, v)$ con $0 \le \ell < |\sigma|$, entonces $|\sigma'| = |\sigma|$, $\sigma'(\ell) = v$ y $\forall \ell' \neq \ell,\, \sigma'(\ell') = \sigma(\ell')$.
2. `nueva-ref!` es la única operación (fuera de `revertir-transaccion!` e `inicializar-almacen!`) que modifica $|\sigma|$, incrementándolo en $1$ y dejando intactas las celdas $0 \le \ell' < |\sigma|$.

**Demostración.** `escribir-ref!` únicamente ejecuta `(vector-set! the-store r v)` sin alterar `siguiente-ref`. `nueva-ref!` escribe en `siguiente-ref` y luego hace `(set! siguiente-ref (+ siguiente-ref 1))`. Por lo tanto ambas partes se cumplen directamente.

---

### 3.2 Invariante de la transacción

**Enunciado.** Sea $\sigma_0$ el estado del almacén al abrir una transacción $T$ (con tamaño $N_0 = |\sigma_0|$) y sea $\sigma_k$ el estado del almacén tras ejecutar $k \ge 0$ operaciones de memoria (`nueva-ref!` y `escribir-ref!`) dentro de $T$, con registro $R_k$ de pares $(\ell, v_{\text{ant}})$. Entonces se mantiene la invariante $\text{Inv}(k)$:

1. $\forall (\ell, v) \in R_k \,:\, 0 \le \ell < N_0 \land v = \sigma_0(\ell)$, y cada $\ell$ aparece a lo sumo una vez en $R_k$.
2. $\forall \ell \in [0, N_0) \,:\, \sigma_k(\ell) \neq \sigma_0(\ell) \implies (\ell, \sigma_0(\ell)) \in R_k$.
3. $|\sigma_k| \ge N_0$.

Como corolario, al ejecutar `revertir-transaccion!` sobre $(\sigma_k, N_0, R_k)$, el almacén resultante $\sigma_{\text{rev}}$ satisface $\sigma_{\text{rev}} = \sigma_0$ (mismo tamaño $N_0$ y mismo contenido en cada celda $\ell \in [0, N_0)$).

**Demostración por inducción sobre $k$.**

- **Caso base ($k = 0$):** al abrir $T$ con `abrir-transaccion!`, $\sigma_k = \sigma_0$, $|\sigma_0| = N_0$ y $R_0 = \emptyset$. Las condiciones (1), (2) y (3) se cumplen trivialmente.
- **Paso inductivo ($k \to k + 1$):** asumimos $\text{Inv}(k)$ y analizamos la operación $k + 1$:
  - **Caso A (`nueva-ref!`):** reserva $\ell = |\sigma_k| \ge N_0$, luego $|\sigma_{k+1}| = |\sigma_k| + 1 > N_0$, $\sigma_{k+1}$ coincide con $\sigma_k$ en $[0, N_0)$ y $R_{k+1} = R_k$. $\text{Inv}(k+1)$ se mantiene.
  - **Caso B (`escribir-ref!` sobre $\ell \ge N_0$):** es una celda creada dentro de $T$; `registrar-escritura!` verifica `(< r tam-ini)` que es falso, así que $R_{k+1} = R_k$ y $\sigma_{k+1}$ coincide con $\sigma_k$ en $[0, N_0)$. $\text{Inv}(k+1)$ se mantiene.
  - **Caso C (`escribir-ref!` sobre $\ell < N_0$ ya presente en $R_k$):** `(assv r reg)` es verdadero, luego $R_{k+1} = R_k$ conserva el par $(\ell, \sigma_0(\ell))$ de la primera escritura. $\text{Inv}(k+1)$ se mantiene.
  - **Caso D (`escribir-ref!` sobre $\ell < N_0$ no presente en $R_k$):** por (2) de la hipótesis de inducción, $\sigma_k(\ell) = \sigma_0(\ell)$. `registrar-escritura!` agrega $(\ell, \sigma_k(\ell)) = (\ell, \sigma_0(\ell))$ al frente de $R_k$, cumpliendo (1) y (2) para $\sigma_{k+1}$.
- **Reversión:** `revertir-transaccion!` recorre $R_k$ de cabeza a cola (orden inverso al de las primeras escrituras) restaurando $\sigma[\ell] \leftarrow \sigma_0(\ell)$ para todo $(\ell, \sigma_0(\ell)) \in R_k$. Para toda celda $\ell \in [0, N_0)$ que no está en $R_k$, por (2) ya se cumplía $\sigma_k(\ell) = \sigma_0(\ell)$. Finalmente limpia las posiciones $[N_0, |\sigma_k|)$ y fija `siguiente-ref` a $N_0$, descartando todas las celdas creadas adentro. Luego $\sigma_{\text{rev}} = \sigma_0$.

**Caso aparte: transacción hija que confirma antes de que la padre aborte.**
Sea $T_p$ la transacción padre (tamaño inicial $N_p$, registro $R_p$) y $T_h$ una transacción hija abierta cuando $|\sigma| = N_h \ge N_p$. Al confirmar $T_h$ con `confirmar-transaccion!`, `propagar-al-padre` recorre `(reverse R_h)` (en orden cronológico) y para cada $(\ell, v_{\text{ant}}) \in R_h$:

- Si $\ell \ge N_p$, la celda fue creada dentro de $T_p$ (o dentro de $T_h$); no necesita entrar en $R_p$ porque al abortar $T_p$ se descarta todo $\ell \ge N_p$.
- Si $\ell < N_p$ y $\ell \in \text{dom}(R_p)$, $T_p$ ya tenía guardado $\sigma_{0,p}(\ell)$ antes de abrir $T_h$, por lo que no se sobrescribe.
- Si $\ell < N_p$ y $\ell \notin \text{dom}(R_p)$, entonces $T_p$ nunca había modificado $\ell$ antes de $T_h$, de modo que $v_{\text{ant}} = \sigma_{0,p}(\ell)$ y se inserta $(\ell, \sigma_{0,p}(\ell))$ en $R_p$.

Así, $\text{Inv}$ se preserva intacta para $T_p$, y si $T_p$ aborta después, revierte tanto sus propias escrituras como las confirmadas por $T_h$.

---

### 3.3 Traza de transacciones anidadas

Considérese el programa con anidamiento y re-aborto desde el manejador:

```text
let a = ref(10), b = ref(20) in
  begin
    atomic
      begin
        set a := 99;
        atomic
          begin set b := 88; abort("falla hija") end
        onfail (m) abort("escala al padre")
        end
      end
    onfail (m) unit
    end;
    +(deref(a), deref(b))
  end
end
```

| Paso | Operación | Almacén (`a=#0, b=#1`) | Pila de transacciones (`pila-tx`) |
|------|-----------|------------------------|-----------------------------------|
| 1 | `let a = ref(10), b = ref(20)` | `[#0: 10, #1: 20]` | `[]` |
| 2 | Entra a `atomic` padre | `[#0: 10, #1: 20]` | `[(2, [])]` |
| 3 | `set a := 99` | `[#0: 99, #1: 20]` | `[(2, [(#0 . 10)])]` |
| 4 | Entra a `atomic` hija | `[#0: 99, #1: 20]` | `[(2, []), (2, [(#0 . 10)])]` |
| 5 | `set b := 88` | `[#0: 99, #1: 88]` | `[(2, [(#1 . 20)]), (2, [(#0 . 10)])]` |
| 6 | `abort("falla hija")` revierte hija | `[#0: 99, #1: 20]` | `[(2, [(#0 . 10)])]` |
| 7 | Ejecuta `onfail (m)` de hija: `abort("escala al padre")` | `[#0: 10, #1: 20]` | `[]` |
| 8 | Ejecuta `onfail (m)` del padre (`unit`) y suma `a + b` | `[#0: 10, #1: 20]` | `[]` $\implies$ resultado `30` |

---

### 3.4 Efectos reversibles vs. irreversibles

En TxLang-UV el almacén (`the-store`) es un estado interno controlado por el interpretador; por ello `ref` y `set` producen **efectos reversibles** mediante el diario de la transacción. En cambio, la primitiva `print` escribe directamente en el puerto de salida estándar (`display` / `newline`), que es un efecto externo sobre el mundo físico y no forma parte del almacén. En consecuencia, cuando un bloque `atomic` aborta (como en el Ejemplo 8 del anexo), las celdas del almacén regresan a su valor de entrada, pero todo lo impreso en consola permanece visible.

---

### 3.5 Valores expresados vs. denotados y paso por referencia (contraste con EOPL §4.2 y §4.3)

- **Ambiente vs. almacén (EOPL §4.2):** en el modelo de referencias implícitas de EOPL §4.2, el ambiente liga identificadores a referencias ($\text{DenVal} = \text{Ref}(\text{ExpVal})$), permitiendo reasignar cualquier variable con `set x = ...`. En TxLang-UV los valores expresados y denotados son los mismos ($\text{DenVal} = \text{ExpVal}$): el ambiente liga identificadores directamente a valores inmutables, y la mutación ocurre únicamente a través de referencias explícitas (`ref`, `deref`, `set`). Esto hace que la mutabilidad sea visible en el tipo (`ref(T)` vs. `T`) y que el chequeador pueda distinguir estáticamente celdas mutables de valores puros.
- **Paso por referencia sin forma sintáctica aparte (EOPL §4.3):** en EOPL §4.3, el paso por referencia requiere una regla especial en `apply` que pasa la ubicación de una variable en lugar de su valor. En TxLang-UV los argumentos siempre se pasan **por valor**, pero como una referencia es un valor de primera clase, pasar una `ref(int)` copia el identificador de la celda (`#0`), no su contenido. Sobre el programa del Ejemplo 7 (`duplicar` sobre `celda = ref(10)`):
  - Con paso por valor de un `int` puro, `duplicar(10)` modificaría una copia local y afuera seguiría valiendo `10`.
  - Al pasar `celda : ref(int)`, ambos comparten la misma celda `#0`, por lo que dos llamadas consecutivas dejan la celda en `40`.

---

### 3.6 Solidez del chequeador de tipos

Decimos que un par $(\rho, \sigma)$ concuerda con un ambiente de tipos $\Gamma$ (escrito $(\rho, \sigma) \models \Gamma$) si para todo $x \in \text{dom}(\Gamma)$, $\rho(x)$ es un valor válido de tipo $\Gamma(x)$ bajo $\sigma$ (en particular, si $\Gamma(x) = \text{ref}(T)$, entonces $\rho(x) = \text{ref-val}(\ell)$ con $\ell < |\sigma|$ y $\sigma(\ell)$ de tipo $T$).

**Teorema (preservación de tipos).** Si $\Gamma \vdash e : T$ y $(\rho, \sigma) \models \Gamma$, entonces si la evaluación de `value-of(e, ρ)` termina normalmente en un valor $v$ y almacén $\sigma'$ (sin aborto ni error de ejecución como división por cero), entonces $v$ tiene tipo $T$ bajo $\sigma'$. En consecuencia, los errores de tipo (como escribir un `int` en una `ref(bool)` o hacer `deref(5)`) se rechazan estáticamente antes de ejecutar el programa.

---

### 3.7 Resumen de casos de prueba y salidas esperadas

La batería [pruebas-txlang.rkt](../pruebas-txlang.rkt) contiene **85 pruebas** (52 de la primera entrega y 33 de la segunda entrega, incluyendo 9 programas mal tipados) y [ejemplos-anexo.rkt](../ejemplos-anexo.rkt) ejecuta los **10 ejemplos del anexo** (todos pasando).

| Categoría | Ejemplos cubiertos | Resultado esperado |
|-----------|--------------------|--------------------|
| Literales, comentarios y `unparse` | Enteros, negativos, flotantes, cadenas, caracteres, `//`, `#\|...\|#`, ida y vuelta | Pasan todos; AST idéntico tras `unparse` |
| Núcleo y primitivas | `+`, `-`, `*`, `/` entera, `%`, división por cero, relacionales, `and`/`or`/`not`, `concat`, `length`, `to-string`, `to-number`, `print` | Valores exactos; errores en `/ 0` y texto no numérico |
| Control, clausuras y `letrec` | `if`/`elif`/`else`, `while`, alcance léxico, orden superior, factorial, par/impar mutuo | `10`, `11`, `20`, `720`, `true` |
| Transacciones y anidamiento | Confirmación, reversión múltiple, descarte de celdas (`tamano-almacen = 1`), hija aborta, hija confirma y padre aborta, re-aborto en `onfail`, `abort` fuera de `atomic` | Almacén restaurado; `13`, `12`, `30`; error fuera de `atomic` |
| Registros | `record`, `new` en orden permutado, `field`, campo mutable `ref(int)`, faltante/sobrante/inexistente | `30`, `50`, `250`; rechazo claro en errores |
| Chequeador de tipos (9 mal tipados) | `set bandera := 1` (`ref(bool)`), `deref(5)`, `if` con ramas `int`/`string`, `while 42`, `abort(123)`, `atomic` dispar, `apply` mal tipado, `letrec` retorno incorrecto, campo `new` mal tipado | Todos rechazados antes de evaluar con tipo esperado vs. encontrado |

---

## 4. Referencias

- Friedman, D. P., & Wand, M. *Essentials of Programming Languages*, 3.ª ed., MIT Press, 2008. Secciones 2.2 (ambientes), 3.3–3.4 (procedimientos y `letrec`), 4.2–4.3 (almacén, referencias explícitas e implícitas, paso por referencia) y 7.3 (chequeo de tipos).
- Delgado S., C. A. *Enunciado del proyecto final: Construcción interpretador TxLang-UV*, Universidad del Valle, 2026.
