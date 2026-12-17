# LISP

Programas en Common Lisp de la universidad. El proyecto principal es una
**calculadora simbólica**: además de calcular, trabaja con expresiones
algebraicas, puede simplificarlas y derivarlas.

```
Expresión: x^2 sin(x)
  d/dx [ x^2*sin(x) ]
  Resultado:   2*x*sin(x) + x^2*cos(x)
  Forma LISP:  (+ (* 2 x (sin x)) (* (^ x 2) (cos x)))
```

## Calculadora simbólica

### Qué hace

| Función | Ejemplo | Resultado |
|---|---|---|
| Evaluar | `2^10 - 1/4` | `4095/4` (fracciones exactas) |
| Evaluar con variables | `x^3 - 1/x` con `x = 2` | `15/2` |
| Simplificar | `2x + 3x - x` | `4*x` |
| Simplificar | `(x^2)^3 * x / x^4` | `x^3` |
| Simplificar | `ln(e^x)` | `x` |
| Derivar | `sin(x^2)` | `2*x*cos(x^2)` |
| Derivar | `ln(x^2 + 1)` | `2*x/(x^2 + 1)` |
| Derivar | `x^x` | `x^x*(ln(x) + 1)` |
| Trigonometría | `3sin(x)^2 + 3cos(x)^2` | `3` |
| Trigonometría | `cos(x)^2 - sin(x)^2` | `cos(2*x)` |
| Trigonometría | `cos(5pi/6)` | `-sqrt(3)/2` |
| Derivar | `tan(x)` | `tan(x)^2 + 1` |

- Operadores: `+ - * / ^` y paréntesis.
- Funciones: `sin cos tan exp ln sqrt`.
- Constantes: `pi` y `e`.
- Se puede omitir el `*`: `2x`, `3(x+1)` y `(x+1)(x-1)` son válidos.
- Los resultados son exactos mientras se pueda: `1/3 + 1/6 = 1/2` y `sqrt(9/4) = 3/2`.

### Cómo usarla

Se necesita una implementación de Common Lisp. Se probó con
[SBCL](https://www.sbcl.org/) 2.6 (en Windows: `winget install SBCL.SBCL`).

```bash
# Menú interactivo
sbcl --script calculadora/iniciar.lisp

# Pruebas automáticas
sbcl --script calculadora/pruebas/pruebas.lisp
```

También se puede usar como librería desde el REPL de LISP:

```lisp
(load "calculadora/cargar.lisp")
(in-package :calculadora)

(parsear "2x^2 + 1")                 ; => (+ (* 2 (^ x 2)) 1)
(evaluar '(+ (* 2 (^ x 2)) 1) '((x . 3)))   ; => 19
(simplificar '(+ x x (* 3 x)))       ; => (* 5 x)
(derivar '(* x (sin x)))             ; => (+ (sin x) (* x (cos x)))
(a-infijo (derivar (parsear "x^3"))) ; => "3*x^2"
```

### Cómo funciona

Las expresiones se guardan como **listas de LISP en notación prefija**:
`2*x + 1` es `(+ (* 2 x) 1)`. Como en LISP el código y los datos tienen la
misma forma, transformar expresiones es simplemente recorrer listas.

```
texto ──parsear──► lista LISP ──► evaluar      ──► número
                        │    ──► simplificar  ──► lista ──a-infijo──► texto
                        └────► derivar      ──► lista ──a-infijo──► texto
```

| Archivo | Responsabilidad |
|---|---|
| [`src/paquete.lisp`](calculadora/src/paquete.lisp) | Paquete `calculadora` y funciones exportadas. |
| [`src/nucleo.lisp`](calculadora/src/nucleo.lisp) | Errores, constantes, funciones conocidas y potencias exactas. |
| [`src/evaluador.lisp`](calculadora/src/evaluador.lisp) | Valor numérico de una expresión, con variables. |
| [`src/simplificador.lisp`](calculadora/src/simplificador.lisp) | Simplificación en dos fases (ver abajo). |
| [`src/derivador.lisp`](calculadora/src/derivador.lisp) | Reglas de la suma, del producto, de la potencia y de la cadena. |
| [`src/infijo.lisp`](calculadora/src/infijo.lisp) | Tokenizador, analizador de descenso recursivo e impresión con los paréntesis justos. |
| [`src/repl.lisp`](calculadora/src/repl.lisp) | Menú interactivo. |
| [`pruebas/pruebas.lisp`](calculadora/pruebas/pruebas.lisp) | 130 pruebas automáticas. |

**Simplificación en dos fases.** Primero la expresión se lleva a una
*forma canónica* que solo usa `+`, `*`, `^` y funciones (`a - b` pasa a
`a + (-1)*b`, `a / b` pasa a `a * b^-1` y `sqrt(a)` pasa a `a^(1/2)`).
Con menos operadores hay menos reglas, y es fácil juntar términos
semejantes (`2x + 3x`) y potencias de la misma base (`x * x^2`). Después,
la expresión se *embellece* para volver a mostrar restas, divisiones y
raíces.

**Identidades trigonométricas.** El simplificador conoce:

| Identidad | Ejemplo |
|---|---|
| Pitagórica: `sin²u + cos²u = 1` | `x sin(x)^2 + x cos(x)^2` da `x`; `1 - sin(x)^2` da `cos(x)^2` |
| Ángulo doble: `2 sin u cos u = sin 2u` y `cos²u - sin²u = cos 2u` | `2sin(x)cos(x)` da `sin(2*x)` |
| Tangente: `tan u = sin u / cos u` | `tan(x)*cos(x)` da `sin(x)` y `sin(x)^2/cos(x)^2` da `tan(x)^2` |
| Paridad: `sin(-u) = -sin u` y `cos(-u) = cos u` | `sin(x) + sin(-x)` da `0` |
| Ángulos notables: `0, π/6, π/4, π/3, π/2` y sus equivalentes en los cuatro cuadrantes | `sin(3pi/2)` da `-1` y `cos(pi/4)` da `sqrt(2)/2` |

En la forma canónica, `tan(u)` se guarda como `sin(u) * cos(u)^-1`, así
que se simplifica junto con senos y cosenos. Al mostrar el resultado, los
cocientes `sin/cos` vuelven a escribirse como `tan`. Las identidades de
suma se buscan entre pares de términos que comparten el mismo argumento
`u` y el mismo factor común `R` (`R sin²u + R cos²u = R`).

**Derivación.** Como se deriva la forma canónica, bastan pocas reglas:
la de la suma, la del producto, la de la potencia (con exponente
constante, base constante o ambos variables) y la de la cadena para
`sin cos tan exp ln`. El resultado se simplifica al final.

### Limitaciones

- No expande productos: `(x+1)^2 - x^2` se deja igual y no pasa a `2*x + 1`.
- Solo aplica las identidades trigonométricas de la tabla. No usa, por
  ejemplo, `sin(a + b)` ni `1 + tan²u = 1/cos²u`, y `sin(x)cos(x)` se deja
  igual para no introducir la fracción `sin(2x)/2`.
- Trabaja solo con números reales.

## Ejercicios anteriores

La carpeta [`ejercicios/`](ejercicios) tiene los primeros programas del
curso:

- `DeberLISP.lisp`: pide nombre, apellido y correo, los guarda en un archivo y lo muestra.
- `squareAndCub.lisp`: cuadrados del 1 al 10 y cubos del 5 y el 7.
- `Tarea1 Segundo Parcial.txt`: preguntas sobre paso de parámetros (por valor, por referencia y por valor-resultado).
