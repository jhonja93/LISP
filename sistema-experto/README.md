# Sistema experto: diagnóstico de aires acondicionados

Un sistema experto basado en reglas que diagnostica fallas comunes de
aires acondicionados tipo split. Hace preguntas, deduce con sus reglas las
causas más probables y puede explicar su razonamiento.

```
¿Los filtros de la unidad interior están sucios o tienen polvo acumulado?
  1. si
  2. no
  0. No lo sé
  ?. ¿Por qué me lo pregunta?
Respuesta: ?
  Estoy probando la regla
    R08: SI refrigeracion = deficiente Y filtro sucio = si ENTONCES diagnostico = filtro sucio
  Si se cumple, concluyo: diagnostico = filtro sucio.
...
=== Resultado: 1 posible falla ===

  * Filtros sucios
    Urgencia: baja   |   Requiere técnico: no
    El polvo bloquea el paso del aire: el equipo enfría menos y el serpentín se puede congelar y gotear.
    Qué hacer: Lava los filtros con agua y jabón suave, déjalos secar y vuelve a colocarlos.

¿Quieres ver cómo llegué a esta conclusión? (s/n): s
  Regla aplicada:
    R08: SI refrigeracion = deficiente Y filtro sucio = si ENTONCES diagnostico = filtro sucio
  Porque:
    - refrigeracion = deficiente  (deducido con la regla R07)
      - problema = no enfria  (lo respondió usted)
      - sale aire = si  (lo respondió usted)
      - modo frio = si  (lo respondió usted)
    - filtro sucio = si  (lo respondió usted)
```

## Qué sabe

Conoce **16 fallas** y las organiza en **20 reglas**, según el problema
principal:

| Problema | Fallas que puede detectar |
|---|---|
| No enciende | Cortocircuito, sin energía, control remoto, tarjeta electrónica |
| No enfría | Ventilador interior, configuración incorrecta, filtros sucios, compresor o capacitor, unidad exterior sucia, falta de refrigerante |
| Gotea agua | Drenaje tapado, filtros sucios, falta de refrigerante |
| Hace ruido | Pieza suelta, rodamientos gastados, compresor que no arranca, vibración |
| Mal olor | Hongos o bacterias, falla eléctrica grave |

Cada falla incluye una descripción, qué hacer, su urgencia y si requiere un
técnico. Si encuentra varias, muestra primero las más urgentes.

> Es una herramienta educativa: ante cualquier riesgo eléctrico, apaga el
> equipo y llama a un técnico.

## Cómo usarlo

Desde la raíz del repositorio (ver [cómo instalar SBCL](../README.md#requisitos)):

```bash
# Menú interactivo
sbcl --script sistema-experto/iniciar.lisp

# Pruebas automáticas
sbcl --script sistema-experto/pruebas/pruebas.lisp
```

## Cómo funciona

El sistema tiene las tres partes clásicas de un sistema experto:

| Parte | Archivo | Qué hace |
|---|---|---|
| Base de conocimiento | [`src/base-conocimiento.lisp`](src/base-conocimiento.lisp) | Preguntas, reglas y fallas del dominio. |
| Motor de inferencia | [`src/motor.lisp`](src/motor.lisp) | Encadenamiento hacia atrás, memoria de trabajo y verificación de la base. |
| Explicaciones | [`src/explicaciones.lisp`](src/explicaciones.lisp) | Respuestas a «¿por qué?» y «¿cómo?». |
| Interfaz | [`src/interfaz.lisp`](src/interfaz.lisp) | Menú y preguntas por consola. |

### Reglas como datos

Las reglas se escriben con macros, casi en lenguaje natural:

```lisp
(defregla R07
  :si ((problema no-enfria) (sale-aire si) (modo-frio si))
  :entonces (refrigeracion deficiente))

(defregla R08
  :si ((refrigeracion deficiente) (filtro-sucio si))
  :entonces (diagnostico filtro-sucio))
```

`R07` es una **regla intermedia**: no concluye un diagnóstico sino un hecho
nuevo (`refrigeracion deficiente`) que usan otras reglas. El motor no sabe
nada de aires acondicionados, así que se puede usar con otro tema
escribiendo otra base. Las pruebas lo hacen con una pequeña base de
animales.

### Encadenamiento hacia atrás

Para averiguar el valor de un atributo, el motor:

1. Lo busca en la **memoria de trabajo**, donde guarda todo lo que ya sabe
   de la consulta. Así nunca pregunta dos veces lo mismo.
2. Si no lo encuentra, prueba las **reglas que lo concluyen**. Probar una
   regla significa averiguar sus condiciones con este mismo procedimiento,
   de forma recursiva.
3. Si ninguna regla sirve, **le pregunta al usuario**.

Las condiciones se revisan en orden y se deja de probar una regla en la
primera condición que falla. Por eso solo se hacen las preguntas
necesarias: si el problema es que gotea, nunca pregunta por el control
remoto.

### Explicaciones

- **¿Por qué?** Mientras pregunta, el motor guarda una pila de las reglas
  que está probando. Con `?` se muestra esa pila: qué regla necesita el dato
  y qué concluiría.
- **¿Cómo?** Cada hecho recuerda su origen: si lo respondió el usuario o se
  dedujo con una regla. La explicación recorre ese árbol hasta llegar a las
  respuestas del usuario.

### Verificación de la base

`(verificar-base)` revisa que la base sea consistente:

- que cada atributo usado en una regla se pueda preguntar o deducir;
- que las respuestas usadas en las reglas sean opciones de la pregunta;
- que cada diagnóstico esté descrito y que alguna regla lo concluya;
- que no haya preguntas sin usar.

Las pruebas exigen que no encuentre ningún problema.

## Limitaciones

- Las respuestas son categóricas (sí o no). No maneja grados de certeza
  como los factores de certeza de MYCIN.
- Cada atributo tiene un solo valor por consulta, salvo el diagnóstico.
