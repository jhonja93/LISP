# LISP

Proyectos en Common Lisp de la universidad.

| Proyecto | Descripción |
|---|---|
| [Calculadora simbólica](calculadora/) | Evalúa, simplifica y deriva expresiones algebraicas, con identidades trigonométricas. |
| [Sistema experto](sistema-experto/) | Diagnostica fallas de aires acondicionados con reglas y encadenamiento hacia atrás, y explica su razonamiento. |
| [Ejercicios](ejercicios/) | Primeros programas del curso. |

## Requisitos

Se necesita una implementación de Common Lisp. Los proyectos se probaron
con [SBCL](https://www.sbcl.org/) 2.6.

```bash
# Windows
winget install SBCL.SBCL
# macOS
brew install sbcl
# Debian / Ubuntu
sudo apt install sbcl
```

## Uso rápido

Desde la raíz del repositorio:

```bash
sbcl --script calculadora/iniciar.lisp       # calculadora
sbcl --script sistema-experto/iniciar.lisp   # sistema experto

# Pruebas
sbcl --script calculadora/pruebas/pruebas.lisp
sbcl --script sistema-experto/pruebas/pruebas.lisp
```

## Ejercicios

La carpeta [`ejercicios/`](ejercicios) tiene los primeros programas del
curso:

- `DeberLISP.lisp`: pide nombre, apellido y correo, los guarda en un archivo y lo muestra.
- `squareAndCub.lisp`: cuadrados del 1 al 10 y cubos del 5 y el 7.
- `Tarea1 Segundo Parcial.txt`: preguntas sobre paso de parámetros (por valor, por referencia y por valor-resultado).
