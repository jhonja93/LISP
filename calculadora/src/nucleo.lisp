;;;; nucleo.lisp
;;;; Piezas compartidas por todos los módulos: errores, constantes,
;;;; funciones conocidas y aritmética exacta.

(in-package :calculadora)

;;; ------------------------------------------------------------------
;;; Errores
;;; ------------------------------------------------------------------

(define-condition error-calculadora (error)
  ((mensaje :initarg :mensaje :reader mensaje-error))
  (:report (lambda (condicion flujo)
             (write-string (mensaje-error condicion) flujo)))
  (:documentation "Error esperado: entrada inválida o cálculo imposible."))

(defun fallar (control &rest argumentos)
  "Señala un ERROR-CALCULADORA con un mensaje en formato FORMAT."
  (error 'error-calculadora :mensaje (apply #'format nil control argumentos)))

;;; ------------------------------------------------------------------
;;; Vocabulario de las expresiones
;;;
;;; Una expresión es:
;;;   - un número                      3, 1/2, 2.5
;;;   - un símbolo (variable/constante) x, y, pi, e
;;;   - una lista (operador args...)   (+ x 1), (^ x 2), (sin x)
;;;
;;; Operadores: + - * / ^   Funciones: sin cos tan exp ln sqrt
;;; ------------------------------------------------------------------

(defparameter *funciones* '(sin cos tan exp ln sqrt)
  "Funciones de un argumento que entiende la calculadora.")

(defparameter *constantes*
  (list (cons 'pi (coerce pi 'double-float))
        (cons 'e (exp 1d0)))
  "Constantes con nombre y su valor numérico.")

(defun funcion-p (simbolo)
  (and (symbolp simbolo) (member simbolo *funciones*) t))

(defun es-op (expresion operador)
  "¿EXPRESION es una lista cuyo operador es OPERADOR?"
  (and (consp expresion) (eq (first expresion) operador)))

(defun nombre (simbolo)
  (string-downcase (princ-to-string simbolo)))

(defun argumento-unico (operador argumentos)
  (unless (= (length argumentos) 1)
    (fallar "~A necesita exactamente un argumento." (nombre operador)))
  (first argumentos))

;;; ------------------------------------------------------------------
;;; Aritmética exacta
;;; ------------------------------------------------------------------

(defun flotante (x)
  "Convierte racionales a doble precisión; deja igual a los flotantes."
  (if (rationalp x) (coerce x 'double-float) x))

(defun raiz-entera (n k)
  "Si N (entero >= 0) tiene raíz K-ésima entera, la devuelve; si no, NIL."
  (let ((r (ignore-errors
            (round (expt (coerce n 'double-float) (/ 1d0 k))))))
    (when (and r (= (expt r k) n))
      r)))

(defun potencia-exacta (base exponente)
  "Calcula BASE^EXPONENTE sin perder exactitud cuando es posible.
Ejemplos: 2^10 = 1024, 4^(1/2) = 2, (9/4)^(1/2) = 3/2.
Devuelve NIL si el resultado no es racional (por ejemplo 2^(1/2))."
  (cond ((integerp exponente)
         (expt base exponente))
        ((and (typep exponente 'ratio) (rationalp base) (>= base 0))
         (let ((num (raiz-entera (numerator base) (denominator exponente)))
               (den (raiz-entera (denominator base) (denominator exponente))))
           (when (and num den)
             (expt (/ num den) (numerator exponente)))))
        (t nil)))
