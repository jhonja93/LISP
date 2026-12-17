;;;; evaluador.lisp
;;;; Calcula el valor numérico de una expresión.

(in-package :calculadora)

(defun evaluar (expresion &optional entorno)
  "Devuelve el valor numérico de EXPRESION.
ENTORNO es una lista de asociación con los valores de las variables,
por ejemplo ((x . 3) (y . 1/2)).

  (evaluar '(+ (* 2 x) 1) '((x . 5)))  =>  11"
  (cond ((numberp expresion)
         expresion)
        ((and expresion (symbolp expresion))
         (let ((par (or (assoc expresion entorno)
                        (assoc expresion *constantes*))))
           (if par
               (cdr par)
               (fallar "La variable ~A no tiene valor." (nombre expresion)))))
        ((consp expresion)
         (aplicar (first expresion)
                  (mapcar (lambda (arg) (evaluar arg entorno))
                          (rest expresion))))
        (t
         (fallar "Expresión inválida: ~S" expresion))))

(defun aplicar (operador argumentos)
  "Aplica OPERADOR a ARGUMENTOS, que ya son números."
  (case operador
    (+ (apply #'+ argumentos))
    (* (apply #'* argumentos))
    (- (when (null argumentos)
         (fallar "La resta necesita al menos un argumento."))
       (apply #'- argumentos))
    (/ (when (null argumentos)
         (fallar "La división necesita al menos un argumento."))
       ;; (/ x) significa 1/x; (/ a b c) divide a entre b y c.
       (when (some #'zerop (if (rest argumentos) (rest argumentos) argumentos))
         (fallar "División para cero."))
       (apply #'/ argumentos))
    (^ (unless (= (length argumentos) 2)
         (fallar "^ necesita exactamente dos argumentos."))
       (potencia (first argumentos) (second argumentos)))
    (sqrt (let ((x (argumento-unico operador argumentos)))
            (when (minusp x)
              (fallar "La raíz cuadrada de un número negativo no es real."))
            (potencia x 1/2)))
    (ln (let ((x (argumento-unico operador argumentos)))
          (unless (plusp x)
            (fallar "ln solo está definido para números positivos."))
          (log (flotante x))))
    (sin (sin (flotante (argumento-unico operador argumentos))))
    (cos (cos (flotante (argumento-unico operador argumentos))))
    (tan (tan (flotante (argumento-unico operador argumentos))))
    (exp (exp (flotante (argumento-unico operador argumentos))))
    (otherwise
     (fallar "Operación desconocida: ~A" (nombre operador)))))

(defun potencia (base exponente)
  "BASE^EXPONENTE para números reales, exacta cuando se puede."
  ;; Un exponente flotante con valor entero (2.0) se trata como entero.
  (when (and (floatp exponente) (= exponente (fround exponente)))
    (setf exponente (round exponente)))
  (cond ((and (zerop base) (minusp exponente))
         (fallar "División para cero (0 elevado a un exponente negativo)."))
        ((and (minusp base) (not (integerp exponente)))
         (fallar "Una base negativa con exponente fraccionario no da un número real."))
        (t
         (or (potencia-exacta base exponente)
             (expt (flotante base) (flotante exponente))))))
