;;;; derivador.lisp
;;;; Derivación simbólica.
;;;;
;;;; Se deriva la forma canónica (solo + * ^ y funciones), así que bastan
;;;; las reglas de la suma, del producto, de la potencia y de la cadena.

(in-package :calculadora)

(defun derivar (expresion &optional (variable 'x))
  "Derivada de EXPRESION respecto de VARIABLE, ya simplificada.

  (derivar '(^ x 3))          =>  (* 3 (^ x 2))
  (derivar '(* x y) 'y)       =>  x"
  (unless (and variable (symbolp variable) (not (funcion-p variable)))
    (fallar "~A no es una variable válida." variable))
  (simplificar (canonizar (derivada (canonizar expresion) variable))))

(defun depende-de-p (expresion variable)
  "¿Aparece VARIABLE dentro de EXPRESION?"
  (cond ((eq expresion variable) t)
        ((consp expresion)
         (some (lambda (a) (depende-de-p a variable)) (rest expresion)))
        (t nil)))

(defun derivada (e x)
  "Aplica las reglas de derivación sobre la forma canónica E.
El resultado no está simplificado."
  (cond
    ;; d/dx c = 0      d/dx x = 1      d/dx y = 0
    ((numberp e) 0)
    ((symbolp e) (if (eq e x) 1 0))
    ;; Regla de la suma: (u + v)' = u' + v'
    ((es-op e '+)
     (cons '+ (mapcar (lambda (u) (derivada u x)) (rest e))))
    ;; Regla del producto: (u v w)' = u' v w + u v' w + u v w'
    ((es-op e '*)
     (let ((factores (rest e)))
       (cons '+ (loop for i from 0 below (length factores)
                      collect (cons '* (loop for f in factores
                                             for j from 0
                                             collect (if (= i j) (derivada f x) f)))))))
    ;; Potencias
    ((es-op e '^)
     (let ((u (second e)) (v (third e)))
       (cond
         ;; (u^n)' = n u^(n-1) u'
         ((not (depende-de-p v x))
          (list '* v (list '^ u (list '+ v -1)) (derivada u x)))
         ;; (a^v)' = a^v ln(a) v'
         ((not (depende-de-p u x))
          (list '* e (list 'ln u) (derivada v x)))
         ;; (u^v)' = u^v (v' ln(u) + v u'/u)
         (t
          (list '* e (list '+
                           (list '* (derivada v x) (list 'ln u))
                           (list '* v (derivada u x) (list '^ u -1))))))))
    ;; Funciones (regla de la cadena)
    ((consp e)
     (let* ((u (second e))
            (du (derivada u x)))
       (case (first e)
         (sin (list '* (list 'cos u) du))
         (cos (list '* -1 (list 'sin u) du))
         (tan (list '* (list '^ (list 'cos u) -2) du))
         (exp (list '* e du))
         (ln  (list '* (list '^ u -1) du))
         (otherwise (fallar "No sé derivar ~A." (nombre (first e)))))))
    (t (fallar "Expresión inválida: ~S" e))))
