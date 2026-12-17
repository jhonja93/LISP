;;;; repl.lisp
;;;; Menú interactivo de la calculadora.

(in-package :calculadora)

(defvar *variables* '()
  "Variables definidas por el usuario: lista de (simbolo . valor).")

;;; ------------------------------------------------------------------
;;; Entrada y salida
;;; ------------------------------------------------------------------

(defun leer-linea (mensaje)
  "Muestra MENSAJE y lee una línea. Devuelve :FIN si se acabó la entrada."
  (format t "~A" mensaje)
  (finish-output)
  (let ((linea (read-line *standard-input* nil :fin)))
    (if (eq linea :fin)
        :fin
        (string-trim '(#\Space #\Tab #\Return) linea))))

(defun forma-lisp (expresion)
  "Texto de EXPRESION como lista de LISP, en minúsculas."
  (let ((*package* (find-package :calculadora))
        (*print-case* :downcase)
        (*read-default-float-format* 'double-float))
    (prin1-to-string expresion)))

(defun formatear-numero (n)
  (let ((*read-default-float-format* 'double-float))
    (if (typep n 'ratio)
        (format nil "~A  (aprox. ~,6F)" n n)
        (princ-to-string n))))

(defun mostrar-resultado (expresion)
  (format t "~&  Resultado:   ~A~%" (a-infijo expresion))
  (format t "  Forma LISP:  ~A~%" (forma-lisp expresion)))

(defun titulo (texto)
  (format t "~&~%--- ~A ---~%" texto))

;;; ------------------------------------------------------------------
;;; Opciones del menú
;;; ------------------------------------------------------------------

(defun opcion-evaluar ()
  (titulo "Evaluar")
  (let ((texto (leer-linea "Expresión: ")))
    (unless (eq texto :fin)
      (let ((expresion (parsear texto)))
        (format t "  Forma LISP:  ~A~%" (forma-lisp expresion))
        (format t "  Valor:       ~A~%"
                (formatear-numero (evaluar expresion *variables*)))))))

(defun opcion-simplificar ()
  (titulo "Simplificar")
  (let ((texto (leer-linea "Expresión: ")))
    (unless (eq texto :fin)
      (mostrar-resultado (simplificar (parsear texto))))))

(defun leer-variable (texto)
  "Convierte TEXTO en un símbolo de variable válido."
  (let ((tokens (tokenizar texto)))
    (unless (and (= (length tokens) 1)
                 (symbolp (first tokens))
                 (first tokens)
                 (not (funcion-p (first tokens))))
      (fallar "'~A' no es un nombre de variable válido." texto))
    (first tokens)))

(defun opcion-derivar ()
  (titulo "Derivar")
  (let ((texto (leer-linea "Expresión: ")))
    (unless (eq texto :fin)
      (let* ((expresion (parsear texto))
             (respuesta (leer-linea "Respecto de qué variable [x]: "))
             (variable (if (or (eq respuesta :fin) (string= respuesta ""))
                           'x
                           (leer-variable respuesta))))
        (format t "  d/d~A [ ~A ]~%" (nombre variable) (a-infijo expresion))
        (mostrar-resultado (derivar expresion variable))))))

(defun opcion-asignar ()
  (titulo "Asignar variable")
  (format t "Escribe nombre = valor, por ejemplo:  x = 3   o   r = sqrt(2)/2~%")
  (let ((texto (leer-linea "> ")))
    (unless (eq texto :fin)
      (let ((igual (position #\= texto)))
        (unless igual
          (fallar "Falta el signo '='."))
        (let* ((variable (leer-variable (subseq texto 0 igual)))
               (valor (evaluar (parsear (subseq texto (1+ igual))) *variables*)))
          (setf *variables* (cons (cons variable valor)
                                  (remove variable *variables* :key #'car)))
          (format t "  ~A = ~A~%" (nombre variable) (formatear-numero valor)))))))

(defun opcion-ver-variables ()
  (titulo "Variables")
  (if (null *variables*)
      (format t "  (no hay variables definidas)~%")
      (loop for (variable . valor) in (reverse *variables*)
            do (format t "  ~A = ~A~%" (nombre variable) (formatear-numero valor))))
  (format t "  Constantes: pi, e~%"))

(defun opcion-ayuda ()
  (titulo "Ayuda")
  (format t "~
  Operadores:  +  -  *  /  ^  y paréntesis
  Funciones:   sin  cos  tan  exp  ln  sqrt
  Constantes:  pi  e
  Se puede omitir el * : 2x, 3(x+1), (x+1)(x-1)

  Ejemplos:
    Evaluar      2^10 - 1/4            =>  4095/4
    Simplificar  x + x + 3x            =>  5*x
    Simplificar  (x^2)^3 * x / x^4     =>  x^3
    Derivar      x^2 sin(x)            =>  2*x*sin(x) + x^2*cos(x)
    Derivar      ln(x^2 + 1)           =>  2*x/(x^2 + 1)

  Identidades trigonométricas:
    Simplificar  sin(x)^2 + cos(x)^2   =>  1
    Simplificar  2sin(x)cos(x)         =>  sin(2*x)
    Simplificar  tan(x)*cos(x)         =>  sin(x)
    Simplificar  cos(5pi/6)            =>  -sqrt(3)/2
"))

;;; ------------------------------------------------------------------
;;; Bucle principal
;;; ------------------------------------------------------------------

(defparameter *menu*
  '(("1" "Evaluar una expresión" opcion-evaluar)
    ("2" "Simplificar una expresión" opcion-simplificar)
    ("3" "Derivar una expresión" opcion-derivar)
    ("4" "Asignar una variable" opcion-asignar)
    ("5" "Ver variables" opcion-ver-variables)
    ("6" "Ayuda y ejemplos" opcion-ayuda)
    ("0" "Salir" nil)))

(defun mostrar-menu ()
  (format t "~&~%==========  CALCULADORA SIMBÓLICA  ==========~%")
  (loop for (tecla texto) in *menu*
        do (format t "  ~A. ~A~%" tecla texto)))

(defun iniciar ()
  "Inicia el menú interactivo."
  (format t "~&Bienvenido. Escribe las expresiones en notación matemática.~%")
  (loop
    (mostrar-menu)
    (let* ((tecla (leer-linea "Opción: "))
           (opcion (and (stringp tecla) (assoc tecla *menu* :test #'string=))))
      (cond ((or (eq tecla :fin) (equal tecla "0"))
             (format t "~&¡Hasta luego!~%")
             (return))
            ((null opcion)
             (format t "~&Opción no válida.~%"))
            (t
             (handler-case (funcall (third opcion))
               (error-calculadora (c)
                 (format t "~&  Error: ~A~%" c))
               (arithmetic-error (c)
                 (format t "~&  Error aritmético: ~A~%" c))))))))
