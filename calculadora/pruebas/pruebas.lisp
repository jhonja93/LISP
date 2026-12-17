;;;; pruebas.lisp
;;;; Pruebas automáticas de la calculadora.
;;;;
;;;;   sbcl --script calculadora/pruebas/pruebas.lisp
;;;;
;;;; Termina con código 0 si todo pasa y 1 si algo falla.

(load (merge-pathnames "../cargar.lisp" *load-truename*))

(in-package :calculadora)

;;; ------------------------------------------------------------------
;;; Mini marco de pruebas
;;; ------------------------------------------------------------------

(defvar *aprobadas* 0)
(defvar *fallidas* '())

(defun comprobar (descripcion obtenido esperado &optional (prueba #'equal))
  (if (funcall prueba obtenido esperado)
      (incf *aprobadas*)
      (push (format nil "~A~%      esperado: ~S~%      obtenido: ~S"
                    descripcion esperado obtenido)
            *fallidas*)))

(defmacro probar (descripcion forma esperado &optional (prueba '#'equal))
  "Evalúa FORMA; si señala un error, la prueba falla con el mensaje."
  `(comprobar ,descripcion
              (handler-case ,forma
                (error (c) (list :error (princ-to-string c))))
              ,esperado
              ,prueba))

(defmacro probar-error (descripcion forma)
  "La prueba pasa si FORMA señala un ERROR-CALCULADORA."
  `(comprobar ,descripcion
              (handler-case (progn ,forma :sin-error)
                (error-calculadora () :error-calculadora))
              :error-calculadora))

(defun casi-igual (a b)
  (and (numberp a) (numberp b) (< (abs (- a b)) 1d-9)))

(defun valor (texto &optional entorno)
  (evaluar (parsear texto) entorno))

(defun simp (texto)
  (a-infijo (simplificar (parsear texto))))

(defun deriv (texto &optional (variable 'x))
  (a-infijo (derivar (parsear texto) variable)))

;;; ------------------------------------------------------------------
;;; Analizador (texto -> LISP)
;;; ------------------------------------------------------------------

(probar "suma y producto"       (parsear "2 + 3*x")      '(+ 2 (* 3 x)))
(probar "resta encadenada"      (parsear "a - b - c")    '(- a b c))
(probar "suma encadenada"       (parsear "a + b + c")    '(+ a b c))
(probar "potencia a la derecha" (parsear "2^3^2")        '(^ 2 (^ 3 2)))
(probar "menos antes de ^"      (parsear "-x^2")         '(- (^ x 2)))
(probar "número negativo"       (parsear "-3 + x")       '(+ -3 x))
(probar "exponente negativo"    (parsear "x^-1")         '(^ x -1))
(probar "multiplicación 2x"     (parsear "2x")           '(* 2 x))
(probar "multiplicación (a)(b)" (parsear "(x+1)(x-1)")   '(* (+ x 1) (- x 1)))
(probar "función"               (parsear "2sin(x)")      '(* 2 (sin x)))
(probar "decimales"             (parsear "0.5 + 1.25")   '(+ 0.5d0 1.25d0))
(probar "espacios"              (parsear "  x   *  y ")  '(* x y))

(probar-error "paréntesis sin cerrar" (parsear "(2 + 3"))
(probar-error "paréntesis de más"     (parsear "2 + 3)"))
(probar-error "expresión incompleta"  (parsear "2 +"))
(probar-error "expresión vacía"       (parsear "   "))
(probar-error "carácter inválido"     (parsear "2 $ 3"))
(probar-error "función sin paréntesis" (parsear "sin x"))

;;; ------------------------------------------------------------------
;;; Impresión (LISP -> texto)
;;; ------------------------------------------------------------------

(probar "paréntesis necesarios"  (a-infijo '(* (+ a b) c))       "(a + b)*c")
(probar "sin paréntesis de más"  (a-infijo '(+ a (* b c)))       "a + b*c")
(probar "resta de una suma"      (a-infijo '(- a (+ b c)))       "a - (b + c)")
(probar "división de producto"   (a-infijo '(/ a (* b c)))       "a/(b*c)")
(probar "base negativa"          (a-infijo '(^ -2 x))            "(-2)^x")
(probar "potencia de potencia"   (a-infijo '(^ (^ x 2) 3))       "(x^2)^3")
(probar "exponente fraccionario" (a-infijo '(^ x 1/2))           "x^(1/2)")
(probar "función"                (a-infijo '(sin (+ x 1)))       "sin(x + 1)")
(probar "ida y vuelta"           (a-infijo (parsear "2*x^2 - 3/(x + 1)"))
                                 "2*x^2 - 3/(x + 1)")

;;; ------------------------------------------------------------------
;;; Evaluador
;;; ------------------------------------------------------------------

(probar "precedencia"        (valor "2 + 3*4")         14)
(probar "potencia"           (valor "2^10")            1024)
(probar "fracciones exactas" (valor "1/3 + 1/6")       1/2)
(probar "raíz exacta"        (valor "sqrt(16)")        4)
(probar "raíz de fracción"   (valor "(9/4)^(1/2)")     3/2)
(probar "raíz inexacta"      (valor "sqrt(2)")         (sqrt 2d0)  #'casi-igual)
(probar "con variable"       (valor "x^2 + 1" '((x . 3)))      10)
(probar "dos variables"      (valor "x*y - y" '((x . 2) (y . 5))) 5)
(probar "constante e"        (valor "ln(e)")           1d0  #'casi-igual)
(probar "constante pi"       (valor "cos(pi)")         -1d0 #'casi-igual)
(probar "trigonometría"      (valor "sin(pi/2)")       1d0  #'casi-igual)
(probar "exp"                (valor "exp(0)")          1d0  #'casi-igual)
(probar "base negativa"      (valor "(-2)^3")          -8)

(probar-error "división para cero"    (valor "1/0"))
(probar-error "variable sin valor"    (valor "y + 1"))
(probar-error "ln de negativo"        (valor "ln(-1)"))
(probar-error "raíz de negativo"      (valor "sqrt(-4)"))
(probar-error "base negativa fracción" (valor "(-8)^(1/3)"))
(probar-error "0 a la negativa"       (valor "0^-1"))

;;; ------------------------------------------------------------------
;;; Simplificador
;;; ------------------------------------------------------------------

(probar "x + 0"            (simp "x + 0")           "x")
(probar "x * 1"            (simp "x * 1")           "x")
(probar "0 * x"            (simp "0 * x")           "0")
(probar "x + x"            (simp "x + x")           "2*x")
(probar "x * x"            (simp "x * x")           "x^2")
(probar "términos"         (simp "2x + 3x")         "5*x")
(probar "x - x"            (simp "x - x")           "0")
(probar "x / x"            (simp "x / x")           "1")
(probar "conmutativa"      (simp "x*y - y*x")       "0")
(probar "asociativa"       (simp "2*(3*x)")         "6*x")
(probar "medios"           (simp "x/2 + x/2")       "x")
(probar "doble negación"   (simp "-(-x)")           "x")
(probar "potencias"        (simp "(x^2)^3")         "x^6")
(probar "exponentes"       (simp "(x^2)^3 * x / x^4") "x^3")
(probar "raíz al cuadrado" (simp "sqrt(x)^2")       "x")
(probar "ln de e^x"        (simp "ln(e^x)")         "x")
(probar "exp de ln"        (simp "exp(ln(y))")      "y")
(probar "constantes"       (simp "2 + 3 + x - 1")   "x + 4")
(probar "producto de potencia" (simp "(2x)^2")      "4*x^2")
(probar "resta legible"    (simp "x - 3y")          "x - 3*y")
(probar "división legible" (simp "3/(4x)")          "3/(4*x)")
(probar "valores conocidos" (simp "sin(0) + cos(0) + ln(1)") "1")
(probar "sin sacar raíz"   (simp "sqrt(8)")         "sqrt(8)")
(probar "raíz exacta"      (simp "sqrt(9/4)")       "3/2")
(probar-error "dividir para cero" (simp "x/0"))

;;; ------------------------------------------------------------------
;;; Derivador
;;; ------------------------------------------------------------------

(probar "constante"       (deriv "5")                    "0")
(probar "x"               (deriv "x")                    "1")
(probar "x^2"             (deriv "x^2")                  "2*x")
(probar "polinomio"       (deriv "3x^2 + 2x + 1")        "6*x + 2")
(probar "otra variable"   (deriv "y^2")                  "0")
(probar "respecto de y"   (deriv "x*y^2" 'y)             "2*x*y")
(probar "sin"             (deriv "sin(x)")               "cos(x)")
(probar "cos"             (deriv "cos(x)")               "-sin(x)")
(probar "tan"             (deriv "tan(x)")               "tan(x)^2 + 1")
(probar "e^x"             (deriv "e^x")                  "e^x")
(probar "exp"             (deriv "exp(2x)")              "2*exp(2*x)")
(probar "ln"              (deriv "ln(x)")                "1/x")
(probar "1/x"             (deriv "1/x")                  "-1/x^2")
(probar "raíz"            (deriv "sqrt(x)")              "1/(2*sqrt(x))")
(probar "producto"        (deriv "x*sin(x)")             "sin(x) + x*cos(x)")
(probar "producto 2"      (deriv "x^2 sin(x)")           "2*x*sin(x) + x^2*cos(x)")
(probar "cociente"        (deriv "sin(x)/x")             "cos(x)/x - sin(x)/x^2")
(probar "cadena"          (deriv "sin(x^2)")             "2*x*cos(x^2)")
(probar "cadena con ln"   (deriv "ln(x^2 + 1)")          "2*x/(x^2 + 1)")
(probar "exponencial"     (deriv "2^x")                  "2^x*ln(2)")
(probar "x^x"             (deriv "x^x")                  "x^x*(ln(x) + 1)")
(probar "segunda derivada"
        (a-infijo (derivar (derivar (parsear "x^3")))) "6*x")

;;; ------------------------------------------------------------------
;;; Identidades trigonométricas
;;; ------------------------------------------------------------------

;; Pitagórica: sin^2 + cos^2 = 1
(probar "pitagórica"          (simp "sin(x)^2 + cos(x)^2")        "1")
(probar "pitagórica con coef" (simp "3sin(x)^2 + 3cos(x)^2")      "3")
(probar "pitagórica parcial"  (simp "2sin(x)^2 + cos(x)^2")       "sin(x)^2 + 1")
(probar "pitagórica con R"    (simp "x sin(x)^2 + x cos(x)^2")    "x")
(probar "pitagórica y más"    (simp "sin(y)^2 + cos(y)^2 + sin(x)") "sin(x) + 1")
(probar "argumento compuesto" (simp "sin(2x+1)^2 + cos(2x+1)^2")  "1")
(probar "argumentos distintos" (simp "sin(x)^2 + cos(y)^2")       "sin(x)^2 + cos(y)^2")
(probar "1 - sin^2"           (simp "1 - sin(x)^2")               "cos(x)^2")
(probar "1 - cos^2"           (simp "1 - cos(x)^2")               "sin(x)^2")
(probar "x - x cos^2"         (simp "x - x cos(x)^2")             "x*sin(x)^2")

;; Ángulo doble
(probar "2 sin cos"           (simp "2sin(x)cos(x)")              "sin(2*x)")
(probar "cos^2 - sin^2"       (simp "cos(x)^2 - sin(x)^2")        "cos(2*x)")
(probar "sin cos se deja"     (simp "sin(x)cos(x)")               "cos(x)*sin(x)")

;; Tangente
(probar "sin/cos"             (simp "sin(x)/cos(x)")              "tan(x)")
(probar "tan se mantiene"     (simp "tan(x)")                     "tan(x)")
(probar "tan*cos"             (simp "tan(x)*cos(x)")              "sin(x)")
(probar "sin^2/cos^2"         (simp "sin(x)^2/cos(x)^2")          "tan(x)^2")
(probar "tan/sin"             (simp "tan(x)/sin(x)")              "1/cos(x)")

;; Paridad
(probar "sin(-x)"             (simp "sin(-x)")                    "-sin(x)")
(probar "cos(-x)"             (simp "cos(-x)")                    "cos(x)")
(probar "tan(-x)"             (simp "tan(-x)")                    "-tan(x)")
(probar "sin(x) + sin(-x)"    (simp "sin(x) + sin(-x)")           "0")

;; Valores notables
(probar "sin(pi/6)"           (simp "sin(pi/6)")                  "1/2")
(probar "cos(pi/3)"           (simp "cos(pi/3)")                  "1/2")
(probar "cos(pi/4)"           (simp "cos(pi/4)")                  "sqrt(2)/2")
(probar "sin(pi/3)"           (simp "sin(pi/3)")                  "sqrt(3)/2")
(probar "sin(pi/2)"           (simp "sin(pi/2)")                  "1")
(probar "sin(3pi/2)"          (simp "sin(3pi/2)")                 "-1")
(probar "cos(2pi)"            (simp "cos(2pi)")                   "1")
(probar "sin(-pi/6)"          (simp "sin(-pi/6)")                 "-1/2")
(probar "cos(5pi/6)"          (simp "cos(5pi/6)")                 "-sqrt(3)/2")
(probar "tan(pi/4)"           (simp "tan(pi/4)")                  "1")
(probar "ángulo no notable"   (simp "sin(pi/5)")                  "sin(pi/5)")
(probar-error "tan(pi/2)"     (simp "tan(pi/2)"))

;; Derivadas que aprovechan las identidades
(probar "d sin^2"             (deriv "sin(x)^2")                  "sin(2*x)")
(probar "d sin cos"           (deriv "sin(x)cos(x)")              "cos(2*x)")
(probar "d sin^2 + cos^2"     (deriv "sin(x)^2 + cos(x)^2")       "0")

;;; ------------------------------------------------------------------
;;; Resumen
;;; ------------------------------------------------------------------

(format t "~&~%Pruebas aprobadas: ~D~%" *aprobadas*)
(when *fallidas*
  (format t "Pruebas fallidas: ~D~%~%" (length *fallidas*))
  (dolist (f (reverse *fallidas*))
    (format t "  FALLA: ~A~%~%" f)))

(finish-output)
#+sbcl (sb-ext:exit :code (if *fallidas* 1 0))
#+clisp (ext:exit (if *fallidas* 1 0))
