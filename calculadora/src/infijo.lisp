;;;; infijo.lisp
;;;; Traducción entre notación matemática ("2*x + 1") y listas de LISP
;;;; ((+ (* 2 x) 1)).
;;;;
;;;; Gramática (descenso recursivo, de menor a mayor precedencia):
;;;;   expresion := termino  (("+" | "-") termino)*
;;;;   termino   := unario   (("*" | "/") unario)*
;;;;   unario    := "-" unario | potencia
;;;;   potencia  := primario ("^" unario)?          ; asocia a la derecha
;;;;   primario  := numero | variable | funcion "(" expresion ")"
;;;;              | "(" expresion ")"
;;;;
;;;; Se acepta multiplicación implícita: 2x, 3(x+1), (x+1)(x-1).

(in-package :calculadora)

;;; ==================================================================
;;; Tokenizador
;;; ==================================================================

(defun leer-numero (texto inicio)
  "Lee un número desde INICIO. Devuelve (VALUES numero siguiente-posicion)."
  (let* ((fin (or (position-if-not (lambda (c) (or (digit-char-p c) (char= c #\.)))
                                   texto :start inicio)
                  (length texto)))
         (cadena (subseq texto inicio fin))
         (punto (position #\. cadena)))
    (when (or (> (count #\. cadena) 1) (string= cadena "."))
      (fallar "Número mal escrito: ~A" cadena))
    (values
     (if punto
         (let* ((entera (subseq cadena 0 punto))
                (decimal (subseq cadena (1+ punto)))
                (valor (+ (if (string= entera "") 0 (parse-integer entera))
                          (if (string= decimal "")
                              0
                              (/ (parse-integer decimal) (expt 10 (length decimal)))))))
           (coerce valor 'double-float))
         (parse-integer cadena))
     fin)))

(defun tokenizar (texto)
  "Convierte TEXTO en una lista de tokens: números, símbolos y caracteres
de operadores. \"2*sin(x)\" => (2 #\\* SIN #\\( X #\\))"
  (let ((tokens '())
        (i 0)
        (n (length texto)))
    (loop while (< i n)
          do (let ((c (char texto i)))
               (cond ((member c '(#\Space #\Tab #\Return #\Newline))
                      (incf i))
                     ((or (digit-char-p c) (char= c #\.))
                      (multiple-value-bind (numero siguiente) (leer-numero texto i)
                        (push numero tokens)
                        (setf i siguiente)))
                     ((alpha-char-p c)
                      (let ((fin (or (position-if-not (lambda (d) (or (alphanumericp d) (char= d #\_)))
                                                      texto :start i)
                                     n)))
                        (push (intern (string-upcase (subseq texto i fin)) :calculadora) tokens)
                        (setf i fin)))
                     ((find c "+-*/^()")
                      (push c tokens)
                      (incf i))
                     (t (fallar "Carácter inesperado: '~A'" c)))))
    (insertar-multiplicaciones (nreverse tokens))))

(defun insertar-multiplicaciones (tokens)
  "Agrega los * implícitos: 2x => 2*x, 2(x) => 2*(x), (a)(b) => (a)*(b)."
  (loop for (actual siguiente) on tokens
        collect actual
        when (and siguiente
                  (let ((izq-ok (or (numberp actual)
                                    (and (symbolp actual) (not (funcion-p actual)))
                                    (eql actual #\))))
                        (der-ok (or (symbolp siguiente)
                                    (eql siguiente #\()
                                    (and (numberp siguiente) (not (numberp actual))))))
                    (and izq-ok der-ok)))
          collect #\*))

;;; ==================================================================
;;; Analizador sintáctico
;;; ==================================================================

(defvar *tokens* '()
  "Tokens que faltan por leer.")

(defun ver () (first *tokens*))
(defun consumir () (pop *tokens*))

(defun esperar (caracter)
  (unless (eql (consumir) caracter)
    (fallar (if (eql caracter #\))
                "Falta un paréntesis de cierre ')'."
                (format nil "Se esperaba '~A'." caracter)))))

(defun parsear (texto)
  "Convierte un texto en notación matemática a una expresión LISP.

  (parsear \"2x^2 - sin(x)/3\")  =>  (- (* 2 (^ x 2)) (/ (sin x) 3))"
  (let ((*tokens* (tokenizar texto)))
    (when (null *tokens*)
      (fallar "La expresión está vacía."))
    (let ((resultado (p-expresion)))
      (when *tokens*
        (fallar (if (eql (ver) #\))
                    "Hay un paréntesis ')' de más."
                    (format nil "No entiendo lo que sigue después de la expresión: '~A'"
                            (token-texto (ver))))))
      resultado)))

(defun token-texto (token)
  (if (symbolp token) (nombre token) (princ-to-string token)))

(defun combinar (operador izquierda derecha)
  "Une operaciones encadenadas: a+b+c => (+ a b c), a-b-c => (- a b c)."
  (if (and (es-op izquierda operador)
           (or (member operador '(+ *))
               (cddr izquierda)))       ; no confundir con el menos unario
      (append izquierda (list derecha))
      (list operador izquierda derecha)))

(defun p-expresion ()
  (let ((izquierda (p-termino)))
    (loop while (member (ver) '(#\+ #\-))
          do (let ((operador (if (eql (consumir) #\+) '+ '-)))
               (setf izquierda (combinar operador izquierda (p-termino)))))
    izquierda))

(defun p-termino ()
  (let ((izquierda (p-unario)))
    (loop while (member (ver) '(#\* #\/))
          do (let ((operador (if (eql (consumir) #\*) '* '/)))
               (setf izquierda (combinar operador izquierda (p-unario)))))
    izquierda))

(defun p-unario ()
  (cond ((eql (ver) #\-)
         (consumir)
         (let ((x (p-unario)))
           (if (numberp x) (- x) (list '- x))))
        ((eql (ver) #\+)
         (consumir)
         (p-unario))
        (t (p-potencia))))

(defun p-potencia ()
  (let ((base (p-primario)))
    (if (eql (ver) #\^)
        (progn (consumir)
               (list '^ base (p-unario)))
        base)))

(defun p-primario ()
  (let ((token (consumir)))
    (cond ((null token)
           (fallar "La expresión está incompleta."))
          ((numberp token)
           token)
          ((eql token #\()
           (prog1 (p-expresion) (esperar #\))))
          ((funcion-p token)
           (unless (eql (ver) #\()
             (fallar "Después de ~A va un paréntesis: ~A(...)" (nombre token) (nombre token)))
           (consumir)
           (prog1 (list token (p-expresion)) (esperar #\))))
          ((symbolp token)
           token)
          (t (fallar "No esperaba '~A' aquí." token)))))

;;; ==================================================================
;;; Impresión en notación matemática
;;; ==================================================================

(defun a-infijo (expresion)
  "Convierte una expresión LISP en texto matemático.

  (a-infijo '(+ (* 2 (^ x 2)) (- x)))  =>  \"2*x^2 + (-x)\""
  (let ((*read-default-float-format* 'double-float))
    (imprimir expresion)))

(defun negativo-p (expresion)
  (or (and (realp expresion) (minusp expresion))
      (menos-unario-p expresion)))

(defun precedencia (expresion)
  (cond ((negativo-p expresion) 3)
        ((typep expresion 'ratio) 2)       ; 1/2 se ve como una división
        ((atom expresion) 9)
        (t (case (first expresion)
             (+ 1)
             (- 1)                          ; el unario ya se trató arriba
             ((* /) 2)
             (^ 4)
             (otherwise 9)))))

(defun envolver (expresion minimo primero)
  "Imprime EXPRESION y le pone paréntesis si su precedencia es menor que
MINIMO, o si es negativa y no va al inicio (x*(-2), no x*-2)."
  (let ((texto (imprimir expresion)))
    (if (or (< (precedencia expresion) minimo)
            (and (not primero) (negativo-p expresion)))
        (format nil "(~A)" texto)
        texto)))

(defun unir (cadenas separador)
  (format nil (concatenate 'string "~{~A~^" separador "~}") cadenas))

(defun imprimir-operandos (args minimo-primero minimo-resto)
  (loop for a in args
        for i from 0
        collect (envolver a (if (= i 0) minimo-primero minimo-resto) (= i 0))))

(defun imprimir (e)
  (cond ((symbolp e) (nombre e))
        ((numberp e) (princ-to-string e))
        ((consp e)
         (let ((args (rest e)))
           (case (first e)
             (+ (unir (imprimir-operandos args 1 1) " + "))
             (- (if (rest args)
                    (unir (imprimir-operandos args 1 2) " - ")
                    (let ((a (first args)))
                      (concatenate 'string "-"
                                   (if (negativo-p a)
                                       (format nil "(~A)" (imprimir a))
                                       (envolver a 2 t))))))
             (* (unir (imprimir-operandos args 2 2) "*"))
             (/ (unir (imprimir-operandos args 2 3) "/"))
             (^ (format nil "~A^~A"
                        (envolver (first args) 5 t)
                        (envolver (second args) 4 nil)))
             (otherwise
              (format nil "~A(~A)" (nombre (first e)) (unir (mapcar #'imprimir args) ", "))))))
        (t (princ-to-string e))))
