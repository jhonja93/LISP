;;;; simplificador.lisp
;;;; Simplificación algebraica en dos fases:
;;;;
;;;;  1. CANONIZAR: se reescribe la expresión con solo + * ^ y funciones,
;;;;     juntando términos y factores iguales:
;;;;        a - b    =>  (+ a (* -1 b))
;;;;        a / b    =>  (* a (^ b -1))
;;;;        sqrt(a)  =>  (^ a 1/2)
;;;;        x + x    =>  (* 2 x)          x * x  =>  (^ x 2)
;;;;     Con menos operadores hay menos casos y es más fácil comparar
;;;;     expresiones con EQUAL.
;;;;
;;;;  2. EMBELLECER: se vuelve a una forma cómoda de leer:
;;;;        (+ a (* -1 b))  =>  (- a b)
;;;;        (* a (^ b -1))  =>  (/ a b)
;;;;        (^ a 1/2)       =>  (sqrt a)

(in-package :calculadora)

(defun simplificar (expresion)
  "Devuelve una versión simplificada y legible de EXPRESION.

  (simplificar '(+ x x 0))        =>  (* 2 x)
  (simplificar '(* x (/ 1 x)))    =>  1"
  (embellecer (canonizar expresion)))

;;; ==================================================================
;;; Fase 1: forma canónica
;;; ==================================================================

(defun canonizar (expresion)
  (if (atom expresion)
      expresion
      (let ((operador (first expresion))
            (args (mapcar #'canonizar (rest expresion))))
        (case operador
          (+ (sumar args))
          (* (multiplicar args))
          (- (case (length args)
               (0 (fallar "La resta necesita al menos un argumento."))
               (1 (negar (first args)))
               (t (sumar (cons (first args) (mapcar #'negar (rest args)))))))
          (/ (case (length args)
               (0 (fallar "La división necesita al menos un argumento."))
               (1 (reciproco (first args)))
               (t (multiplicar (cons (first args) (mapcar #'reciproco (rest args)))))))
          (^ (unless (= (length args) 2)
               (fallar "^ necesita exactamente dos argumentos."))
             (elevar (first args) (second args)))
          (sqrt (elevar (argumento-unico operador args) 1/2))
          ((sin cos tan exp ln)
           (aplicar-funcion operador (argumento-unico operador args)))
          (otherwise
           (fallar "Operación desconocida: ~A" (nombre operador)))))))

(defun negar (x) (multiplicar (list -1 x)))
(defun reciproco (x) (elevar x -1))

(defun aplanar (operador args)
  "Sube los argumentos de sub-expresiones con el mismo OPERADOR:
(+ a (+ b c)) => (a b c)."
  (loop for a in args
        if (es-op a operador) append (rest a)
        else collect a))

;;; ------------------------------------------------------------------
;;; Suma: junta constantes y términos semejantes (2x + 3x = 5x)
;;; ------------------------------------------------------------------

(defun separar-coeficiente (termino)
  "Devuelve (VALUES coeficiente resto). (* 3 x y) => 3, (* x y)."
  (if (and (es-op termino '*) (numberp (second termino)))
      (values (second termino)
              (if (cdddr termino) (cons '* (cddr termino)) (third termino)))
      (values 1 termino)))

(defun sumar (args)
  (let ((constante 0)
        (terminos '()))                 ; lista de (base . coeficiente)
    (dolist (a (aplanar '+ args))
      (if (numberp a)
          (incf constante a)
          (multiple-value-bind (coeficiente base) (separar-coeficiente a)
            (let ((par (assoc base terminos :test #'equal)))
              (if par
                  (incf (cdr par) coeficiente)
                  (push (cons base coeficiente) terminos))))))
    (setf terminos (remove-if #'zerop (reverse terminos) :key #'cdr))
    ;; sin^2 + cos^2 = 1 y compañía. Si se aplicó alguna, se vuelve a sumar
    ;; porque el resultado puede combinarse con los demás términos.
    (let ((nuevos (identidades-trigonometricas terminos constante)))
      (when nuevos
        (return-from sumar (sumar nuevos))))
    (let ((resultado (loop for (base . coeficiente) in terminos
                           collect (multiplicar (list coeficiente base)))))
      (unless (zerop constante)
        (setf resultado (append resultado (list constante))))
      (cond ((null resultado) 0)
            ((null (rest resultado)) (first resultado))
            (t (cons '+ resultado))))))

;;; ------------------------------------------------------------------
;;; Producto: junta números y potencias de la misma base (x * x^2 = x^3)
;;; ------------------------------------------------------------------

(defun separar-potencia (factor)
  "Devuelve (VALUES base exponente). (^ x 2) => x, 2.  x => x, 1."
  (if (es-op factor '^)
      (values (second factor) (third factor))
      (values factor 1)))

(defun clave-orden (factor)
  "Clave para ordenar factores: variables, luego números, luego el resto.
Así x*y y y*x quedan iguales y se pueden combinar."
  (let ((base (separar-potencia factor)))
    (cond ((symbolp base) (concatenate 'string "0" (symbol-name base)))
          ((numberp base) (concatenate 'string "1" (princ-to-string base)))
          (t (concatenate 'string "2" (prin1-to-string base))))))

(defun multiplicar (args)
  (let ((coeficiente 1)
        (bases '())                     ; lista de (base . exponente)
        (factores '())
        (reprocesar nil))
    (dolist (a (aplanar '* args))
      (if (numberp a)
          (setf coeficiente (* coeficiente a))
          (multiple-value-bind (base exponente) (separar-potencia a)
            (let ((par (assoc base bases :test #'equal)))
              (if par
                  (setf (cdr par) (sumar (list (cdr par) exponente)))
                  (push (cons base exponente) bases))))))
    (when (zerop coeficiente)
      (return-from multiplicar 0))
    (loop for (base . exponente) in (reverse bases)
          for f = (elevar base exponente)
          do (cond ((numberp f)
                    (setf coeficiente (* coeficiente f)))
                   ((es-op f '*)
                    ;; Ej: (x*y)^(1/2) * (x*y)^(1/2) = x*y. Los factores
                    ;; nuevos pueden combinarse con otros: se repite.
                    (setf reprocesar t)
                    (dolist (g (rest f))
                      (if (numberp g)
                          (setf coeficiente (* coeficiente g))
                          (push g factores))))
                   (t (push f factores))))
    (when reprocesar
      (return-from multiplicar (multiplicar (cons coeficiente factores))))
    ;; Ángulo doble: 2 sin(u) cos(u) = sin(2u). Solo si el coeficiente es
    ;; par, para no introducir fracciones: sin(x)cos(x) se deja igual.
    (let* ((seno (find-if (lambda (f) (es-op f 'sin)) factores))
           (coseno (and seno (find (list 'cos (second seno)) factores :test #'equal))))
      (when (and coseno (rationalp coeficiente) (integerp (/ coeficiente 2)))
        (return-from multiplicar
          (multiplicar (list* (/ coeficiente 2)
                              (aplicar-funcion 'sin (multiplicar (list 2 (second seno))))
                              (remove coseno (remove seno factores :count 1) :count 1))))))
    (setf factores (sort factores #'string< :key #'clave-orden))
    (cond ((zerop coeficiente) 0)
          ((null factores) coeficiente)
          ((and (= coeficiente 1) (null (rest factores))) (first factores))
          ((= coeficiente 1) (cons '* factores))
          (t (list* '* coeficiente factores)))))

;;; ------------------------------------------------------------------
;;; Potencia
;;; ------------------------------------------------------------------

(defun elevar (base exponente)
  (cond ((and (numberp exponente) (zerop exponente)) 1)        ; a^0 = 1
        ((and (numberp exponente) (= exponente 1)) base)       ; a^1 = a
        ((and (numberp base) (zerop base))                     ; 0^n
         (cond ((not (numberp exponente)) (list '^ base exponente))
               ((minusp exponente) (fallar "División para cero."))
               (t 0)))
        ((and (numberp base) (= base 1)) 1)                    ; 1^n = 1
        ((and (numberp base) (numberp exponente))              ; 2^3 = 8
         (cond ((and (minusp base) (not (integerp exponente)))
                (list '^ base exponente))
               ((or (floatp base) (floatp exponente))
                (expt (flotante base) exponente))
               (t (or (potencia-exacta base exponente)        ; 4^(1/2) = 2
                      (list '^ base exponente)))))             ; 2^(1/2) se queda
        ((and (es-op base '^) (integerp exponente))            ; (x^a)^n = x^(a*n)
         (elevar (second base) (multiplicar (list (third base) exponente))))
        ((and (es-op base '*) (integerp exponente))            ; (2x)^n = 2^n x^n
         (multiplicar (mapcar (lambda (f) (elevar f exponente)) (rest base))))
        (t (list '^ base exponente))))

;;; ------------------------------------------------------------------
;;; Funciones: valores conocidos e inversas
;;; ------------------------------------------------------------------

(defun aplicar-funcion (operador arg)
  (cond ((floatp arg)
         (aplicar operador (list arg)))
        ((and (eq operador 'ln) (realp arg) (<= arg 0))
         (fallar "ln solo está definido para números positivos."))
        (t
         (case operador
           (sin (cond ((valor-notable 'sin arg))
                      ((negativo-canonico-p arg)               ; sin(-u) = -sin(u)
                       (negar (aplicar-funcion 'sin (negar arg))))
                      (t (list 'sin arg))))
           (cos (cond ((valor-notable 'cos arg))
                      ((negativo-canonico-p arg)               ; cos(-u) = cos(u)
                       (aplicar-funcion 'cos (negar arg)))
                      (t (list 'cos arg))))
           ;; tan(u) = sin(u)/cos(u). Así tan se simplifica junto con sin y
           ;; cos; al mostrar el resultado, sin/cos vuelve a verse como tan.
           (tan (let ((seno (aplicar-funcion 'sin arg))
                      (coseno (aplicar-funcion 'cos arg)))
                  (when (eql coseno 0)
                    (fallar "tan(~A) no está definida." (a-infijo (embellecer arg))))
                  (multiplicar (list seno (elevar coseno -1)))))
           (exp (cond ((eql arg 0) 1)
                      ((es-op arg 'ln) (second arg))           ; exp(ln a) = a
                      (t (list 'exp arg))))
           (ln (cond ((eql arg 1) 0)
                     ((eq arg 'e) 1)
                     ((es-op arg 'exp) (second arg))           ; ln(exp a) = a
                     ((and (es-op arg '^) (eq (second arg) 'e)) ; ln(e^a) = a
                      (third arg))
                     (t (list 'ln arg))))
           (otherwise (list operador arg))))))

;;; ------------------------------------------------------------------
;;; Trigonometría: valores notables y paridad
;;; ------------------------------------------------------------------

(defun negativo-canonico-p (expresion)
  "¿EXPRESION es un número negativo o un producto con coeficiente negativo?"
  (or (and (realp expresion) (minusp expresion))
      (and (es-op expresion '*) (realp (second expresion)) (minusp (second expresion)))))

(defun multiplo-de-pi (expresion)
  "Si EXPRESION es k*pi con k racional, devuelve k. Si no, NIL."
  (cond ((eql expresion 0) 0)
        ((eq expresion 'pi) 1)
        ((and (es-op expresion '*)
              (= (length expresion) 3)
              (rationalp (second expresion))
              (eq (third expresion) 'pi))
         (second expresion))
        (t nil)))

(defun seno-de-k-pi (k)
  "Valor exacto de sin(k*pi) para los ángulos notables, o NIL."
  (let ((k (mod k 2)))                  ; el seno tiene periodo 2*pi
    (cond ((> k 1)                      ; sin(pi + a) = -sin(a)
           (let ((v (seno-de-k-pi (- k 1))))
             (and v (negar v))))
          ((> k 1/2)                    ; sin(pi - a) = sin(a)
           (seno-de-k-pi (- 1 k)))
          (t (case k
               (0 0)
               (1/6 1/2)
               (1/4 (multiplicar (list 1/2 (elevar 2 1/2))))   ; sqrt(2)/2
               (1/3 (multiplicar (list 1/2 (elevar 3 1/2))))   ; sqrt(3)/2
               (1/2 1)
               (otherwise nil))))))

(defun valor-notable (funcion arg)
  "sin o cos de un ángulo notable (0, pi/6, pi/4, pi/3, pi/2, ...), o NIL."
  (let ((k (multiplo-de-pi arg)))
    (when k
      (if (eq funcion 'sin)
          (seno-de-k-pi k)
          (seno-de-k-pi (+ k 1/2))))))  ; cos(a) = sin(a + pi/2)

;;; ------------------------------------------------------------------
;;; Trigonometría: identidades en sumas
;;; ------------------------------------------------------------------

(defun cuadrado-trigonometrico (base)
  "Si BASE es R*sin(u)^2 o R*cos(u)^2, devuelve (VALUES funcion u R).
R es el resto del producto (1 si no hay más factores)."
  (let* ((factores (if (es-op base '*) (rest base) (list base)))
         (f (find-if (lambda (f)
                       (and (es-op f '^)
                            (eql (third f) 2)
                            (or (es-op (second f) 'sin) (es-op (second f) 'cos))))
                     factores)))
    (when f
      (values (first (second f))
              (second (second f))
              (multiplicar (remove f factores :count 1))))))

(defun identidades-trigonometricas (terminos constante)
  "Busca en una suma un par de términos al que se le pueda aplicar:
     R sin(u)^2 + R cos(u)^2  =  R
     R cos(u)^2 - R sin(u)^2  =  R cos(2u)
     R - R sin(u)^2           =  R cos(u)^2     (y al revés con cos)
TERMINOS es una lista de (base . coeficiente). Si encuentra uno, devuelve
la nueva lista de sumandos; si no, NIL."
  (flet ((termino (base coeficiente) (multiplicar (list coeficiente base)))
         (resto (&rest quitar)
           (loop for (base . coeficiente) in terminos
                 unless (member base quitar :test #'equal)
                   collect (multiplicar (list coeficiente base)))))
    (dolist (par1 terminos)
      (multiple-value-bind (funcion1 u1 r1) (cuadrado-trigonometrico (car par1))
        (when funcion1
          (let ((a (cdr par1)))
            ;; sin^2 junto a cos^2 con el mismo u y el mismo resto R
            (when (eq funcion1 'sin)
              (dolist (par2 terminos)
                (multiple-value-bind (funcion2 u2 r2) (cuadrado-trigonometrico (car par2))
                  (when (and (eq funcion2 'cos) (equal u1 u2) (equal r1 r2))
                    (let ((b (cdr par2)))
                      (cond
                        ;; a sin^2 + b cos^2 = k + (a-k) sin^2 + (b-k) cos^2
                        ((plusp (* a b))
                         (let ((k (if (< (abs a) (abs b)) a b)))
                           (return-from identidades-trigonometricas
                             (list* (termino r1 k)
                                    (termino (car par1) (- a k))
                                    (termino (car par2) (- b k))
                                    constante
                                    (resto (car par1) (car par2))))))
                        ;; b cos^2 - b sin^2 = b cos(2u)
                        ((= a (- b))
                         (return-from identidades-trigonometricas
                           (list* (termino (multiplicar
                                            (list r1 (aplicar-funcion
                                                      'cos (multiplicar (list 2 u1)))))
                                           b)
                                  constante
                                  (resto (car par1) (car par2)))))))))))
            ;; R - R sin^2 = R cos^2   y   R - R cos^2 = R sin^2
            (let* ((sin-resto (eql r1 1))
                   (par-r (unless sin-resto (assoc r1 terminos :test #'equal)))
                   (c (if sin-resto constante (and par-r (cdr par-r)))))
              (when (and c (/= c 0) (= c (- a)))
                (let ((complemento (elevar (list (if (eq funcion1 'sin) 'cos 'sin) u1) 2)))
                  (return-from identidades-trigonometricas
                    (list* (termino (multiplicar (list r1 complemento)) c)
                           (if sin-resto 0 constante)
                           (if par-r
                               (resto (car par1) (car par-r))
                               (resto (car par1))))))))))))
    nil))

;;; ==================================================================
;;; Fase 2: forma legible
;;; ==================================================================

(defun embellecer (expresion)
  (cond ((atom expresion) expresion)
        ((es-op expresion '+) (embellecer-suma (rest expresion)))
        ((es-op expresion '*) (embellecer-producto (rest expresion)))
        ((es-op expresion '^)
         (let ((base (second expresion))
               (exponente (third expresion)))
           (if (and (realp exponente) (minusp exponente))
               (list '/ 1 (potencia-legible (embellecer base) (- exponente)))
               (potencia-legible (embellecer base) (embellecer exponente)))))
        (t (cons (first expresion) (mapcar #'embellecer (rest expresion))))))

(defun potencia-legible (base exponente)
  (cond ((eql exponente 1) base)
        ((eql exponente 1/2) (list 'sqrt base))
        (t (list '^ base exponente))))

(defun producto-legible (factores)
  (cond ((null factores) 1)
        ((null (rest factores)) (first factores))
        (t (cons '* factores))))

(defun menos-unario-p (expresion)
  (and (es-op expresion '-) (null (cddr expresion))))

(defun embellecer-suma (terminos)
  "(+ a (* -1 b) -3) => (- a b 3)"
  (let ((positivos '()) (negativos '()))
    (dolist (termino terminos)
      (let ((p (embellecer termino)))
        (cond ((and (realp p) (minusp p)) (push (- p) negativos))
              ((menos-unario-p p) (push (second p) negativos))
              (t (push p positivos)))))
    (setf positivos (nreverse positivos)
          negativos (nreverse negativos))
    (cond ((null negativos)
           (producto-o-suma positivos))
          ((null positivos)
           (if (rest negativos)
               (list* '- (list '- (first negativos)) (rest negativos))
               (list '- (first negativos))))
          (t (list* '- (producto-o-suma positivos) negativos)))))

(defun producto-o-suma (terminos)
  (if (rest terminos) (cons '+ terminos) (first terminos)))

(defun potencia-simple (base exponente)
  (if (eql exponente 1) base (list '^ base exponente)))

(defun juntar-tangentes (factores)
  "Cambia sin(u)^p * cos(u)^-q por tan(u)^k en una lista de factores:
sin(x)/cos(x) => tan(x),  sin(x)^2/cos(x)^2 => tan(x)^2."
  (let ((resultado (copy-list factores)))
    (dolist (f factores resultado)
      (multiple-value-bind (seno p) (separar-potencia f)
        (when (and (es-op seno 'sin) (realp p) (plusp p) (member f resultado))
          (let* ((coseno (list 'cos (second seno)))
                 (g (find-if (lambda (h)
                               (multiple-value-bind (b q) (separar-potencia h)
                                 (and (equal b coseno) (realp q) (minusp q))))
                             resultado)))
            (when g
              (let* ((q (nth-value 1 (separar-potencia g)))
                     (k (min p (- q))))
                (setf resultado (remove g (remove f resultado)))
                (unless (= (+ q k) 0) (push (potencia-simple coseno (+ q k)) resultado))
                (unless (= p k) (push (potencia-simple seno (- p k)) resultado))
                (push (potencia-simple (list 'tan (second seno)) k) resultado)))))))))

(defun embellecer-producto (factores)
  "(* -1/2 x (^ y -1)) => (- (/ x (* 2 y)))"
  (let* ((coeficiente (if (numberp (first factores)) (first factores) 1))
         (resto (if (numberp (first factores)) (rest factores) factores))
         (negativo (minusp coeficiente))
         (coeficiente (abs coeficiente))
         (numerador '())
         (denominador '()))
    (dolist (f (juntar-tangentes resto))
      (if (and (es-op f '^) (realp (third f)) (minusp (third f)))
          (push (potencia-legible (embellecer (second f)) (- (third f))) denominador)
          (push (embellecer f) numerador)))
    (setf numerador (nreverse numerador)
          denominador (nreverse denominador))
    ;; Un coeficiente 3/4 reparte el 3 arriba y el 4 abajo.
    (let ((arriba (if (typep coeficiente 'ratio) (numerator coeficiente) coeficiente))
          (abajo (if (typep coeficiente 'ratio) (denominator coeficiente) 1)))
      (unless (= arriba 1) (push arriba numerador))
      (unless (= abajo 1) (push abajo denominador)))
    (let* ((num (producto-legible numerador))
           (resultado (if denominador
                          (list '/ num (producto-legible denominador))
                          num)))
      (if negativo (list '- resultado) resultado))))
