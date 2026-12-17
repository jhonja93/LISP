;;;; pruebas.lisp
;;;; Pruebas automáticas del sistema experto.
;;;;
;;;;   sbcl --script sistema-experto/pruebas/pruebas.lisp
;;;;
;;;; Las respuestas del usuario se simulan: *PREGUNTAR* se reemplaza por
;;;; una función que contesta desde una lista y anota qué se preguntó.

(load (merge-pathnames "../cargar.lisp" *load-truename*))

(in-package :sistema-experto)

;;; ------------------------------------------------------------------
;;; Mini marco de pruebas
;;; ------------------------------------------------------------------

(defvar *aprobadas* 0)
(defvar *fallidas* '())

(defun comprobar (descripcion obtenido esperado)
  (if (equal obtenido esperado)
      (incf *aprobadas*)
      (push (format nil "~A~%      esperado: ~S~%      obtenido: ~S"
                    descripcion esperado obtenido)
            *fallidas*)))

(defmacro probar (descripcion forma esperado)
  `(comprobar ,descripcion
              (handler-case ,forma
                (error (c) (list :error (princ-to-string c))))
              ,esperado))

(defvar *preguntadas* '()
  "Atributos que se preguntaron en la última consulta, en orden.")

(defun consultar (respuestas)
  "Hace una consulta contestando desde RESPUESTAS, una lista de
(atributo . valor). Lo que no esté en la lista se contesta DESCONOCIDO.
Devuelve los nombres de los diagnósticos encontrados."
  (setf *preguntadas* '())
  (con-consulta (:preguntar (lambda (pregunta)
                              (let ((atributo (pregunta-atributo pregunta)))
                                (setf *preguntadas* (append *preguntadas* (list atributo)))
                                (or (cdr (assoc atributo respuestas)) 'desconocido))))
    (mapcar #'car (diagnosticar))))

(defun explicacion (respuestas)
  "Texto de la explicación de todos los diagnósticos de una consulta."
  (con-consulta (:preguntar (lambda (pregunta)
                              (or (cdr (assoc (pregunta-atributo pregunta) respuestas))
                                  'desconocido)))
    (with-output-to-string (flujo)
      (dolist (e (diagnosticar))
        (explicar-diagnostico e flujo)))))

(defun contiene-p (texto &rest partes)
  (every (lambda (parte) (search parte texto)) partes))

(defmacro con-base (&body cuerpo)
  "Ejecuta CUERPO con una base de conocimiento vacía y aparte."
  `(let ((*reglas* '()) (*preguntas* '()) (*diagnosticos* '()))
     ,@cuerpo))

;;; ------------------------------------------------------------------
;;; Base de conocimiento
;;; ------------------------------------------------------------------

(probar "la base es consistente" (verificar-base) '())
(probar "cantidad de reglas"       (length *reglas*) 20)
(probar "cantidad de diagnósticos" (length *diagnosticos*) 16)

(probar "verificar detecta errores"
        (con-base
          (eval '(defpregunta color "¿Color?" rojo azul))
          (eval '(defpregunta sin-uso "¿Nunca se usa?" si no))
          (eval '(defregla X1 :si ((color verde)) :entonces (diagnostico inventado)))
          (eval '(defregla X2 :si ((misterio si)) :entonces (diagnostico otro)))
          (eval '(defdiagnostico huerfano :titulo "Nadie lo concluye"))
          (length (verificar-base)))
        6)

;;; ------------------------------------------------------------------
;;; Motor de inferencia (con una base pequeña de prueba)
;;; ------------------------------------------------------------------

(defun base-de-animales ()
  (eval '(defpregunta pelo "¿Tiene pelo?" si no))
  (eval '(defpregunta plumas "¿Tiene plumas?" si no))
  (eval '(defpregunta ruge "¿Ruge?" si no))
  (eval '(defpregunta vuela "¿Vuela?" si no))
  (eval '(defregla A1 :si ((pelo si)) :entonces (clase mamifero)))
  (eval '(defregla A2 :si ((plumas si)) :entonces (clase ave)))
  (eval '(defregla A3 :si ((clase mamifero) (ruge si)) :entonces (diagnostico leon)))
  (eval '(defregla A4 :si ((clase ave) (vuela no)) :entonces (diagnostico pinguino)))
  (eval '(defregla A5 :si ((clase ave) (vuela si)) :entonces (diagnostico aguila))))

(probar "encadena dos reglas"
        (con-base (base-de-animales)
          (consultar '((pelo . si) (ruge . si))))
        '(leon))

(probar "no repite preguntas"
        (con-base (base-de-animales)
          (consultar '((pelo . no) (plumas . si) (vuela . si)))
          *preguntadas*)
        '(pelo plumas vuela))

(probar "recuerda hechos deducidos"
        (con-base (base-de-animales)
          (con-consulta (:preguntar (lambda (p)
                                      (cdr (assoc (pregunta-atributo p)
                                                  '((pelo . si) (ruge . no))))))
            (list (valor-de 'clase) (diagnosticar) (valor-de 'clase))))
        '(mamifero nil mamifero))

(probar "'no sé' no concluye nada"
        (con-base (base-de-animales)
          (consultar '()))
        '())

(probar "tolera reglas en ciclo"
        (con-base
          (eval '(defregla C1 :si ((a si)) :entonces (b si)))
          (eval '(defregla C2 :si ((b si)) :entonces (a si)))
          (eval '(defregla C3 :si ((a si)) :entonces (diagnostico nunca)))
          (consultar '()))
        '())

(probar "volver a definir reemplaza"
        (con-base
          (eval '(defregla R :si ((a si)) :entonces (diagnostico uno)))
          (eval '(defregla R :si ((a no)) :entonces (diagnostico dos)))
          (list (length *reglas*) (regla-si (first *reglas*))))
        '(1 ((a no))))

(probar "regla mal escrita"
        (handler-case (progn (macroexpand '(defregla Z :si (a si) :entonces (b si))) :sin-error)
          (error () :error))
        :error)

;;; ------------------------------------------------------------------
;;; Diagnósticos de aires acondicionados
;;; ------------------------------------------------------------------

;; No enciende
(probar "cortocircuito"
        (consultar '((problema . no-enciende) (breaker-salta . si)))
        '(cortocircuito))
(probar "cortocircuito: dos preguntas" *preguntadas* '(problema breaker-salta))
(probar "sin energía"
        (consultar '((problema . no-enciende) (breaker-salta . no) (hay-energia . no)))
        '(sin-energia))
(probar "control remoto"
        (consultar '((problema . no-enciende) (breaker-salta . no) (hay-energia . si)
                     (control-funciona . no)))
        '(control-remoto))
(probar "tarjeta electrónica"
        (consultar '((problema . no-enciende) (breaker-salta . no) (hay-energia . si)
                     (control-funciona . si)))
        '(tarjeta-electronica))

;; No enfría
(probar "ventilador interior"
        (consultar '((problema . no-enfria) (sale-aire . no)))
        '(ventilador-interior))
(probar "configuración"
        (consultar '((problema . no-enfria) (sale-aire . si) (modo-frio . no)))
        '(configuracion))
(probar "configuración: no pregunta de más" *preguntadas* '(problema sale-aire modo-frio))
(probar "filtro sucio y compresor a la vez"
        (consultar '((problema . no-enfria) (sale-aire . si) (modo-frio . si)
                     (filtro-sucio . si) (unidad-exterior-funciona . no)))
        '(filtro-sucio compresor))
(probar "no pregunta por el hielo si no hace falta"
        *preguntadas*
        '(problema sale-aire modo-frio filtro-sucio unidad-exterior-funciona))
(probar "condensador sucio"
        (consultar '((problema . no-enfria) (sale-aire . si) (modo-frio . si)
                     (filtro-sucio . no) (unidad-exterior-funciona . si)
                     (unidad-exterior-sucia . si) (hielo . no)))
        '(condensador-sucio))
(probar "falta de refrigerante"
        (consultar '((problema . no-enfria) (sale-aire . si) (modo-frio . si)
                     (filtro-sucio . no) (unidad-exterior-funciona . si)
                     (unidad-exterior-sucia . no) (hielo . si)))
        '(falta-refrigerante))

;; Gotea
(probar "drenaje tapado"
        (consultar '((problema . gotea) (hielo . no)))
        '(drenaje-tapado))
(probar "gotea por filtro sucio"
        (consultar '((problema . gotea) (hielo . si) (filtro-sucio . si)))
        '(filtro-sucio))
(probar "gotea por refrigerante"
        (consultar '((problema . gotea) (hielo . si) (filtro-sucio . no)))
        '(falta-refrigerante))

;; Ruido y olor
(probar "golpeteo"  (consultar '((problema . ruido) (tipo-ruido . golpeteo))) '(pieza-suelta))
(probar "chirrido"  (consultar '((problema . ruido) (tipo-ruido . chirrido))) '(rodamientos))
(probar "zumbido sin arrancar"
        (consultar '((problema . ruido) (tipo-ruido . zumbido) (unidad-exterior-funciona . no)))
        '(compresor))
(probar "zumbido funcionando"
        (consultar '((problema . ruido) (tipo-ruido . zumbido) (unidad-exterior-funciona . si)))
        '(vibracion))
(probar "olor a humedad" (consultar '((problema . mal-olor) (tipo-olor . humedad))) '(hongos))
(probar "olor a quemado" (consultar '((problema . mal-olor) (tipo-olor . quemado))) '(falla-electrica))

;; Sin información
(probar "si no sabe el problema" (consultar '()) '())
(probar "solo pregunta el problema" *preguntadas* '(problema))
(probar "no sabe un dato clave"
        (consultar '((problema . no-enfria) (sale-aire . si)))
        '())

;;; ------------------------------------------------------------------
;;; Explicaciones
;;; ------------------------------------------------------------------

(probar "texto de una regla"
        (texto-regla (find 'R07 *reglas* :key #'regla-nombre))
        "R07: SI problema = no enfria Y sale aire = si Y modo frio = si ENTONCES refrigeracion = deficiente")

(probar "explica la cadena de reglas"
        (contiene-p (explicacion '((problema . no-enfria) (sale-aire . si) (modo-frio . si)
                                   (filtro-sucio . si) (unidad-exterior-funciona . si)
                                   (unidad-exterior-sucia . no) (hielo . no)))
                    "R08:"
                    "refrigeracion = deficiente  (deducido con la regla R07)"
                    "problema = no enfria  (lo respondió usted)"
                    "filtro sucio = si  (lo respondió usted)")
        t)

(probar "¿por qué? muestra la regla en curso"
        (let ((texto nil))
          (con-consulta (:preguntar (lambda (p)
                                      (when (eq (pregunta-atributo p) 'filtro-sucio)
                                        (setf texto (with-output-to-string (s) (por-que s))))
                                      (cdr (assoc (pregunta-atributo p)
                                                  '((problema . no-enfria) (sale-aire . si)
                                                    (modo-frio . si) (filtro-sucio . si))))))
            (diagnosticar))
          (contiene-p texto "Estoy probando la regla" "R08:"
                      "diagnostico = filtro sucio"))
        t)

(probar "¿por qué? con reglas anidadas"
        ;; Para probar A3 hace falta la clase, que se deduce con A1, que
        ;; pregunta por el pelo: la pila tiene A1 encima de A3.
        (con-base (base-de-animales)
          (let ((texto nil))
            (con-consulta (:preguntar (lambda (p)
                                        (when (eq (pregunta-atributo p) 'pelo)
                                          (setf texto (with-output-to-string (s) (por-que s))))
                                        'si))
              (diagnosticar))
            (contiene-p texto
                        "Estoy probando la regla" "A1: SI pelo = si ENTONCES clase = mamifero"
                        "Y eso sirve para la regla" "A3:"
                        "Si se cumple, concluyo: diagnostico = leon")))
        t)

(probar "¿por qué? al inicio"
        (with-output-to-string (s) (con-consulta () (por-que s)))
        (format nil "  Es la primera información que necesito.~%"))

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
