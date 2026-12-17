;;;; explicaciones.lisp
;;;; Un sistema experto debe poder justificar lo que hace:
;;;;   ¿Por qué?  Mientras pregunta: qué regla está probando y para qué.
;;;;   ¿Cómo?     Al terminar: la cadena de reglas y respuestas que llevó
;;;;              a cada diagnóstico.

(in-package :sistema-experto)

(defun legible (simbolo)
  "no-enfria => \"no enfria\""
  (substitute #\Space #\- (string-downcase (symbol-name simbolo))))

(defun texto-condicion (condicion)
  (format nil "~A = ~A" (legible (first condicion)) (legible (second condicion))))

(defun texto-regla (regla)
  "R07: SI problema = no enfria Y sale aire = si ENTONCES refrigeracion = deficiente"
  (format nil "~A: SI ~{~A~^ Y ~} ENTONCES ~A"
          (regla-nombre regla)
          (mapcar #'texto-condicion (regla-si regla))
          (texto-condicion (regla-entonces regla))))

;;; ------------------------------------------------------------------
;;; ¿Por qué?
;;; ------------------------------------------------------------------

(defun por-que (&optional (flujo *standard-output*))
  "Explica por qué se hace la pregunta actual, recorriendo la pila de
reglas desde la que se está probando hasta el objetivo."
  (if (null *pila*)
      (format flujo "~&  Es la primera información que necesito.~%")
      (loop for (regla . resto) on *pila*
            for primera = t then nil
            do (format flujo "~&  ~:[Y eso sirve para la regla~;Estoy probando la regla~]~%    ~A~%"
                       primera (texto-regla regla))
               (unless resto
                 (format flujo "~&  Si se cumple, concluyo: ~A.~%"
                         (texto-condicion (regla-entonces regla)))))))

;;; ------------------------------------------------------------------
;;; ¿Cómo?
;;; ------------------------------------------------------------------

(defun explicar-hecho (atributo flujo nivel)
  (let ((hecho (buscar-hecho atributo))
        (sangria (make-string (* 2 nivel) :initial-element #\Space)))
    (cond ((null hecho)
           (format flujo "~&~A- ~A: no se averiguó~%" sangria (legible atributo)))
          ((eq (hecho-fuente hecho) :usuario)
           (format flujo "~&~A- ~A = ~A  (lo respondió usted)~%"
                   sangria (legible atributo) (legible (hecho-valor hecho))))
          ((regla-p (hecho-fuente hecho))
           (let ((regla (hecho-fuente hecho)))
             (format flujo "~&~A- ~A = ~A  (deducido con la regla ~A)~%"
                     sangria (legible atributo) (legible (hecho-valor hecho))
                     (regla-nombre regla))
             (dolist (condicion (regla-si regla))
               (explicar-hecho (first condicion) flujo (1+ nivel)))))
          (t
           (format flujo "~&~A- ~A: sin información~%" sangria (legible atributo))))))

(defun explicar-diagnostico (encontrado &optional (flujo *standard-output*))
  "Muestra cómo se llegó a ENCONTRADO, un par (nombre . regla) de los
que devuelve DIAGNOSTICAR."
  (let ((regla (cdr encontrado)))
    (format flujo "~&  Regla aplicada:~%    ~A~%  Porque:~%" (texto-regla regla))
    (dolist (condicion (regla-si regla))
      (explicar-hecho (first condicion) flujo 2))))
