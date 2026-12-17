;;;; motor.lisp
;;;; Motor de inferencia con encadenamiento hacia atrás.
;;;;
;;;; El motor no sabe nada de aires acondicionados: solo sabe leer reglas
;;;; del tipo  SI condiciones ENTONCES conclusión  y hacer preguntas.
;;;; El conocimiento del dominio está en base-conocimiento.lisp, así que se
;;;; puede cambiar de tema escribiendo otra base.
;;;;
;;;; Encadenamiento hacia atrás: para saber el valor de un atributo
;;;;   1. si ya se conoce (memoria de trabajo), se usa;
;;;;   2. si hay reglas que lo concluyen, se prueban una por una; probar una
;;;;      regla significa averiguar, de la misma forma, sus condiciones;
;;;;   3. si ninguna regla sirve y hay una pregunta para él, se pregunta.

(in-package :sistema-experto)

;;; ==================================================================
;;; Base de conocimiento
;;; ==================================================================

(defstruct regla
  nombre       ; símbolo: R01, R02...
  si           ; lista de condiciones: ((atributo valor) ...)
  entonces)    ; conclusión: (atributo valor)

(defstruct pregunta
  atributo     ; símbolo que se pregunta
  texto        ; texto que ve el usuario
  valores)     ; respuestas posibles

(defstruct diagnostico
  nombre titulo descripcion recomendacion
  (urgencia :media)          ; :alta, :media o :baja
  (requiere-tecnico nil))

(defvar *reglas* '()        "Reglas en el orden en que se definieron.")
(defvar *preguntas* '()     "Preguntas que se le pueden hacer al usuario.")
(defvar *diagnosticos* '()  "Descripción de cada diagnóstico posible.")

(defparameter *objetivo* 'diagnostico
  "Atributo que el sistema intenta averiguar en una consulta.")

(defun registrar (elemento lista clave)
  "Agrega ELEMENTO al final de LISTA, reemplazando el que tenga la misma
CLAVE. Así se puede volver a cargar la base sin duplicar nada."
  (let ((nombre (funcall clave elemento)))
    (if (find nombre lista :key clave)
        (substitute-if elemento (lambda (e) (eq (funcall clave e) nombre)) lista)
        (append lista (list elemento)))))

(defun condicion-valida-p (condicion)
  (and (consp condicion) (= (length condicion) 2) (symbolp (first condicion))))

(defmacro defregla (nombre &key si entonces)
  "Define una regla:
  (defregla R07
    :si ((problema no-enfria) (sale-aire si))
    :entonces (refrigeracion deficiente))"
  (unless (and si (every #'condicion-valida-p si))
    (error "La regla ~A necesita condiciones de la forma (atributo valor)." nombre))
  (unless (condicion-valida-p entonces)
    (error "La conclusión de la regla ~A debe ser (atributo valor)." nombre))
  `(progn
     (setf *reglas* (registrar (make-regla :nombre ',nombre :si ',si :entonces ',entonces)
                               *reglas* #'regla-nombre))
     ',nombre))

(defmacro defpregunta (atributo texto &rest valores)
  "Define cómo preguntarle al usuario por ATRIBUTO:
  (defpregunta hielo \"¿Hay hielo en las tuberías?\" si no)"
  `(progn
     (setf *preguntas* (registrar (make-pregunta :atributo ',atributo :texto ,texto
                                                 :valores ',valores)
                                  *preguntas* #'pregunta-atributo))
     ',atributo))

(defmacro defdiagnostico (nombre &key titulo descripcion recomendacion
                                      (urgencia :media) requiere-tecnico)
  `(progn
     (setf *diagnosticos*
           (registrar (make-diagnostico :nombre ',nombre :titulo ,titulo
                                        :descripcion ,descripcion
                                        :recomendacion ,recomendacion
                                        :urgencia ,urgencia
                                        :requiere-tecnico ,requiere-tecnico)
                      *diagnosticos* #'diagnostico-nombre))
     ',nombre))

(defun buscar-pregunta (atributo)
  (find atributo *preguntas* :key #'pregunta-atributo))

(defun buscar-diagnostico (nombre)
  (find nombre *diagnosticos* :key #'diagnostico-nombre))

(defun reglas-que-concluyen (atributo)
  (remove-if-not (lambda (r) (eq (first (regla-entonces r)) atributo)) *reglas*))

;;; ==================================================================
;;; Memoria de trabajo: lo que se sabe en la consulta actual
;;; ==================================================================

(defstruct hecho
  atributo
  valor
  fuente)      ; :usuario, una REGLA, o :sin-informacion

(defvar *hechos* '()
  "Hechos conocidos en la consulta actual.")

(defvar *pila* '()
  "Reglas que se están probando, la más reciente primero. Sirve para
contestar \"¿por qué me lo pregunta?\".")

(defvar *en-curso* '()
  "Atributos que se están averiguando; evita ciclos entre reglas.")

(defvar *preguntar* 'preguntar-por-consola
  "Función que recibe una PREGUNTA y devuelve la respuesta del usuario,
o DESCONOCIDO. Las pruebas la cambian para dar respuestas automáticas.")

(defmacro con-consulta ((&key (preguntar '*preguntar*)) &body cuerpo)
  "Ejecuta CUERPO en una consulta nueva, con la memoria de trabajo vacía."
  `(let ((*hechos* '())
         (*pila* '())
         (*en-curso* '())
         (*preguntar* ,preguntar))
     ,@cuerpo))

(defun buscar-hecho (atributo)
  (find atributo *hechos* :key #'hecho-atributo))

(defun agregar-hecho (atributo valor fuente)
  (push (make-hecho :atributo atributo :valor valor :fuente fuente) *hechos*)
  valor)

;;; ==================================================================
;;; Inferencia
;;; ==================================================================

(defun valor-de (atributo)
  "Valor de ATRIBUTO en la consulta actual. Lo deduce o lo pregunta si
todavía no se conoce, y lo recuerda para no preguntar dos veces."
  (let ((hecho (buscar-hecho atributo)))
    (cond (hecho (hecho-valor hecho))
          ((member atributo *en-curso*) 'desconocido)   ; ciclo entre reglas
          (t (let ((*en-curso* (cons atributo *en-curso*)))
               (averiguar atributo))))))

(defun averiguar (atributo)
  ;; 1. ¿Alguna regla lo concluye?
  (dolist (regla (reglas-que-concluyen atributo))
    (when (probar-regla regla)
      (return-from averiguar
        (agregar-hecho atributo (second (regla-entonces regla)) regla))))
  ;; 2. Si no, se pregunta (si se puede).
  (let ((pregunta (buscar-pregunta atributo)))
    (if pregunta
        (agregar-hecho atributo (funcall *preguntar* pregunta) :usuario)
        (agregar-hecho atributo 'desconocido :sin-informacion))))

(defun cumple-p (condicion)
  (destructuring-bind (atributo valor) condicion
    (eql (valor-de atributo) valor)))

(defun probar-regla (regla)
  "¿Se cumplen todas las condiciones de REGLA? Se revisan en orden y se
para en la primera que falla, así no se hacen preguntas innecesarias."
  (let ((*pila* (cons regla *pila*)))
    (every #'cumple-p (regla-si regla))))

(defun diagnosticar ()
  "Prueba todas las reglas que concluyen el objetivo y devuelve la lista
de diagnósticos encontrados, cada uno como (nombre . regla)."
  (let ((encontrados '()))
    (dolist (regla (reglas-que-concluyen *objetivo*))
      (let ((nombre (second (regla-entonces regla))))
        (when (and (not (assoc nombre encontrados))
                   (probar-regla regla))
          (push (cons nombre regla) encontrados)
          (agregar-hecho *objetivo* nombre regla))))
    (nreverse encontrados)))

;;; ==================================================================
;;; Verificación de la base de conocimiento
;;; ==================================================================

(defun verificar-base ()
  "Busca errores en la base de conocimiento. Devuelve una lista de
mensajes; si está vacía, la base es consistente."
  (let ((problemas '()))
    (flet ((problema (control &rest args)
             (push (apply #'format nil control args) problemas)))
      (dolist (regla *reglas*)
        (dolist (condicion (regla-si regla))
          (destructuring-bind (atributo valor) condicion
            (let ((pregunta (buscar-pregunta atributo)))
              (cond ((and (null pregunta) (null (reglas-que-concluyen atributo)))
                     (problema "~A: nadie pregunta ni deduce el atributo ~(~A~)."
                               (regla-nombre regla) atributo))
                    ((and pregunta (not (member valor (pregunta-valores pregunta))))
                     (problema "~A: ~(~A~) no es una respuesta posible para ~(~A~)."
                               (regla-nombre regla) valor atributo))))))
        (destructuring-bind (atributo valor) (regla-entonces regla)
          (when (and (eq atributo *objetivo*) (null (buscar-diagnostico valor)))
            (problema "~A: el diagnóstico ~(~A~) no está descrito." (regla-nombre regla) valor))))
      (dolist (d *diagnosticos*)
        (unless (find-if (lambda (r) (equal (regla-entonces r)
                                            (list *objetivo* (diagnostico-nombre d))))
                         *reglas*)
          (problema "Ninguna regla concluye el diagnóstico ~(~A~)." (diagnostico-nombre d))))
      (dolist (p *preguntas*)
        (unless (find-if (lambda (r) (assoc (pregunta-atributo p) (regla-si r))) *reglas*)
          (problema "La pregunta sobre ~(~A~) no se usa en ninguna regla."
                    (pregunta-atributo p)))))
    (nreverse problemas)))
