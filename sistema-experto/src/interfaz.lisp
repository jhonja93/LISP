;;;; interfaz.lisp
;;;; Menú interactivo del sistema experto.

(in-package :sistema-experto)

;;; ------------------------------------------------------------------
;;; Entrada
;;; ------------------------------------------------------------------

(define-condition fin-de-entrada (error) ()
  (:documentation "El usuario cerró la entrada (Ctrl+Z / Ctrl+D)."))

(defun leer-linea (mensaje)
  (format t "~A" mensaje)
  (finish-output)
  (let ((linea (read-line *standard-input* nil nil)))
    (unless linea
      (error 'fin-de-entrada))
    (string-trim '(#\Space #\Tab #\Return) linea)))

(defun preguntar-por-consola (pregunta)
  "Hace PREGUNTA y espera una respuesta válida. Con ? explica por qué
pregunta; con 0 el usuario indica que no sabe."
  (let ((valores (pregunta-valores pregunta)))
    (loop
      (format t "~&~%~A~%" (pregunta-texto pregunta))
      (loop for valor in valores
            for i from 1
            do (format t "  ~D. ~A~%" i (legible valor)))
      (format t "  0. No lo sé~%  ?. ¿Por qué me lo pregunta?~%")
      (let* ((respuesta (leer-linea "Respuesta: "))
             (numero (ignore-errors (parse-integer respuesta))))
        (cond ((string= respuesta "?")
               (por-que))
              ((eql numero 0)
               (return 'desconocido))
              ((and numero (<= 1 numero (length valores)))
               (return (nth (1- numero) valores)))
              ;; También se acepta escribir la respuesta: "si", "no enfria"...
              ((find respuesta valores :key #'legible :test #'string-equal)
               (return (find respuesta valores :key #'legible :test #'string-equal)))
              (t
               (format t "~&Respuesta no válida.~%")))))))

;;; ------------------------------------------------------------------
;;; Resultados
;;; ------------------------------------------------------------------

(defun rango-urgencia (diagnostico)
  (case (diagnostico-urgencia diagnostico) (:alta 0) (:media 1) (t 2)))

(defun mostrar-diagnostico (diagnostico)
  (format t "~&~%  * ~A~%" (diagnostico-titulo diagnostico))
  (format t "    Urgencia: ~A   |   Requiere técnico: ~:[no~;sí~]~%"
          (string-downcase (symbol-name (diagnostico-urgencia diagnostico)))
          (diagnostico-requiere-tecnico diagnostico))
  (format t "    ~A~%" (diagnostico-descripcion diagnostico))
  (format t "    Qué hacer: ~A~%" (diagnostico-recomendacion diagnostico)))

(defun opcion-consulta ()
  (format t "~&~%--- Diagnóstico ---~%")
  (format t "Responde con el número de la opción. Escribe ? para saber por qué pregunto.~%")
  (con-consulta (:preguntar 'preguntar-por-consola)
    (let* ((encontrados (diagnosticar))
           ;; Primero los más urgentes; en empate, el orden de las reglas.
           (ordenados (stable-sort (copy-list encontrados) #'<
                                   :key (lambda (e) (rango-urgencia (buscar-diagnostico (car e)))))))
      (cond
        ((null ordenados)
         (format t "~&~%No pude identificar la falla con esta información.~%")
         (format t "Te recomiendo que un técnico revise el equipo.~%"))
        (t
         (format t "~&~%=== Resultado: ~D posible~:P falla~:P ===~%"
                 (length ordenados))
         (dolist (e ordenados)
           (mostrar-diagnostico (buscar-diagnostico (car e))))
         (let ((respuesta (leer-linea "¿Quieres ver cómo llegué a esta conclusión? (s/n): ")))
           (when (string-equal respuesta "s")
             (dolist (e ordenados)
               (format t "~&~%~A~%" (diagnostico-titulo (buscar-diagnostico (car e))))
               (explicar-diagnostico e)))))))))

(defun opcion-reglas ()
  (format t "~&~%--- Base de conocimiento: ~D reglas ---~%" (length *reglas*))
  (dolist (regla *reglas*)
    (format t "~&  ~A~%" (texto-regla regla))))

(defun opcion-diagnosticos ()
  (format t "~&~%--- Fallas que conozco: ~D ---~%" (length *diagnosticos*))
  (dolist (d (stable-sort (copy-list *diagnosticos*) #'< :key #'rango-urgencia))
    (format t "~&  [~5A] ~A~%"
            (string-downcase (symbol-name (diagnostico-urgencia d)))
            (diagnostico-titulo d))))

(defun opcion-ayuda ()
  (format t "~&~%--- Ayuda ---~%")
  (format t "~
  Este sistema experto diagnostica fallas comunes de aires acondicionados
  tipo split. Te hace preguntas y, con sus reglas, deduce las causas más
  probables.

  - Solo pregunta lo necesario: si una respuesta descarta una regla, no
    sigue preguntando por ella.
  - Mientras pregunta, escribe ? para ver qué regla está probando.
  - Al final puede mostrar la cadena de reglas y respuestas que usó.

  Es una herramienta educativa: ante cualquier riesgo eléctrico, apaga el
  equipo y llama a un técnico.
"))

;;; ------------------------------------------------------------------
;;; Bucle principal
;;; ------------------------------------------------------------------

(defparameter *menu*
  '(("1" "Diagnosticar una falla" opcion-consulta)
    ("2" "Ver las reglas" opcion-reglas)
    ("3" "Ver las fallas que conozco" opcion-diagnosticos)
    ("4" "Ayuda" opcion-ayuda)
    ("0" "Salir" nil)))

(defun iniciar ()
  "Inicia el menú interactivo."
  (format t "~&Sistema experto: diagnóstico de aires acondicionados~%")
  (handler-case
      (loop
        (format t "~&~%==========  MENÚ  ==========~%")
        (loop for (tecla texto) in *menu*
              do (format t "  ~A. ~A~%" tecla texto))
        (let* ((tecla (leer-linea "Opción: "))
               (opcion (assoc tecla *menu* :test #'string=)))
          (cond ((string= tecla "0")
                 (return))
                ((null opcion)
                 (format t "~&Opción no válida.~%"))
                (t
                 (funcall (third opcion))))))
    (fin-de-entrada () nil))
  (format t "~&¡Hasta luego!~%"))
