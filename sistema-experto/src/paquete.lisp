;;;; paquete.lisp
;;;; Definición del paquete del sistema experto.

(defpackage :sistema-experto
  (:use :common-lisp)
  (:export
   ;; Lenguaje para escribir la base de conocimiento
   #:defregla #:defpregunta #:defdiagnostico
   ;; Consultas
   #:diagnosticar #:con-consulta #:valor-de #:*preguntar*
   ;; Explicaciones
   #:explicar-diagnostico #:por-que #:texto-regla
   ;; Herramientas
   #:verificar-base #:iniciar
   ;; Valores especiales
   #:desconocido))
