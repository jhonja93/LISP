;;;; iniciar.lisp
;;;; Abre la calculadora en modo interactivo:
;;;;
;;;;   sbcl --script calculadora/iniciar.lisp

(load (merge-pathnames "cargar.lisp" *load-truename*))
(calculadora:iniciar)
