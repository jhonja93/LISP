;;;; iniciar.lisp
;;;; Abre el sistema experto en modo interactivo:
;;;;
;;;;   sbcl --script sistema-experto/iniciar.lisp

(load (merge-pathnames "cargar.lisp" *load-truename*))
(sistema-experto:iniciar)
