;;;; cargar.lisp
;;;; Carga todos los módulos del sistema experto, en orden.
;;;;
;;;; Desde el REPL de LISP:   (load "sistema-experto/cargar.lisp")

(let ((carpeta (directory-namestring (or *load-truename* *default-pathname-defaults*))))
  (with-compilation-unit ()
    (dolist (modulo '("paquete" "motor" "explicaciones" "base-conocimiento" "interfaz"))
      (load (merge-pathnames (format nil "src/~A.lisp" modulo) carpeta)
            :external-format :utf-8))))
