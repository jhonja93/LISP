;;;; cargar.lisp
;;;; Carga todos los módulos de la calculadora, en orden.
;;;;
;;;; Desde el REPL de LISP:   (load "calculadora/cargar.lisp")

(let ((carpeta (directory-namestring (or *load-truename* *default-pathname-defaults*))))
  (with-compilation-unit ()
    (dolist (modulo '("paquete" "nucleo" "evaluador" "simplificador"
                      "derivador" "infijo" "repl"))
      (load (merge-pathnames (format nil "src/~A.lisp" modulo) carpeta)
            :external-format :utf-8))))
