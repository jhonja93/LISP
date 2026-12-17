;;;; paquete.lisp
;;;; Definición del paquete de la calculadora simbólica.

(defpackage :calculadora
  (:use :common-lisp)
  (:export
   ;; API principal
   #:parsear          ; texto infijo  -> expresión LISP
   #:a-infijo         ; expresión LISP -> texto infijo
   #:evaluar          ; expresión -> número
   #:simplificar      ; expresión -> expresión simplificada
   #:derivar          ; expresión -> derivada simplificada
   #:iniciar          ; menú interactivo
   ;; Errores
   #:error-calculadora
   #:mensaje-error
   ;; Operadores propios (los demás, + - * / sin cos ..., son los de Common Lisp)
   #:^ #:ln #:e))
