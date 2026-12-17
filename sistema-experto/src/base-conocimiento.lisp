;;;; base-conocimiento.lisp
;;;; Conocimiento del dominio: diagnóstico de fallas comunes en aires
;;;; acondicionados tipo split.
;;;;
;;;; Tiene tres partes:
;;;;   PREGUNTAS     lo que se le puede preguntar al usuario
;;;;   REGLAS        SI condiciones ENTONCES conclusión
;;;;   DIAGNÓSTICOS  explicación y recomendación de cada falla
;;;;
;;;; Las reglas se prueban en el orden en que aparecen, y las condiciones
;;;; de izquierda a derecha. Conviene poner primero la condición que
;;;; descarta más casos (el problema principal), para preguntar lo menos
;;;; posible.

(in-package :sistema-experto)

;;; ==================================================================
;;; Preguntas
;;; ==================================================================

(defpregunta problema
  "¿Cuál es el problema principal del aire acondicionado?"
  no-enciende no-enfria gotea ruido mal-olor)

(defpregunta breaker-salta
  "¿Se dispara el breaker (o se va la luz) al intentar encenderlo?"
  si no)

(defpregunta hay-energia
  "¿Llega electricidad? (el breaker está activado y otro aparato funciona en ese tomacorriente)"
  si no)

(defpregunta control-funciona
  "¿El control remoto funciona? (tiene pilas nuevas y su pantalla se enciende)"
  si no)

(defpregunta sale-aire
  "¿Sale aire por la unidad interior?"
  si no)

(defpregunta modo-frio
  "¿Está en modo frío (COOL, el copo de nieve) con una temperatura menor a la del cuarto?"
  si no)

(defpregunta filtro-sucio
  "¿Los filtros de la unidad interior están sucios o tienen polvo acumulado?"
  si no)

(defpregunta unidad-exterior-funciona
  "¿La unidad exterior está funcionando? (gira su ventilador y se oye el compresor)"
  si no)

(defpregunta unidad-exterior-sucia
  "¿La unidad exterior está sucia u obstruida (hojas, polvo u objetos alrededor)?"
  si no)

(defpregunta hielo
  "¿Hay hielo o escarcha en las tuberías o dentro de la unidad interior?"
  si no)

(defpregunta tipo-ruido
  "¿Qué tipo de ruido hace?"
  golpeteo chirrido zumbido)

(defpregunta tipo-olor
  "¿A qué huele el aire?"
  humedad quemado)

;;; ==================================================================
;;; Reglas
;;; ==================================================================

;;; --- No enciende ---------------------------------------------------

(defregla R01
  :si ((problema no-enciende) (breaker-salta si))
  :entonces (diagnostico cortocircuito))

(defregla R02
  :si ((problema no-enciende) (breaker-salta no) (hay-energia no))
  :entonces (diagnostico sin-energia))

(defregla R03
  :si ((problema no-enciende) (breaker-salta no) (hay-energia si) (control-funciona no))
  :entonces (diagnostico control-remoto))

(defregla R04
  :si ((problema no-enciende) (breaker-salta no) (hay-energia si) (control-funciona si))
  :entonces (diagnostico tarjeta-electronica))

;;; --- No enfría -----------------------------------------------------

(defregla R05
  :si ((problema no-enfria) (sale-aire no))
  :entonces (diagnostico ventilador-interior))

(defregla R06
  :si ((problema no-enfria) (sale-aire si) (modo-frio no))
  :entonces (diagnostico configuracion))

;; Regla intermedia: no concluye un diagnóstico sino un hecho nuevo, que
;; usan las reglas R08 a R11. Así se ve el encadenamiento de reglas.
(defregla R07
  :si ((problema no-enfria) (sale-aire si) (modo-frio si))
  :entonces (refrigeracion deficiente))

(defregla R08
  :si ((refrigeracion deficiente) (filtro-sucio si))
  :entonces (diagnostico filtro-sucio))

(defregla R09
  :si ((refrigeracion deficiente) (unidad-exterior-funciona no))
  :entonces (diagnostico compresor))

(defregla R10
  :si ((refrigeracion deficiente) (unidad-exterior-funciona si) (unidad-exterior-sucia si))
  :entonces (diagnostico condensador-sucio))

(defregla R11
  :si ((refrigeracion deficiente) (filtro-sucio no) (hielo si))
  :entonces (diagnostico falta-refrigerante))

;;; --- Gotea agua ----------------------------------------------------

(defregla R12
  :si ((problema gotea) (hielo no))
  :entonces (diagnostico drenaje-tapado))

(defregla R13
  :si ((problema gotea) (hielo si) (filtro-sucio si))
  :entonces (diagnostico filtro-sucio))

(defregla R14
  :si ((problema gotea) (hielo si) (filtro-sucio no))
  :entonces (diagnostico falta-refrigerante))

;;; --- Ruido ---------------------------------------------------------

(defregla R15
  :si ((problema ruido) (tipo-ruido golpeteo))
  :entonces (diagnostico pieza-suelta))

(defregla R16
  :si ((problema ruido) (tipo-ruido chirrido))
  :entonces (diagnostico rodamientos))

(defregla R17
  :si ((problema ruido) (tipo-ruido zumbido) (unidad-exterior-funciona no))
  :entonces (diagnostico compresor))

(defregla R18
  :si ((problema ruido) (tipo-ruido zumbido) (unidad-exterior-funciona si))
  :entonces (diagnostico vibracion))

;;; --- Mal olor ------------------------------------------------------

(defregla R19
  :si ((problema mal-olor) (tipo-olor humedad))
  :entonces (diagnostico hongos))

(defregla R20
  :si ((problema mal-olor) (tipo-olor quemado))
  :entonces (diagnostico falla-electrica))

;;; ==================================================================
;;; Diagnósticos
;;; ==================================================================

(defdiagnostico cortocircuito
  :titulo "Cortocircuito o compresor en corto"
  :descripcion "El equipo consume demasiada corriente al arrancar y el breaker lo corta para protegerse."
  :recomendacion "No lo vuelvas a encender. Un técnico debe revisar el cableado, el compresor y el capacitor."
  :urgencia :alta
  :requiere-tecnico t)

(defdiagnostico sin-energia
  :titulo "No llega electricidad al equipo"
  :descripcion "El problema está antes del aire acondicionado: en el breaker, el tomacorriente o el cable."
  :recomendacion "Activa el breaker, revisa el tomacorriente y el cable. Si siguen sin dar energía, llama a un electricista."
  :urgencia :media)

(defdiagnostico control-remoto
  :titulo "Control remoto sin pilas o dañado"
  :descripcion "Llega energía al equipo, pero la orden de encendido no llega desde el control."
  :recomendacion "Cambia las pilas. Si sigue igual, enciende con el botón de la unidad interior o reemplaza el control."
  :urgencia :baja)

(defdiagnostico tarjeta-electronica
  :titulo "Falla en la tarjeta electrónica o el receptor"
  :descripcion "Llega energía y el control funciona, pero la unidad no responde: falla la tarjeta que la gobierna o su receptor."
  :recomendacion "Un técnico debe revisar la tarjeta electrónica, su fusible y el receptor infrarrojo."
  :urgencia :media
  :requiere-tecnico t)

(defdiagnostico ventilador-interior
  :titulo "Falla del ventilador de la unidad interior"
  :descripcion "El equipo está encendido pero no mueve aire: el motor del ventilador, su capacitor o la turbina están dañados o trabados."
  :recomendacion "Apágalo para no forzar el motor y llama a un técnico."
  :urgencia :media
  :requiere-tecnico t)

(defdiagnostico configuracion
  :titulo "Configuración incorrecta"
  :descripcion "El equipo funciona, pero no está configurado para enfriar."
  :recomendacion "Pon el modo frío (COOL) y una temperatura 2 o 3 °C menor que la del cuarto."
  :urgencia :baja)

(defdiagnostico filtro-sucio
  :titulo "Filtros sucios"
  :descripcion "El polvo bloquea el paso del aire: el equipo enfría menos y el serpentín se puede congelar y gotear."
  :recomendacion "Lava los filtros con agua y jabón suave, déjalos secar y vuelve a colocarlos. Repítelo cada 2 a 4 semanas de uso."
  :urgencia :baja)

(defdiagnostico compresor
  :titulo "Falla del compresor o de su capacitor"
  :descripcion "La unidad exterior no arranca, así que el refrigerante no circula y el aire no se enfría. Si zumba sin arrancar, lo más común es el capacitor."
  :recomendacion "Apaga el equipo y llama a un técnico para revisar el capacitor, el contactor y el compresor."
  :urgencia :alta
  :requiere-tecnico t)

(defdiagnostico condensador-sucio
  :titulo "Unidad exterior sucia u obstruida"
  :descripcion "La unidad exterior no logra expulsar el calor, y el equipo pierde capacidad de enfriar."
  :recomendacion "Despeja al menos 50 cm alrededor y, con el equipo apagado, lava el serpentín con agua a baja presión."
  :urgencia :baja)

(defdiagnostico falta-refrigerante
  :titulo "Posible falta de gas refrigerante (fuga)"
  :descripcion "Con los filtros limpios, el hielo en las tuberías suele indicar baja presión de refrigerante."
  :recomendacion "Llama a un técnico para encontrar y reparar la fuga antes de recargar el gas. Recargar sin reparar no soluciona el problema."
  :urgencia :media
  :requiere-tecnico t)

(defdiagnostico drenaje-tapado
  :titulo "Drenaje tapado o mal inclinado"
  :descripcion "El agua que se condensa no sale por la manguera y se rebalsa de la bandeja."
  :recomendacion "Revisa que la manguera de drenaje no esté doblada ni tapada y límpiala. La unidad debe estar un poco inclinada hacia el drenaje."
  :urgencia :baja)

(defdiagnostico pieza-suelta
  :titulo "Pieza suelta o turbina rozando"
  :descripcion "Un golpeteo suele venir de una tapa o tornillo flojo, o de la turbina golpeando contra algo."
  :recomendacion "Apaga el equipo y revisa tapas y tornillos. Si el ruido viene de adentro, llama a un técnico."
  :urgencia :media
  :requiere-tecnico t)

(defdiagnostico rodamientos
  :titulo "Rodamientos del motor desgastados"
  :descripcion "Un chirrido metálico suele indicar que los rodamientos de un motor de ventilador están secos o gastados."
  :recomendacion "Llama a un técnico para lubricar o cambiar los rodamientos antes de que se dañe el motor."
  :urgencia :media
  :requiere-tecnico t)

(defdiagnostico vibracion
  :titulo "Vibración de paneles o soportes"
  :descripcion "Un zumbido con el equipo funcionando bien suele ser vibración de las tapas o de los soportes."
  :recomendacion "Ajusta los tornillos de las tapas, revisa que los soportes estén firmes y usa gomas antivibración."
  :urgencia :baja)

(defdiagnostico hongos
  :titulo "Hongos o bacterias en la unidad interior"
  :descripcion "La humedad del evaporador y de la bandeja de drenaje favorece el moho, que produce olor a humedad."
  :recomendacion "Lava los filtros y aplica un limpiador para evaporadores. Si el olor sigue, pide una limpieza profunda."
  :urgencia :baja)

(defdiagnostico falla-electrica
  :titulo "Posible falla eléctrica grave"
  :descripcion "El olor a quemado puede venir de cables, un motor o la tarjeta electrónica sobrecalentados."
  :recomendacion "Apaga el equipo y baja el breaker de inmediato. No lo uses hasta que lo revise un técnico."
  :urgencia :alta
  :requiere-tecnico t)
