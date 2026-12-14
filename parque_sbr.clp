;;; ==================================================================
;;;  parque_sbr.clp 
;;;  Asistente de parque de atracciones (SBR en CLIPS)
;;;  Autor: Esteban Munoz Delgado
;;;
;;;  Uso en CLIPS:   (load "parque_sbr.clp")  (reset)  (run)
;;;
;;;  Flujo de fases (hecho de control (fase X)):
;;;     inicio -> sugerir -> mostrar -> elegir -> limpiar -> sugerir ...
;;;                                                      \-> fin (hora >= 23)
;;;
;;;  Fase sugerir, orden por salience:
;;;      0  reglas sugerir-XXX   (requisitos de acceso -> candidatos)
;;;     -3  valorar-candidato    (mejora: distancia + espera -> puntos)
;;;     -5  evitar-fuertes-tras-comer / cierre-22
;;;    -10  fin-sugerir
;;; ==================================================================


;;; ------------------------------------------------------------------
;;; 0. VARIABLES DE INTERES (pesos de la puntuacion; cuanto MENOS, mejor)
;;; ------------------------------------------------------------------
(defglobal
   ?*peso-distancia* = 2     ; 0 misma zona / 1 vecina / 2 lejos
   ?*peso-espera*    = 1     ; B=0 / M=1 / A=2
   ?*penal-repetida* = 10    ; las ya visitadas van siempre al final
   ?*posicion*       = 0)    ; contador para numerar la lista mostrada


;;; ------------------------------------------------------------------
;;; 1. PLANTILLAS
;;; ------------------------------------------------------------------
(deftemplate visitante
   (slot edad       (type SYMBOL) (allowed-symbols N J A))
   (multislot salud (type SYMBOL))                  ; VE MAR VO ... o NINGUNA
   (slot mascota    (type SYMBOL) (allowed-symbols SI NO))
   (slot almuerzo   (type SYMBOL) (allowed-symbols PARQUE FUERA BOCADILLO))
   (slot banador    (type SYMBOL) (allowed-symbols SI NO)))

(deftemplate estado
   (slot zona (type INTEGER))                       ; 1..4 (GPS simulado)
   (slot mes  (type SYMBOL))                        ; ABR..OCT
   (slot hora (type INTEGER))                       ; 11..22
   (multislot visitadas (type SYMBOL))
   (slot ultima (type SYMBOL) (default NINGUNA)))   ; ultima actividad realizada

(deftemplate atraccion                              ; catalogo (datos)
   (slot codigo (type SYMBOL))
   (slot nombre (type STRING))
   (slot zona)                                      ; 1 2 3 4 o LAGO
   (slot espera (type SYMBOL) (allowed-symbols A M B)))

(deftemplate vecinas                                ; mapa de adyacencias
   (slot a (type INTEGER))
   (slot b (type INTEGER)))

(deftemplate candidato                              ; propuesta del ciclo
   (slot codigo    (type SYMBOL))
   (slot repetida  (type SYMBOL) (allowed-symbols SI NO) (default NO))
   (slot distancia (type INTEGER) (default -1))     ; -1 = sin valorar
   (slot puntos    (type INTEGER) (default -1))
   (slot mostrado  (type SYMBOL) (allowed-symbols SI NO) (default NO)))


;;; ------------------------------------------------------------------
;;; 2. HECHOS INICIALES
;;; ------------------------------------------------------------------
(deffacts catalogo
   ;; zona 1 (E/S)
   (atraccion (codigo MRU) (nombre "Montana rusa")           (zona 1) (espera A))
   (atraccion (codigo TRO) (nombre "Los troncos")            (zona 1) (espera M))
   (atraccion (codigo PMA) (nombre "Parque de mascotas")     (zona 1) (espera B))
   (atraccion (codigo SAL) (nombre "Salir a almorzar fuera") (zona 1) (espera B))
   ;; zona 2
   (atraccion (codigo LAN) (nombre "Lanzadera (caida libre)") (zona 2) (espera A))
   (atraccion (codigo TRE) (nombre "Tren de la bruja")       (zona 2) (espera M))
   (atraccion (codigo AVE) (nombre "Aves rapaces")           (zona 2) (espera B))
   ;; zona 3
   (atraccion (codigo CAD) (nombre "Coches locos adultos")   (zona 3) (espera M))
   (atraccion (codigo CNI) (nombre "Coches locos ninos")     (zona 3) (espera B))
   (atraccion (codigo NUB) (nombre "Nube infantil")          (zona 3) (espera B))
   (atraccion (codigo PAC) (nombre "Parque acuatico")        (zona 3) (espera A))
   ;; zona 4
   (atraccion (codigo ALM) (nombre "Almuerzo")               (zona 4) (espera M))
   (atraccion (codigo MER) (nombre "Merienda")               (zona 4) (espera B))
   ;; lago (accesible desde cualquier zona)
   (atraccion (codigo FAR) (nombre "Fuegos artificiales")    (zona LAGO) (espera B)))

;; Parque en anillo: 1-2, 2-3, 3-4, 4-1 (ambos sentidos)
(deffacts mapa
   (vecinas (a 1) (b 2)) (vecinas (a 2) (b 1))
   (vecinas (a 2) (b 3)) (vecinas (a 3) (b 2))
   (vecinas (a 3) (b 4)) (vecinas (a 4) (b 3))
   (vecinas (a 4) (b 1)) (vecinas (a 1) (b 4)))

(deffacts arranque
   (fase inicio))


;;; ------------------------------------------------------------------
;;; 3. FUNCIONES AUXILIARES
;;; ------------------------------------------------------------------
(deffunction leer-opcion (?pregunta $?validos)
   (bind ?r NADA)
   (while (not (member$ ?r ?validos)) do
      (printout t ?pregunta " [" (implode$ ?validos) "]: ")
      (bind ?linea (explode$ (upcase (readline))))
      (if (> (length$ ?linea) 0) then
         (bind ?r (nth$ 1 ?linea))))
   (return ?r))

(deffunction leer-salud ()
   (printout t "Restricciones de salud separadas por espacio (VE MAR VO) o NINGUNA: ")
   (bind ?l (explode$ (upcase (readline))))
   (if (= (length$ ?l) 0) then
      (bind ?l (create$ NINGUNA)))
   (return ?l))

(deffunction ya-visitada (?cod $?visitadas)
   (if (member$ ?cod ?visitadas) then
      (return SI)
   else
      (return NO)))

;; 0 = misma zona o LAGO, 1 = zona vecina, 2 = lejos
(deffunction distancia (?actual ?destino)
   (if (or (eq ?destino LAGO) (eq ?actual ?destino)) then
      (return 0))
   (if (any-factp ((?v vecinas)) (and (eq ?v:a ?actual) (eq ?v:b ?destino))) then
      (return 1))
   (return 2))

(deffunction texto-distancia (?d)
   (if (= ?d 0) then (return "misma zona"))
   (if (= ?d 1) then (return "zona vecina"))
   (return "lejos"))

(deffunction valor-espera (?e)
   (if (eq ?e B) then (return 0))
   (if (eq ?e M) then (return 1))
   (return 2))


;;; ------------------------------------------------------------------
;;; 4. FASE INICIO
;;; ------------------------------------------------------------------
(defrule inicio-datos
   ?f <- (fase inicio)
   =>
   (printout t crlf "===== BIENVENIDO AL PARQUE DE ATRACCIONES =====" crlf)
   (bind ?edad    (leer-opcion "Edad (N=nino, J=joven, A=adulto)" N J A))
   (bind ?salud   (leer-salud))
   (bind ?mascota (leer-opcion "Vienes con mascota/perro?" SI NO))
   (bind ?alm     (leer-opcion "Almuerzo: en el PARQUE, salir FUERA o BOCADILLO de casa" PARQUE FUERA BOCADILLO))
   (bind ?ban     (leer-opcion "Traes traje de bano?" SI NO))
   (printout t crlf "-- Datos que la app obtiene sola (simulados) --" crlf)
   (bind ?mes     (leer-opcion "Mes" ABR MAY JUN JUL AGO SEP OCT))
   (bind ?hora    (leer-opcion "Hora de entrada" 11 12 13 14 15 16 17 18 19 20 21 22))
   (bind ?zona    (leer-opcion "Zona actual (GPS)" 1 2 3 4))
   (assert (visitante (edad ?edad) (salud ?salud) (mascota ?mascota)
                      (almuerzo ?alm) (banador ?ban)))
   (assert (estado (zona ?zona) (mes ?mes) (hora ?hora)))
   (retract ?f)
   (assert (fase sugerir)))


;;; ------------------------------------------------------------------
;;; 5. FASE SUGERIR: REQUISITOS DE ACCESO (una regla por atraccion)
;;; ------------------------------------------------------------------

;; --- ZONA 1 ---
;; MRU: J/A, sin NINGUNA restriccion de salud
(defrule sugerir-MRU
   (fase sugerir)
   (visitante (edad J|A) (salud NINGUNA))
   (estado (visitadas $?v))
   =>
   (assert (candidato (codigo MRU) (repetida (ya-visitada MRU ?v)))))

;; TRO: cualquiera
(defrule sugerir-TRO
   (fase sugerir)
   (visitante)
   (estado (visitadas $?v))
   =>
   (assert (candidato (codigo TRO) (repetida (ya-visitada TRO ?v)))))

;; PMA: solo con mascota
(defrule sugerir-PMA
   (fase sugerir)
   (visitante (mascota SI))
   (estado (visitadas $?v))
   =>
   (assert (candidato (codigo PMA) (repetida (ya-visitada PMA ?v)))))

;; SAL: quiere almorzar fuera, de 13:00 a 15:00
(defrule sugerir-SAL
   (fase sugerir)
   (visitante (almuerzo FUERA))
   (estado (hora 13|14) (visitadas $?v))
   =>
   (assert (candidato (codigo SAL) (repetida (ya-visitada SAL ?v)))))

;; --- ZONA 2 ---
;; LAN: J/A, sin vertigo (VE)
(defrule sugerir-LAN
   (fase sugerir)
   (visitante (edad J|A) (salud $?s&:(not (member$ VE ?s))))
   (estado (visitadas $?v))
   =>
   (assert (candidato (codigo LAN) (repetida (ya-visitada LAN ?v)))))

;; TRE: cualquiera
(defrule sugerir-TRE
   (fase sugerir)
   (visitante)
   (estado (visitadas $?v))
   =>
   (assert (candidato (codigo TRE) (repetida (ya-visitada TRE ?v)))))

;; AVE: solo personas (sin mascota), pases a las 12, 17 y 19
(defrule sugerir-AVE
   (fase sugerir)
   (visitante (mascota NO))
   (estado (hora 12|17|19) (visitadas $?v))
   =>
   (assert (candidato (codigo AVE) (repetida (ya-visitada AVE ?v)))))

;; --- ZONA 3 ---
;; CAD: J/A, sin VO (vomita con facilidad)  [tabla: "V"]
(defrule sugerir-CAD
   (fase sugerir)
   (visitante (edad J|A) (salud $?s&:(not (member$ VO ?s))))
   (estado (visitadas $?v))
   =>
   (assert (candidato (codigo CAD) (repetida (ya-visitada CAD ?v)))))

;; CNI: ninos, sin VO
(defrule sugerir-CNI
   (fase sugerir)
   (visitante (edad N) (salud $?s&:(not (member$ VO ?s))))
   (estado (visitadas $?v))
   =>
   (assert (candidato (codigo CNI) (repetida (ya-visitada CNI ?v)))))

;; NUB: ninos, sin VO
(defrule sugerir-NUB
   (fase sugerir)
   (visitante (edad N) (salud $?s&:(not (member$ VO ?s))))
   (estado (visitadas $?v))
   =>
   (assert (candidato (codigo NUB) (repetida (ya-visitada NUB ?v)))))

;; PAC: solo personas, con traje de bano, solo julio y agosto
(defrule sugerir-PAC
   (fase sugerir)
   (visitante (mascota NO) (banador SI))
   (estado (mes JUL|AGO) (visitadas $?v))
   =>
   (assert (candidato (codigo PAC) (repetida (ya-visitada PAC ?v)))))

;; --- ZONA 4 ---
;; ALM: come en el parque o bocadillo, de 13:00 a 15:00
(defrule sugerir-ALM
   (fase sugerir)
   (visitante (almuerzo PARQUE|BOCADILLO))
   (estado (hora 13|14) (visitadas $?v))
   =>
   (assert (candidato (codigo ALM) (repetida (ya-visitada ALM ?v)))))

;; MER: cualquiera, de 18:00 a 19:00
(defrule sugerir-MER
   (fase sugerir)
   (visitante)
   (estado (hora 18) (visitadas $?v))
   =>
   (assert (candidato (codigo MER) (repetida (ya-visitada MER ?v)))))

;; --- LAGO ---
;; FAR: cualquiera, pase unico a las 22:00
(defrule sugerir-FAR
   (fase sugerir)
   (visitante)
   (estado (hora 22) (visitadas $?v))
   =>
   (assert (candidato (codigo FAR) (repetida (ya-visitada FAR ?v)))))


;;; ------------------------------------------------------------------
;;; 5b. MEJORAS (se aplican sobre los candidatos ya generados)
;;; ------------------------------------------------------------------

;; MEJORA 1+2: puntuar cada candidato por distancia y tiempo de espera
(defrule valorar-candidato
   (declare (salience -3))
   (fase sugerir)
   ?c <- (candidato (codigo ?k) (puntos -1) (repetida ?r))
   (atraccion (codigo ?k) (zona ?za) (espera ?e))
   (estado (zona ?z))
   =>
   (bind ?d (distancia ?z ?za))
   (bind ?p (+ (* ?*peso-distancia* ?d)
               (* ?*peso-espera* (valor-espera ?e))))
   (if (eq ?r SI) then
      (bind ?p (+ ?p ?*penal-repetida*)))
   (modify ?c (distancia ?d) (puntos ?p)))

;; MEJORA 3: no sugerir MRU ni LAN justo despues de comer
(defrule evitar-fuertes-tras-comer
   (declare (salience -5))
   (fase sugerir)
   (estado (ultima ALM|MER|SAL))
   ?c <- (candidato (codigo ?k&MRU|LAN))
   =>
   (printout t "   (acabas de comer: hoy no se sugiere " ?k " a esta hora)" crlf)
   (retract ?c))

;; A las 22:00 solo quedan los fuegos artificiales
(defrule cierre-22
   (declare (salience -5))
   (fase sugerir)
   (estado (hora 22))
   ?c <- (candidato (codigo ?k&~FAR))
   =>
   (retract ?c))

(defrule fin-sugerir
   (declare (salience -10))
   ?f <- (fase sugerir)
   (estado (hora ?h) (zona ?z))
   =>
   (retract ?f)
   (bind ?*posicion* 0)
   (printout t crlf "============================================" crlf)
   (printout t " Son las " ?h ":00 y estas en la zona " ?z crlf)
   (printout t " Atracciones disponibles (mejor opcion primero):" crlf)
   (assert (fase mostrar)))


;;; ------------------------------------------------------------------
;;; 6. FASE MOSTRAR: lista ordenada por puntos (menor = mejor)
;;; ------------------------------------------------------------------
(defrule mostrar-ordenado
   (fase mostrar)
   ?c <- (candidato (codigo ?k) (puntos ?p) (distancia ?d) (repetida ?r) (mostrado NO))
   (not (candidato (mostrado NO) (puntos ?p2&:(< ?p2 ?p))))
   (atraccion (codigo ?k) (nombre ?n) (zona ?z) (espera ?e))
   =>
   (bind ?*posicion* (+ ?*posicion* 1))
   (printout t "   " ?*posicion* ". [" ?k "] " ?n
               "  - zona " ?z " (" (texto-distancia ?d) "), espera " ?e)
   (if (eq ?r SI) then
      (printout t "  -- YA VISITADA"))
   (if (= ?*posicion* 1) then
      (printout t "  <== RECOMENDADA"))
   (printout t crlf)
   (modify ?c (mostrado SI)))

(defrule fin-mostrar
   (declare (salience -10))
   ?f <- (fase mostrar)
   =>
   (retract ?f)
   (assert (fase elegir)))


;;; ------------------------------------------------------------------
;;; 7. FASE ELEGIR
;;; ------------------------------------------------------------------
(defrule elegir-sin-opciones
   ?f <- (fase elegir)
   (not (candidato))
   ?e <- (estado (hora ?h))
   =>
   (printout t "   (nada disponible ahora; descansa un rato)" crlf)
   (modify ?e (hora (+ ?h 1)) (ultima NINGUNA))
   (retract ?f)
   (assert (fase limpiar)))

(defrule elegir-atraccion
   ?f <- (fase elegir)
   (candidato)
   ?e <- (estado (hora ?h) (zona ?z) (visitadas $?v))
   =>
   (bind ?codigos (create$))
   (do-for-all-facts ((?c candidato)) TRUE
      (bind ?codigos (create$ ?codigos ?c:codigo)))
   (bind ?elegido (leer-opcion "Elige el codigo (o SALIR)" ?codigos SALIR))
   (retract ?f)
   (if (eq ?elegido SALIR) then
      (assert (fase fin))
   else
      (bind ?nz ?z)
      (do-for-fact ((?a atraccion)) (eq ?a:codigo ?elegido)
         (if (integerp ?a:zona) then (bind ?nz ?a:zona)))
      (printout t ">> Disfruta de " ?elegido ". Duracion estimada: 1 hora." crlf)
      (if (<> ?nz ?z) then
         (printout t ">> Te desplazas a la zona " ?nz "." crlf))
      (modify ?e (hora (+ ?h 1))
                 (zona ?nz)
                 (visitadas (create$ ?v ?elegido))
                 (ultima ?elegido))
      (assert (fase limpiar))))


;;; ------------------------------------------------------------------
;;; 8. FASE LIMPIAR
;;; ------------------------------------------------------------------
(defrule limpiar-candidato
   (fase limpiar)
   ?c <- (candidato)
   =>
   (retract ?c))

(defrule fin-limpiar
   (declare (salience -10))
   ?f <- (fase limpiar)
   (estado (hora ?h))
   =>
   (retract ?f)
   (if (>= ?h 23) then
      (assert (fase fin))
   else
      (assert (fase sugerir))))


;;; ------------------------------------------------------------------
;;; 9. FASE FIN
;;; ------------------------------------------------------------------
(defrule fin-app
   (fase fin)
   (estado (hora ?h) (visitadas $?v))
   =>
   (printout t crlf "============================================" crlf)
   (if (>= ?h 23) then
      (printout t " El parque cierra. " crlf))
   (printout t " Atracciones visitadas: " (implode$ ?v) crlf)
   (printout t " Gracias por tu visita. Hasta pronto!" crlf)
   (halt))
