(ns tp2.core)

(ns tp2.core
  (:gen-class)
  (:require [clojure.string :as str]))                      ;;Se puede usar luego para parsear las lineas recibidas

(defn tortuga-inicial []
  {:pos [0 0]
   :angulo 0
   :pluma-abajo? true
   :lineas []})

(defn grados-a-radianes [g]
  (* g (/ Math/PI 180)))

(defn adelante [estado n]                                   ;;Le estoy pasando al estado de una tortuga y unidades
  (let [{[x y] :pos
         angulo :angulo
         pluma? :pluma-abajo?
         lineas :lineas} estado
        rad (grados-a-radianes angulo)
        x2 (+ x (* n (Math/sin rad)))
        y2 (+ y (* n (Math/sin rad)))
        nuevas-lineas (if pluma?
                        (conj lineas [[x y] [x2 y2]]))]
    (assoc estado :pos [x2 y2] :lineas nuevas-lineas)
    )
  )

(defn izquierda [estado angulo]
  (update estado :angulo #(mod (+ % grados) 360))
  )

(defn derecha [estado angulo]
  (update estado :angulo #(mod (- % grados) 360))
  )


(defn interpretar-carac [pila angulo c]
  (let [tortuga (peek pila)]
    (case c
      (\F \G) (conj (pop pila) (adelante tortuga 1))
      (\f \g) (let [tortuga-sin-pluma (assoc tortuga :pluma-abajo? false)
                    muevo (adelante tortuga-sin-pluma 1)
                    apoyo (assoc muevo :pluma-abajo? true)
                    ]
                conj (pop pila) (apoyo)
                )
      \+ (conj (pop pila) (derecha tortuga angulo))
      \- (conj (pop pila) (izquierda tortuga angulo))
      \| (conj (pop pila) (derecha tortuga 180))
      \[ (conj pila tortuga)
      \] (pop pila)
      pila
      )
    )
  )
