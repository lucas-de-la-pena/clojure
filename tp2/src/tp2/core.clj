(ns tp2.core
  (:gen-class)
  (:require [clojure.string :as str]
            [clojure.java.io :as io]))                 ;;Se puede usar luego para parsear las lineas recibidas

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
        x2 (+ x (* n (Math/cos rad)))
        y2 (+ y (* n (Math/sin rad)))
        nuevas-lineas (if pluma?
                        (conj lineas [[x y] [x2 y2]]))]
    (assoc estado :pos [x2 y2] :lineas nuevas-lineas)
    )
  )

(defn izquierda [estado grados]
  (update estado :angulo #(mod (+ % grados) 360))
  )

(defn derecha [estado grados]
  (update estado :angulo #(mod (- % grados) 360))
  )


(defn interpretar-carac [pila angulo caracter]
  (let [tortuga (peek pila)]
    (case caracter
      (\F \G) (conj (pop pila) (adelante tortuga 1))
      (\f \g) (let [tortuga-sin-pluma (assoc tortuga :pluma-abajo? false)
                    muevo (adelante tortuga-sin-pluma 1)
                    apoyo (assoc muevo :pluma-abajo? true)
                    ]
                (conj (pop pila) (apoyo))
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

(defn generar-cadena [iteraciones axioma reglas]
  (let [paso (fn [cadena]
               (apply str (map #(get reglas % (str %)) cadena)))]
    (nth (iterate paso axioma) iteraciones)))


(defn svg-linea [[x1 y1] [x2 y2]]
  (format "<line x1=\"%f\" y1=\"%f\" x2=\"%f\" y2=\"%f\" stroke-width=\"1\" stroke=\"black\" />"
          x1 (- y1) x2 (- y2))) ; Invertir Y

(defn dibujar [lineas]
  (let [svg-lineas (str/join "\n  " (map #(svg-linea (first %) (second %)) lineas))]
    (str "<svg viewBox=\"-100 -100 500 500\" xmlns=\"http://www.w3.org/2000/svg\">\n"
         "  " svg-lineas "\n"
         "</svg>")))

(defn -main [& args]
  let [[archivo iteraciones archivo-salida] args
       iteraciones (Integer/parseInt iteraciones)
       contenido (slurp archivo)
       lineas (str/split-lines contenido)
       angulo (Double/parseDouble (first lineas))
       axioma (second lineas)
       reglas-transformacion (drop 2 lineas)              ;Descarto las primeras 2 y me quedo con la 3ra donde estan las reglas de transformacion
       reglas (into {}
                    (map #(let [[clave transformacion] (str/split % #" " 2)]
                            [(first clave) transformacion])
                         reglas-transformacion))
       cadena-final (generar-cadena iteraciones axioma reglas )
       estado-inicial (tortuga-inicial)
       ;aplico interpretar caracter a cada elemento de cadena final hasta obtener la pila final con la que dibujar
       pila-final (reduce #(interpretar-carac % angulo %2) [estado-inicial] cadena-final)
       lineas-finales (:lineas (last pila-final))
       svg (dibujar lineas-finales)]
  (spit archivo-salida svg)
  )
