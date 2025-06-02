(ns tp2.core
  (:gen-class)
  (:require [clojure.string :as str]))                 ;;Se puede usar luego para parsear las lineas recibidas

(defn tortuga-inicial []
  {:pos [0 0]
   :angulo 0
   :pluma-abajo? true
   :lineas []})

(defn grados-a-radianes [g]
  (* g (/ Math/PI 180)))

(defn adelante [estado n]
  (let [{[x y] :pos
         angulo :angulo
         pluma? :pluma-abajo?
         lineas :lineas} estado
        rad (grados-a-radianes angulo)
        x2 (+ x (* n (Math/cos rad)))
        y2 (+ y (* n (Math/sin rad)))
        nuevas-lineas (if pluma?
                        (conj lineas [[x y] [x2 y2]])
                        lineas)]
    (do
      (println "adelante")
      (assoc estado :pos [x2 y2] :lineas nuevas-lineas))))

(defn izquierda [estado grados]
  (update estado :angulo #(mod (+ % grados) 360)))

(defn derecha [estado grados]
  (update estado :angulo #(mod (- % grados) 360)))


(defn interpretar-carac [pila angulo caracter]
  (let [tortuga (peek pila)]
    (case caracter
      ;; Avance con pluma
      (\F \G)
      (conj (pop pila) (adelante tortuga 1))

      ;; Avance sin pluma (f o g)
      (\f \g)
      (do
        (println "adelante minuscula")
        (let [tortuga-sin-pluma (assoc tortuga :pluma-abajo? false)
              muevo (adelante tortuga-sin-pluma 1)
              apoyo (assoc muevo :pluma-abajo? true)]
          (conj (pop pila) apoyo)))

      ;; Girar derecha
      \+ (conj (pop pila) (derecha tortuga angulo))

      ;; Girar izquierda
      \- (conj (pop pila) (izquierda tortuga angulo))

      ;; Rotación 180 grados
      \| (conj (pop pila) (derecha tortuga 180))

      ;; Apilar estado actual
      \[ (do
           (println "apilar")
           (conj pila tortuga))

      ;; Desapilar
      \] (do
           (println "desapilar")
           (pop pila))

      ;; Caracter desconocido
      (do
        (println "caracter desconocido:" caracter)
        pila))))
(defn generar-cadena [iteraciones axioma reglas]
  (let [paso (fn [cadena]
               (apply str (map #(get reglas % (str %)) cadena)))]
    (nth (iterate paso axioma) iteraciones)))

(import 'java.util.Locale)


(defn svg-linea [[x1 y1] [x2 y2]]
  (String/format Locale/US
                 "<line x1=\"%f\" y1=\"%f\" x2=\"%f\" y2=\"%f\" stroke-width=\"1\" stroke=\"black\" />"
                 (into-array Object
                             (mapv double [x1 (- y1) x2 (- y2)])))) ;; Invertimos Y


(defn calcular-bounds [lineas]
  (let [puntos (apply concat lineas)
        xs (map first puntos)
        ys (map second puntos)
        min-x (apply min xs)
        max-x (apply max xs)
        min-y (apply min ys)
        max-y (apply max ys)]
    {:min-x min-x :max-x max-x :min-y min-y :max-y max-y}))


(defn dibujar [lineas]
  (let [{:keys [min-x max-x min-y max-y]} (calcular-bounds lineas)
        margen 10
        ancho (+ 2 margen (- max-x min-x))
        alto (+ 2 margen (- max-y min-y))
        viewbox-x (- min-x margen)
        viewbox-y (- max-y margen) ;; invertido en SVG
        svg-lineas (str/join "\n  " (map #(svg-linea (first %) (second %)) lineas))]
    (str "<svg viewBox=\""
         viewbox-x " " viewbox-y " " ancho " " alto
         "\" xmlns=\"http://www.w3.org/2000/svg\">\n"
         "  " svg-lineas "\n</svg>")))

(defn -main [& args]
  (let [[archivo iteraciones archivo-salida] args
        iteraciones (Integer/parseInt iteraciones)
        contenido (slurp archivo)
        lineas (str/split-lines contenido)
        angulo (Double/parseDouble (first lineas))
        axioma (second lineas)
        ;Descarto las primeras 2 y me quedo con la 3ra donde estan las reglas de transformacion
        reglas-transformacion (drop 2 lineas)
        reglas (into {}
                     (map #(let [[clave transformacion] (str/split % #" " 2)]
                             [(first clave) transformacion])
                          reglas-transformacion))
        cadena-final (generar-cadena iteraciones axioma reglas)

        estado-inicial (tortuga-inicial)
        ;aplico interpretar caracter a cada elemento de cadena final hasta obtener la pila final con la que dibujar
        pila-final (reduce #(interpretar-carac % angulo %2) [estado-inicial] cadena-final)
        lineas-finales (:lineas (last pila-final))
        svg (dibujar lineas-finales)]
    (println "Cadena final:" cadena-final)
    (spit archivo-salida svg)))



