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

(defn adelante [tortuga n]
  (let [{[x y] :pos
         angulo :angulo
         pluma? :pluma-abajo?} tortuga
        rad (grados-a-radianes angulo)
        x2 (+ x (* n (Math/cos rad)))
        y2 (+ y (* n (Math/sin rad)))
        nueva-pos [x2 y2]
        linea (if pluma? [[x y x2 y2]] [])]
    (-> tortuga
        (assoc :pos nueva-pos)
        (assoc :lineas linea))))

(defn izquierda [estado grados]
  (update estado :angulo #(mod (+ % grados) 360)))

(defn derecha [estado grados]
  (update estado :angulo #(mod (- % grados) 360)))


(defn interpretar-carac [estado angulo caracter]
  (let [{:keys [pila lineas]} estado
        tortuga (peek pila)
        pila-base (pop pila)]
    (case caracter
      (\F \G)
      (let [nueva-tortuga (adelante tortuga 1)]
        {:pila (conj pila-base nueva-tortuga)
         :lineas (into lineas (:lineas nueva-tortuga))})

      (\f \g)
      (let [sin-pluma (assoc tortuga :pluma-abajo? false)
            movida (adelante sin-pluma 1)
            nueva-tortuga (assoc movida :pluma-abajo? true)]
        {:pila (conj pila-base nueva-tortuga)
         :lineas lineas})

      \+ {:pila (conj pila-base (derecha tortuga angulo)), :lineas lineas}
      \- {:pila (conj pila-base (izquierda tortuga angulo)), :lineas lineas}
      \| {:pila (conj pila-base (derecha tortuga 180)), :lineas lineas}
      \[ {:pila (conj pila tortuga), :lineas lineas}
      \] {:pila pila-base, :lineas lineas}
      {:pila pila :lineas lineas})))


(defn generar-cadena [iteraciones axioma reglas]
  (let [paso (fn [cadena]
               (apply str (map #(get reglas % (str %)) cadena)))]
    (nth (iterate paso axioma) iteraciones)))

(defn svg-line [[x1 y1 x2 y2]]
  (str "  <line x1=\"" x1 "\" y1=\"" y1 "\" x2=\"" x2 "\" y2=\"" y2
       "\" stroke=\"black\" stroke-width=\"1\" />\n"))

(defn get-bounds [lineas]
  (let [coords (mapcat (fn [[x1 y1 x2 y2]] [x1 x2 y1 y2]) lineas)
        xs (take-nth 2 coords)
        ys (take-nth 2 (rest coords))]
    [(apply min xs) (apply min ys)
     (apply max xs) (apply max ys)]))

(defn render-svg [lineas]
  (let [[min-x min-y max-x max-y] (get-bounds lineas)
        padding 10
        width (+ padding padding (- max-x min-x))
        height (+ padding padding (- max-y min-y))
        view-x (- min-x padding)
        view-y (- min-y padding)]
    (str "<svg viewBox=\"" view-x " " view-y " "
         width " " height "\" xmlns=\"http://www.w3.org/2000/svg\">\n"
         (apply str (map svg-line lineas))
         "</svg>")))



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


        estado-inicial {:pila [(tortuga-inicial)] :lineas []}
        estado-final (reduce #(interpretar-carac % angulo %2)
                             estado-inicial
                             cadena-final)

        lineas-finales (:lineas estado-final)
        svg (render-svg lineas-finales)]

    (println "Cadena final:" cadena-final)
    (spit archivo-salida svg)))



