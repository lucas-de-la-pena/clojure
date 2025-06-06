(ns tp2.core
    (:gen-class)
    (:require [clojure.string :as str]
              [clojure.java.io :as io]))                 ;;Se puede usar luego para parsear las lineas recibidas


(def longitud 10)

(defn tortuga-inicial []
      {:pos [0 0]
       :angulo 90
       :pluma-abajo? true
       :lineas []})

(defn grados-a-rad [grados]
      (/ (* grados Math/PI) 180))

(defn mover [tortuga]
      (let [{[x y] :pos
             angulo :angulo} tortuga
            rad (grados-a-rad angulo)
            x2 (+ x (* longitud (Math/cos rad)))
            y2 (+ y (* longitud (Math/sin rad)))]
           [x2 y2]))

(defn adelante [tortuga]
      (let [{:keys [pos angulo pluma-abajo? lineas]} tortuga
            nueva-pos (mover tortuga)
            nueva-linea (if pluma-abajo?
                          [[(first pos) (second pos) (first nueva-pos) (second nueva-pos)]]
                          [])]
           (-> tortuga
               (assoc :pos nueva-pos)
               (update :lineas into nueva-linea))))


(defn saltar [tortuga]
      (-> tortuga
          (assoc :pluma-abajo? false)
          adelante
          (assoc :pluma-abajo? true)))

(defn rotar [tortuga grados]
      (update tortuga :angulo #(mod (+ % grados) 360)))

(defn interpretar-caracter [estado angulo caracter]
      (let [{:keys [pila lineas]} estado
            tortuga (peek pila)
            resto (pop pila)]
           (case caracter
                 (\F \G)
                 (let [nueva (adelante tortuga)]
                      {:pila (conj resto nueva)
                       :lineas (into lineas (:lineas nueva))})

                 (\f \g)
                 (let [nueva (saltar tortuga)]
                      {:pila (conj resto nueva)
                       :lineas lineas})

                 \+ {:pila (conj resto (rotar tortuga (- angulo))) :lineas lineas}
                 \- {:pila (conj resto (rotar tortuga angulo))     :lineas lineas}
                 \| {:pila (conj resto (rotar tortuga 180))        :lineas lineas}
                 \[ {:pila (conj pila tortuga)                     :lineas lineas}
                 \] {:pila resto                                   :lineas lineas}
                 ;; Caracteres no reconocidos, se ignoran
                 {:pila pila :lineas lineas})))

(defn generar-cadena [iteraciones axioma reglas]
      (let [aplicar (fn [cadena]
                        (apply str (map #(get reglas % (str %)) cadena)))]
           (nth (iterate aplicar axioma) iteraciones)))

(defn svg-line [[x1 y1 x2 y2] max-y]
      (let [flip (fn [y] (- max-y y))]
           (str "  <line x1=\"" x1 "\" y1=\"" (flip y1)
                "\" x2=\"" x2 "\" y2=\"" (flip y2)
                "\" stroke=\"black\" stroke-width=\"0.5\" />\n")))


(defn get-bounds [lineas]
      (let [coords (mapcat identity lineas)
            xs (take-nth 2 coords)
            ys (take-nth 2 (rest coords))]
           [(apply min xs) (apply min ys)
            (apply max xs) (apply max ys)]))

(defn render-svg [lineas]
      (let [[min-x min-y max-x max-y] (get-bounds lineas)
            padding 10
            width (+ (- max-x min-x) (* 2 padding))
            height (+ (- max-y min-y) (* 2 padding))
            view-x (- min-x padding)
            view-y (- min-y padding)
            flipped-lines (map #(svg-line % max-y) lineas)]
           (str "<svg viewBox=\"" view-x " " view-y " "
                width " " height "\" xmlns=\"http://www.w3.org/2000/svg\">\n"
                (apply str flipped-lines)
                "</svg>")))




(defn -main [& args]
      (let [[archivo iteraciones archivo-salida] args
            iteraciones (Integer/parseInt iteraciones)
            contenido (slurp (io/resource archivo))
            lineas (str/split-lines contenido)
            angulo (Double/parseDouble (first lineas))
            axioma (second lineas)
            reglas (into {}
                         (map #(let [[clave valor] (str/split % #" " 2)]
                                    [(first clave) valor])
                              (drop 2 lineas)))
            cadena (generar-cadena iteraciones axioma reglas)
            estado-inicial {:pila [(tortuga-inicial)] :lineas []}
            estado-final (reduce #(interpretar-caracter % angulo %2)
                                 estado-inicial
                                 cadena)
            svg (render-svg (:lineas estado-final))]
           (spit archivo-salida svg)))
