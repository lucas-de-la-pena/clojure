(ns tp2.core
    (:gen-class)
    (:require [clojure.string :as str]
      [clojure.java.io :as io]))

;; Constante para el movimiento de la tortuga -distancia por paso-
(def longitud 10)

(defn tortuga-inicial []
      "Devuelve el estado inicial de la tortuga:
       - Posición en [0 0]
       - Ángulo 90° (mirando hacia arriba)
       - Pluma abajo (dibuja al moverse)
       - Lista de líneas vacía"
      {:pos [0 0]
       :angulo 90
       :pluma-abajo? true
       :lineas []})

(defn grados-a-rad [grados]
      "Convierte grados sexagesimales a radianes.
       Parámetro:
       - grados: número (ángulo en grados)
       Retorna:
       - ángulo en radianes (float)"
      (/ (* grados Math/PI) 180))

(defn mover [tortuga]
      "Calcula la nueva posición de la tortuga tras moverse una distancia fija `longitud`
       en la dirección del ángulo actual.
       Parámetro:
       - tortuga: mapa con clave :pos [x y] y :angulo en grados
       Retorna:
       - vector [x2 y2] con la nueva posición"
      (let [{[x y] :pos
             angulo :angulo} tortuga
            rad (grados-a-rad angulo)
            x2 (+ x (* longitud (Math/cos rad)))
            y2 (+ y (* longitud (Math/sin rad)))]
           [x2 y2]))

(defn adelante [tortuga]
      "Mueve la tortuga hacia adelante según su ángulo actual.
       Si la pluma está abajo, agrega una línea desde la posición anterior hasta la nueva.
       Parámetro:
       - tortuga: mapa con estado actual
       Retorna:
       - nuevo estado de la tortuga con posición y líneas actualizadas"
      (let [{:keys [pos angulo pluma-abajo? lineas]} tortuga
            nueva-pos (mover tortuga)
            nueva-linea (if pluma-abajo?
                          [[(first pos) (second pos) (first nueva-pos) (second nueva-pos)]]
                          [])]
           (-> tortuga
               (assoc :pos nueva-pos)
               (update :lineas into nueva-linea))))

(defn saltar [tortuga]
      "Mueve la tortuga hacia adelante sin dibujar (pluma arriba).
       Parámetro:
       - tortuga: mapa con estado actual
       Retorna:
       - nuevo estado de la tortuga con posición actualizada, sin agregar líneas"
      (-> tortuga
          (assoc :pluma-abajo? false)
          adelante
          (assoc :pluma-abajo? true)))

(defn rotar [tortuga grados]
      "Rota la tortuga un cierto ángulo en grados.
       La rotación es modular 360 para mantener el ángulo entre 0 y 359.
       Parámetro:
       - tortuga: mapa con estado actual
       - grados: número entero, puede ser positivo (sentido antihorario) o negativo
       Retorna:
       - estado actualizado con el nuevo ángulo"
      (update tortuga :angulo #(mod (+ % grados) 360)))

(defn interpretar-caracter [estado angulo caracter]
      "Interpreta un carácter del string de instrucciones para modificar el estado de la tortuga.
       Parámetros:
       - estado: mapa con claves :pila (stack de tortugas) y :lineas (líneas dibujadas)
       - angulo: número que indica el ángulo de rotación para '+' y '-'
       - caracter: carácter que indica la acción a realizar
       Retorna:
       - nuevo estado con pila y líneas actualizadas según la acción:
         - 'F' o 'G': avanzar dibujando
         - 'f' o 'g': avanzar sin dibujar
         - '+': rotar negativa (sentido horario)
         - '-': rotar positiva (sentido antihorario)
         - '|': rotar 180 grados
         - '[': apilar estado actual (push)
         - ']': desapilar estado anterior (pop)
         - Otros caracteres se ignoran"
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
      "Genera la cadena resultante tras aplicar las reglas de producción un número de iteraciones.
       Parámetros:
       - iteraciones: entero, cantidad de veces que se aplican las reglas
       - axioma: string inicial (cadena base)
       - reglas: mapa de caracteres a strings para reemplazo
       Retorna:
       - string resultante después de las iteraciones"
      (let [aplicar (fn [cadena]
                        (apply str (map #(get reglas % (str %)) cadena)))]
           (nth (iterate aplicar axioma) iteraciones)))

(defn svg-line [[x1 y1 x2 y2] max-y]
      "Genera una línea SVG con las coordenadas dadas, aplicando un flip vertical para que
       el eje Y crezca hacia arriba.
       Parámetros:
       - [x1 y1 x2 y2]: vector con las coordenadas de la línea
       - max-y: valor máximo de Y para calcular el flip vertical
       Retorna:
       - string con la etiqueta <line> SVG formateada"
      (let [flip (fn [y] (- max-y y))]
           (str "  <line x1=\"" x1 "\" y1=\"" (flip y1)
                "\" x2=\"" x2 "\" y2=\"" (flip y2)
                "\" stroke=\"black\" stroke-width=\"0.5\" />\n")))

(defn get-bounds [lineas]
      "Calcula el rectángulo mínimo que contiene todas las líneas.
       Parámetro:
       - lineas: secuencia de vectores [x1 y1 x2 y2]
       Retorna:
       - vector [min-x min-y max-x max-y] con los límites"
      (let [coords (mapcat identity lineas)
            xs (take-nth 2 coords)
            ys (take-nth 2 (rest coords))]
           [(apply min xs) (apply min ys)
            (apply max xs) (apply max ys)]))

(defn render-svg [lineas]
      "Genera el string completo de SVG para la lista de líneas. Aplica padding y flip vertical.
       Parámetro:
       - lineas: secuencia de vectores [x1 y1 x2 y2]
       Retorna:
       - string con el SVG listo para guardarse o visualizarse"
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
      "Comportamiento:
       - lee el archivo, genera la cadena tras las iteraciones,
       - interpreta la cadena para generar líneas,
       - crea el SVG con las líneas resultantes,
       - y escribe el SVG en el archivo de salida."
      [& args]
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
