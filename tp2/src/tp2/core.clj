(ns tp2.core
  (:gen-class)
  (:require [clojure.string :as str]
            [clojure.java.io :as io]))

;; Constante para el movimiento de la tortuga -distancia por paso-
(def longitud 10)

(defn tortuga-inicial
  "Devuelve el estado inicial de la tortuga:
 - Posición en [0 0]
 - Ángulo 90° (mirando hacia arriba)
 - Pluma abajo (dibuja al moverse)"
  []
  {:pos [0 0]
   :angulo 90
   :pluma-abajo? true})

(defn grados-a-rad
  "Convierte grados sexagesimales a radianes.
 Parámetro:
 - grados: número (ángulo en grados)
 Retorna:
 - ángulo en radianes (float)"
  [grados]
  (/ (* grados Math/PI) 180))

(defn mover
  "Calcula la nueva posición de la tortuga tras moverse una distancia fija `longitud`
 en la dirección del ángulo actual.
 Parámetro:
 - tortuga: mapa con clave :pos [x y] y :angulo en grados
 Retorna:
 - vector [x2 y2] con la nueva posición"
  [tortuga]
  (let [{[x y] :pos
         angulo :angulo} tortuga
        rad (grados-a-rad angulo)
        x2 (+ x (* longitud (Math/cos rad)))
        y2 (+ y (* longitud (Math/sin rad)))]
    [x2 y2]))

(defn adelante
  "Mueve la tortuga hacia adelante según su ángulo actual.
 Si la pluma está abajo, devuelve la nueva posición a agregar.
 Parámetro:
 - tortuga: mapa con estado actual
 Retorna:
 - vector con la nueva tortuga y la nueva posición (o nil si no dibuja)"
  [tortuga]
  (let [{:keys [pos angulo pluma-abajo?]} tortuga
        nueva-pos (mover tortuga)]
    [(assoc tortuga :pos nueva-pos)
     (when pluma-abajo? nueva-pos)]))

(defn saltar
  "Mueve la tortuga hacia adelante sin dibujar (pluma arriba).
 Parámetro:
 - tortuga: mapa con estado actual
 Retorna:
 - nuevo estado de la tortuga con posición actualizada, sin agregar posiciones"
  [tortuga]
  (-> tortuga
      (assoc :pluma-abajo? false)
      adelante
      first ;; solo importa la tortuga, no la posición
      (assoc :pluma-abajo? true)))

(defn rotar
  "Rota la tortuga un cierto ángulo en grados.
 La rotación es modular 360 para mantener el ángulo entre 0 y 359.
 Parámetro:
 - tortuga: mapa con estado actual
 - grados: número entero, puede ser positivo (sentido antihorario) o negativo
 Retorna:
 - estado actualizado con el nuevo ángulo"
  [tortuga grados]
  (update tortuga :angulo #(mod (+ % grados) 360)))

(defn interpretar-caracter
  "Interpreta un carácter del string de instrucciones para modificar el estado de la tortuga.
 Parámetros:
 - estado: mapa con claves :pila (stack de tortugas) y :posiciones (posiciones dibujadas)
 - angulo: número que indica el ángulo de rotación para '+' y '-'
 - caracter: carácter que indica la acción a realizar
 Retorna:
 - nuevo estado con pila y posiciones actualizadas según la acción:
   - 'F' o 'G': avanzar dibujando
   - 'f' o 'g': avanzar sin dibujar
   - '+': rotar negativa (sentido horario)
   - '-': rotar positiva (sentido antihorario)
   - '|': rotar 180 grados
   - '[': apilar estado actual (push)
   - ']': desapilar estado anterior (pop)
   - Otros caracteres se ignoran"
  [estado angulo caracter]
  (let [{:keys [pila posiciones]} estado
        tortuga (peek pila)
        resto (pop pila)]
    (case caracter
      (\F \G)
      (let [[nueva-tortuga nueva-pos] (adelante tortuga)
            nuevas-posiciones (if nueva-pos (conj posiciones nueva-pos) posiciones)]
        {:pila (conj resto nueva-tortuga)
         :posiciones nuevas-posiciones})

      (\f \g)
      (let [nueva (saltar tortuga)
            pos-actual (:pos nueva)]
        {:pila (conj resto nueva)
         :posiciones (conj posiciones nil pos-actual)})

      \+ {:pila (conj resto (rotar tortuga (- angulo))) :posiciones posiciones}
      \- {:pila (conj resto (rotar tortuga angulo))     :posiciones posiciones}
      \| {:pila (conj resto (rotar tortuga 180))        :posiciones posiciones}
      \[ {:pila (conj pila tortuga)                     :posiciones posiciones}
      \]       (let [nueva-tortuga (peek resto)
                     nueva-pos (:pos nueva-tortuga)]
                 {:pila resto
                  :posiciones (conj posiciones nil nueva-pos)})

      ;; Caracteres no reconocidos, se ignoran
      {:pila pila :posiciones posiciones})))

(defn generar-cadena
  "Genera la cadena resultante tras aplicar las reglas de producción un número de iteraciones.
 Parámetros:
 - iteraciones: entero, cantidad de veces que se aplican las reglas
 - axioma: string inicial (cadena base)
 - reglas: mapa de caracteres a strings para reemplazo
 Retorna:
 - string resultante después de las iteraciones"
  [iteraciones axioma reglas]
  (let [aplicar (fn [cadena]
                  (apply str (map #(get reglas % (str %)) cadena)))]
    (nth (iterate aplicar axioma) iteraciones)))

(defn generar-linea-svg
  "Genera una línea SVG con las coordenadas dadas, aplicando un flip vertical para que
 el eje Y crezca hacia arriba.
 Parámetros:
 - [x1 y1 x2 y2]: vector con las coordenadas de la línea
 - max-y: valor máximo de Y para calcular el flip vertical
 Retorna:
 - string con la etiqueta <line> SVG formateada"
  [[x1 y1 x2 y2] max-y]
  (let [flip (fn [y] (- max-y y))]
    (str "  <line x1=\"" x1 "\" y1=\"" (flip y1)
         "\" x2=\"" x2 "\" y2=\"" (flip y2)
         "\" stroke=\"black\" stroke-width=\"0.5\" />\n")))

(defn obtener-limites
  "Calcula el rectángulo mínimo que contiene todas las líneas.
 Parámetro:
 - lineas: secuencia de vectores [x1 y1 x2 y2]
 Retorna:
 - vector [min-x min-y max-x max-y] con los límites"
  [lineas]
  (let [coords (mapcat identity lineas)
        xs (take-nth 2 coords)
        ys (take-nth 2 (rest coords))]
    [(reduce min xs)
     (reduce min ys)
     (reduce max xs)
     (reduce max ys)]))

(defn renderizar-svg
  "Genera el string completo de SVG para la lista de líneas. Aplica padding y flip vertical.
 Parámetro:
 - lineas: secuencia de vectores [x1 y1 x2 y2]
 Retorna:
 - string con el SVG listo para guardarse o visualizarse"
  [lineas]
  (let [[min-x min-y max-x max-y] (obtener-limites lineas)
        padding 10
        ancho (- max-x min-x)
        alto  (- max-y min-y)
        width (+ ancho (* 2 padding))
        height (+ alto (* 2 padding))
        ajustar-coord (fn [[x1 y1 x2 y2]]
                        [(+ (- x1 min-x) padding)
                         (+ (- y1 min-y) padding)
                         (+ (- x2 min-x) padding)
                         (+ (- y2 min-y) padding)])
        flip-y (fn [y] (- height y))
        generar-linea-svg (fn [[x1 y1 x2 y2]]
                            (str "  <line x1=\"" x1 "\" y1=\"" (flip-y y1)
                                 "\" x2=\"" x2 "\" y2=\"" (flip-y y2)
                                 "\" stroke=\"black\" stroke-width=\"0.5\" />\n"))
        lineas-ajustadas (map ajustar-coord lineas)
        flipped-lines (map generar-linea-svg lineas-ajustadas)]
    (str "<svg viewBox=\"0 0 " width " " height "\" xmlns=\"http://www.w3.org/2000/svg\">\n"
         (apply str flipped-lines)
         "</svg>")))

(defn posiciones-a-lineas
  "Convierte una secuencia de posiciones en una secuencia de líneas [x1 y1 x2 y2].
 Las líneas se generan conectando pares consecutivos de posiciones."
  [posiciones]
  (->> posiciones
       (partition 2 1)
       (filter (fn [[a b]] (and a b))) ; salta segmentos separados por nil
       (map (fn [[a b]] [(first a) (second a) (first b) (second b)]))))

(defn -main
  "Comportamiento:
       - lee el archivo, genera la cadena tras las iteraciones,
       - interpreta la cadena para generar posiciones,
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
        estado-inicial {:pila [(tortuga-inicial)] :posiciones [[0 0]]}
        estado-final (reduce #(interpretar-caracter % angulo %2)
                             estado-inicial
                             cadena)
        posiciones (:posiciones estado-final)
        lineas (posiciones-a-lineas posiciones)
        svg (renderizar-svg lineas)]
    (spit archivo-salida svg)))
