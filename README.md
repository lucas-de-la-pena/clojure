# TP2 - Paradigmas de la Programación (TB025) FIUBA
## Integrantes
### Andruet, Benjamín - 112059
### de la Peña, Lucas - 111733

## Introducción
Se implementa en `Clojure` un programa que permite **generar imágenes fractales** mediante un algoritmo basado en **sistemas-L**, el patrón del sistema-L es provisto por el usuario mediante archivos `.sl` a través de la carpeta resources. Los graficos son simulados a partir de la utilización de una "tortuga" y las imágenes poseen el formato estándar SVG. 

### Formato de los archivos .sl
```bash
<ángulo>
<axioma>
<predecesor1> <sucesor1>
<predecesor2> <sucesor2>
<predecesor3> <sucesor3>
...
```

Por ejemplo, el sistema del ejemplo anterior se puede codificar en un archivo arbol.sl:
```bash
22.5
X
F FF
X F+[[X]-X]-F[-FX]+X
```

## Funcionamiento
> **IMPORTANTE: Los archivos .sl deben guardarse en la carpeta /tp2/resources para ser leídos correctamente por el programa. **

El programa recibe tres parámetros por la línea de comandos:
```bash
$ lein run <archivo.sl> <cant. iteraciones> <nombre del svg a generar>
```

Por ejemplo:
```bash
$ lein run arbol.sl 3 arbol.svg
```

El proyecto ya tiene como base un conjunto de archivos `.sl` con distintos patrones a probar dentro de la carpeta `resources`.

------------


[![Review Assignment Due Date](https://classroom.github.com/assets/deadline-readme-button-22041afd0340ce965d47ae6ef1cefeee28c7c493a6346c4f15d667ab976d596c.svg)](https://classroom.github.com/a/iKOM0kZM)
