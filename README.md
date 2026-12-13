# Reglas de Asociación en MotoGP, Moto2 y Moto3 (2012–2021)

Este repositorio contiene el código en R y la documentación de un trabajo de análisis de datos y minería de reglas de asociación aplicado a la trayectoria de pilotos, marcas y circuitos en las categorías **MotoGP**, **Moto2** y **Moto3** entre **2012 y 2021** (14.909 participaciones analizadas).

## Aviso académico y procedencia de los datos

Este proyecto se ha desarrollado **exclusivamente con fines académicos y formativos**, como parte de una práctica de minería de datos y reglas de asociación.

* **Datos de resultados (`FILTERED_ROWS.csv`):** procedentes del conjunto de datos público *MotoGP Result Dataset* en Kaggle ([amalsalilan/motogpresultdataset](https://www.kaggle.com/datasets/amalsalilan/motogpresultdataset?select=FILTERED_ROWS.csv)).
* **Datos de circuitos (`circuit_data.csv`):** procedentes del conjunto de datos público *MotoGP Circuits* en Kaggle ([mikeenting/motogp-circuits](https://www.kaggle.com/datasets/mikeenting/motogp-circuits/data)).

Los derechos y licencias originales de los conjuntos de datos corresponden a sus respectivos autores y publicadores en Kaggle; este repositorio recoge únicamente el flujo de procesamiento, modelado, visualización y análisis académico elaborado a partir de ellos.

## Resumen del análisis

* **Preparación y validación de datos:** cálculo de experiencia e historial previo antes del corte temporal, unión de resultados y circuitos con comprobación de duplicados y valores ausentes, y discretización de variables deportivas y de trazado.
* **Minería de patrones y reglas:** exploración de conjuntos frecuentes, cerrados y maximales; contraste entre búsqueda sin dirigir y búsqueda dirigida hacia resultados (`Podio`, `Top10`, `Puntos`, `SinPuntos`, `Abandono`); y depuración de redundancias evaluando métricas como soporte, confianza, *lift*, *phi*, *leverage* y convicción.
* **Análisis comparativos y casos especiales:**
  * Reglas estructurales eliminando la racha de la carrera anterior (`CarreraAnterior`).
  * Comparación entre **MotoGP**, **Moto2** y **Moto3** bajo criterios comunes.
  * Evolución en MotoGP entre los periodos **2012–2015** y **2016–2021**.
  * Análisis de «correr en casa» (ilustrando la Paradoja de Simpson), velocidad relativa de carrera y geometría/curvas de los circuitos.
  * Enfoque con **ítems negados (`TRUE`/`FALSE`)** y limpieza de reglas triviales.

## Estructura del repositorio

* `Practica_Reglas_Asociacion.R`: script principal en R con la carga, limpieza, transformación, extracción de reglas, exportación a CSV y generación de gráficos.
* Memoria / informe del trabajo *(ANÁLISIS DE PATRONES DE RENDIMIENTO, ABANDONO Y COMPETITIVIDAD EN MOTOGP, MOTO2 Y MOTO3 (2012 – 2021) MEDIANTE REGLAS DE ASOCIACIÓN)*.
* Gráficos generados y archivos CSV exportados de reglas limpias (`reglas_globales_limpias.csv`, `reglas_estructurales.csv`, `reglas_items_negados.csv`).

## Ejecución

1. Coloca `FILTERED_ROWS.csv` y `circuit_data.csv` en tu directorio de trabajo de R (o ajusta la ruta de lectura si los guardas en una subcarpeta).
2. Ejecuta `Practica_Reglas_Asociacion.R`. El script instala automáticamente los paquetes necesarios si no están presentes (`dplyr`, `arules`, `arulesViz`, `colorspace`, `ggplot2`, `scales`).
