# TFM-MUMADE-Yousra-Bedlou

Este repositorio contiene el material complementario empleado para la replicabilidad del Trabajo Fin de Máster.

El análisis empírico se desarrolla mediante scripts reproducibles en lenguaje R. El script del capítulo II recoge la lectura, depuración y construcción de las muestras, así como la generación de descriptivos, contrastes preliminares, correlaciones simples y gráficos exploratorios. El script del capítulo IV desarrolla la estimación de los modelos GJR-GARCH(1,1), DCC-GARCH y Diebold-Yilmaz, junto con las tablas, gráficos y archivos de validación asociados.

## Contenido del repositorio

* Scripts en R empleados en el análisis empírico.
* Archivos de datos utilizados para la construcción de las muestras.
* Tablas generadas en formato Excel y CSV.
* Archivos de validación y documentación del entorno computacional.

## Reproducibilidad

Para reproducir el análisis, debe ejecutarse en primer lugar el script correspondiente al capítulo II, ya que genera los archivos de retornos y precios necesarios para las estimaciones posteriores. A continuación, puede ejecutarse el script del capítulo IV, que utiliza dichas salidas como insumo para la modelización econométrica.

La información técnica del entorno de ejecución se documenta mediante la salida de `sessionInfo()` de R, incluida en el anexo correspondiente del TFM.

## Nota

Los materiales incluidos en este repositorio tienen finalidad académica y se aportan como soporte de transparencia, trazabilidad y replicabilidad del análisis empírico desarrollado en el TFM.
