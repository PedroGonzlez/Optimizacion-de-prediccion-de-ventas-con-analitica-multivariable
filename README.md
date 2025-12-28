# Optimización de Predicción de Ventas con Analítica Multivariable

En este proyecto se usaron técnicas estadísticas y de ciencia de datos. Con base en el tipo de datos disponibles, se aplicaron estas técnicas para segmentar las tiendas de una conocida compañía de materiales. En síntesis, la implementación de estrategias como MDS, clusterización y regresión multilineal permitió mejorar la predicción de ventas, con resultados más interpretables y útiles para la toma de decisiones.

## Objetivo
- Mejorar la predicción de ventas mediante una metodología estadística interpretable.

## Metodología (resumen)
Partimos con la identificación de variables y la elección de una metrica que sea util para obtener disimilaridad entre observaciones, esto ayuda para notar que tiendas son parecidas entre sí, paso clave para la segmentación por MDS. Posteriormete se implementa un MDS y clusterización para agrupar aquellas tiendas con caracteristicas geograficas similares. Posteriormente se hace una elección de variables por medio de un analisis de factores, analizando a aquellas variables que explican gran parte de la varianza y finalmente se toman aquellas variables que son más explicativas y se usa en los distintos clusters. Esto ayudo a tener un mejor valor en el $R^{2}$, en consecuencia el modelo de ventas se ajusta mejor a los datos y posteriormente se realiza una predicción de ventas.

## Estructura del repositorio
- `proyecto_est.R`: script principal del análisis.
- `Proyecto_de_estadistica_docuento_PedroyYulissa.pdf`: reporte del proyecto con explicación y resultados.

## Requisitos
- R (versión recomendada 4.x)
- Paquetes:
  - `corrplot`
  - `ggplot2`

## Autoría
Pedro Omar Gonzalez Rodriguez.
