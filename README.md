==========ANÁLISIS DE DATOS EN SIMULACIÓN DE SISTEMAS==========

====DESCRIPCIÓN====
    Este proyecto implementa técnicas de probabilidad y estadística aplicadas a la simulación de sistemas, desarrollado en R. 
    Incluye generadores de números aleatorios, pruebas estadísticas y visualización de resultados.

====CARACTERÍSTICAS====

  GENERADORES
    -Generadores Congruenciales Lineales: Implementación desde cero de algoritmos para generar secuencias pseudoaleatorias.
    -Distribución Uniforme: Generación de variables aleatorias con distribución uniforme en diferentes intervalos.
    -Método de Transformación Inversa: Para generar otras distribuciones a partir de la uniforme.
    
  PRUEBAS ESTADÍSTICAS
    -Prueba de Poker: Verifica la independencia y aleatoriedad de las secuencias generadas.
    -Prueba de Chi-Cuadrada: Evalúa la bondad de ajuste de las distribuciones.
    -Prueba de Corridas: Analiza la aleatoriedad de las secuencias.
    
  VISUALIZACIONES
    -Histogramas: Para visualizar la distribución de frecuencias.
    -Gráficos Q-Q: Comparan cuantiles observados vs teóricos.
    -Series Temporales: Visualización de secuencias generadas.
    -Boxplots: Análisis de dispersión y valores atípicos.

====TECNOLOGÍAS UTILIZADAS====

  -Lenguaje: R (versión 4.0+)
  -Paquetes Principales:
  -ggplot2 - Visualización avanzada
  -dplyr - Manipulación de datos
  -shiny - Dashboard interactivo
  -testthat - Pruebas unitarias
