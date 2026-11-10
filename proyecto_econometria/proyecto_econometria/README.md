# Determinantes de la producción manufacturera y elasticidades del sector industrial en México (2024)

Proyecto del segundo parcial de Econometría II.

**Integrantes:**
- María Fernanda Yañez Obregón
- Nataly Pamela Ramírez Cano
- Alexander Fuentes Gómez

## Pregunta
¿Cuánto cambia el valor de la producción manufacturera cuando cambian el personal ocupado, las horas trabajadas por trabajador y la remuneración media?

## Datos
Encuesta Mensual de la Industria Manufacturera (EMIM), INEGI, serie 2018. Tabulado nacional por clase de actividad SCIAN (6 dígitos), enero a diciembre de 2024:
https://www.inegi.org.mx/app/tabulados/pxwebv2/pxweb/es/EMIM/EMIM/EMIM_NACIONAL_0.px/

Variables: personal ocupado total, horas trabajadas por el personal ocupado total, remuneraciones pagadas al personal ocupado y total de valor de producción de los productos elaborados. Se descargaron en dos archivos (`datos/EMIM_2024_ene-jun.xml` y `datos/EMIM_2024_jul-dic.xml`).

## Método
Corte transversal de 204 clases de actividad. Transformación logarítmica, regresión lineal múltiple log-log (tipo Cobb-Douglas) estimada por MCO para medir elasticidades, pruebas t y F, prueba de restricciones lineales (rendimientos constantes a escala), VIF, Breusch-Pagan, pruebas de normalidad (Shapiro-Wilk, Jarque-Bera y Kolmogorov-Smirnov con corrección de Lilliefors), errores robustos HC1 e intervalos de confianza para las elasticidades y para las predicciones promedio y puntual.

## Contenido
| Archivo | Qué es |
|---|---|
| `reporte.html` | Reporte con todo el análisis: tablas, figuras y código (abrir en el navegador) |
| `reporte.Rmd` | Fuente del reporte; en RStudio se genera con **Knit** |
| `codigo/analisis.R` | El mismo análisis como script de R |
| `datos/` | Archivos originales del INEGI |
| `resultados/` | Tablas (.csv) y figuras (.png) generadas |
| `proyecto_econometria.Rproj` | Proyecto de RStudio (fija la carpeta de trabajo) |

## Cómo reproducirlo
1. Instalar R y RStudio.
2. Abrir `proyecto_econometria.Rproj` con doble clic.
3. Abrir `reporte.Rmd` y presionar **Knit**, o en la consola ejecutar `source("codigo/analisis.R", encoding = "UTF-8")`.
4. Los paquetes que falten (xml2, car, lmtest, sandwich, nortest, knitr, rmarkdown) se instalan solos.
