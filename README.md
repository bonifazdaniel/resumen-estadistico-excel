# Resumen estadístico

## Español

**Resumen estadístico** es una aplicación en R/Shiny que permite subir un archivo Excel y obtener automáticamente un análisis estadístico completo de cada columna. Detecta si cada variable es numérica o categórica y calcula los estadísticos correspondientes (mínimo, cuartiles, mediana, media, máximo, desviación estándar, varianza, rango, RIC, coeficiente de variación, asimetría, curtosis, error estándar e intervalo de confianza para numéricas; frecuencias y moda para categóricas). Incluye gráficas interactivas (histogramas, boxplots y gráficas de barras) con selección múltiple de variables y de los parámetros a visualizar, además de un reporte descargable en PDF con las tablas resumen y las gráficas generadas.

### Cómo correr la app

```r
install.packages(c("shiny", "readxl", "DT", "ggplot2", "gridExtra"))
shiny::runApp("app.R")
```

---

## English

**Statistical Summary from Excel** is an R/Shiny application that lets you upload an Excel file and instantly get a complete statistical breakdown of every column. It automatically detects whether each variable is numeric or categorical and computes the relevant statistics (min, quartiles, median, mean, max, standard deviation, variance, range, IQR, coefficient of variation, skewness, kurtosis, standard error, and confidence interval for numeric variables; frequencies and mode for categorical ones). It includes interactive charts (histograms, boxplots, and bar charts) with multi-variable selection and toggleable overlay parameters, plus a downloadable PDF report containing the summary tables and generated plots.

### How to run the app

```r
install.packages(c("shiny", "readxl", "DT", "ggplot2", "gridExtra"))
shiny::runApp("app.R")
```
