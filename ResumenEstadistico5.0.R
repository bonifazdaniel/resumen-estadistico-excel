# ============================================================
# App: Resumen estadístico
# Descripción: Sube un archivo Excel (.xlsx/.xls) y obtén un
#              resumen estadístico completo de cada columna,
#              separando variables numéricas de categóricas.
#
# Para correr la app:
#   1. Instala los paquetes necesarios (una sola vez):
#        install.packages(c("shiny", "readxl", "DT", "ggplot2", "gridExtra"))
#   2. En RStudio, abre este archivo y presiona "Run App"
#      (o ejecuta: shiny::runApp("app.R"))
# ============================================================

library(shiny)
library(readxl)
library(DT)
library(ggplot2)
library(gridExtra)
library(grid)

# ---------------------------------------------------------
# Funciones auxiliares de cálculo estadístico
# ---------------------------------------------------------

# Asimetría (skewness) - coeficiente de Fisher-Pearson
calc_skewness <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 3) return(NA_real_)
  m <- mean(x)
  s <- sqrt(sum((x - m)^2) / n)
  if (s == 0) return(NA_real_)
  (sum((x - m)^3) / n) / (s^3)
}

# Curtosis (exceso de curtosis; 0 = igual que la normal)
calc_kurtosis <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 4) return(NA_real_)
  m <- mean(x)
  s <- sqrt(sum((x - m)^2) / n)
  if (s == 0) return(NA_real_)
  (sum((x - m)^4) / n) / (s^4) - 3
}

# Moda (funciona para numéricas y categóricas)
calc_mode <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  tab <- table(x)
  names(tab)[which.max(tab)]
}

# Resumen completo para una columna NUMÉRICA
summarize_numeric <- function(x) {
  n_total   <- length(x)
  n_missing <- sum(is.na(x))
  xc <- x[!is.na(x)]
  n  <- length(xc)

  if (n == 0) {
    return(as.list(setNames(rep(NA_real_, 18),
      c("n","n_missing","min","q1","median","mean","q3","max",
        "sd","var","range","iqr","cv","skewness","kurtosis",
        "se","ci_lower","ci_upper"))))
  }

  media   <- mean(xc)
  desv    <- sd(xc)
  se      <- if (n > 1) desv / sqrt(n) else NA_real_
  t_crit  <- if (n > 1) qt(0.975, df = n - 1) else NA_real_
  q       <- quantile(xc, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)

  list(
    n         = n_total,
    n_missing = n_missing,
    min       = min(xc),
    q1        = unname(q[1]),
    median    = unname(q[2]),
    mean      = media,
    q3        = unname(q[3]),
    max       = max(xc),
    sd        = desv,
    var       = var(xc),
    range     = max(xc) - min(xc),
    iqr       = unname(q[3] - q[1]),
    cv        = if (media != 0) (desv / media) * 100 else NA_real_,
    skewness  = calc_skewness(xc),
    kurtosis  = calc_kurtosis(xc),
    se        = se,
    ci_lower  = if (!is.na(se)) media - t_crit * se else NA_real_,
    ci_upper  = if (!is.na(se)) media + t_crit * se else NA_real_
  )
}

# Resumen completo para una columna CATEGÓRICA / TEXTO
summarize_categorical <- function(x) {
  n_total   <- length(x)
  n_missing <- sum(is.na(x) | trimws(as.character(x)) == "")
  xc <- x[!(is.na(x) | trimws(as.character(x)) == "")]
  n  <- length(xc)

  tab <- if (n > 0) table(xc) else table(character(0))
  moda      <- if (n > 0) names(tab)[which.max(tab)] else NA
  moda_frec <- if (n > 0) max(tab) else NA_integer_

  list(
    n          = n_total,
    n_missing  = n_missing,
    n_unique   = length(unique(xc)),
    mode       = moda,
    mode_freq  = moda_frec,
    mode_pct   = if (n > 0) round(100 * moda_frec / n, 1) else NA_real_
  )
}

# ---------------------------------------------------------
# Funciones auxiliares de graficación
# ---------------------------------------------------------

# Construye un histograma con líneas/bandas para los parámetros
# numéricos que el usuario haya seleccionado.
plot_histograma <- function(x, var_name, params_sel) {
  x <- x[!is.na(x)]
  s <- summarize_numeric(x)
  df <- data.frame(valor = x)

  p <- ggplot(df, aes(x = valor)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30,
                    fill = "#7a1f3d", alpha = 0.35, color = "white") +
    labs(title = paste("Histograma de", var_name),
         x = var_name, y = "Densidad") +
    theme_minimal(base_size = 13)

  # La curva de densidad solo se puede calcular si hay variación en los datos
  if (length(unique(x)) > 1 && isTRUE(s$sd > 0)) {
    p <- p + geom_density(color = "#2b2b2b", linewidth = 0.8)
  }

  # Bandas (rangos) sombreadas
  bandas <- list(
    "Rango"                = c(s$min, s$max, "#f0a202"),
    "RIC (Q1-Q3)"          = c(s$q1, s$q3, "#1f7a4d"),
    "± 1 Desv. Est."       = c(s$mean - s$sd, s$mean + s$sd, "#2a6f97"),
    "IC 95% de la media"   = c(s$ci_lower, s$ci_upper, "#a63a50")
  )
  for (nombre in names(bandas)) {
    if (nombre %in% params_sel) {
      b <- bandas[[nombre]]
      xmin <- as.numeric(b[1]); xmax <- as.numeric(b[2])
      if (!is.na(xmin) && !is.na(xmax)) {
        p <- p + annotate("rect", xmin = xmin, xmax = xmax,
                           ymin = -Inf, ymax = Inf, fill = b[3], alpha = 0.12)
      }
    }
  }

  # Líneas verticales (puntos de referencia)
  puntos <- list(
    "Mínimo"      = c(s$min, "#f0a202"),
    "1er Cuartil" = c(s$q1, "#1f7a4d"),
    "Mediana"     = c(s$median, "#7a1f3d"),
    "Media"       = c(s$mean, "#2a6f97"),
    "3er Cuartil" = c(s$q3, "#1f7a4d"),
    "Máximo"      = c(s$max, "#f0a202")
  )
  lineas_df <- do.call(rbind, lapply(names(puntos), function(nombre) {
    if (nombre %in% params_sel) {
      data.frame(nombre = nombre, valor = as.numeric(puntos[[nombre]][1]),
                 color = puntos[[nombre]][2])
    }
  }))

  if (!is.null(lineas_df) && nrow(lineas_df) > 0) {
    p <- p + geom_vline(data = lineas_df,
                         aes(xintercept = valor, color = nombre),
                         linewidth = 1, linetype = "dashed") +
      scale_color_manual(name = "Parámetro",
                          values = setNames(lineas_df$color, lineas_df$nombre))
  }

  p
}

# Construye un boxplot horizontal anotado con los parámetros elegidos
plot_boxplot <- function(x, var_name, params_sel) {
  x <- x[!is.na(x)]
  s <- summarize_numeric(x)
  df <- data.frame(valor = x, grupo = var_name)

  p <- ggplot(df, aes(x = grupo, y = valor)) +
    geom_boxplot(fill = "#b98ca0", alpha = 0.5, outlier.color = "#7a1f3d") +
    geom_jitter(width = 0.08, alpha = 0.35, color = "#2b2b2b") +
    coord_flip() +
    labs(title = paste("Boxplot de", var_name), x = NULL, y = var_name) +
    theme_minimal(base_size = 13)

  puntos <- list(
    "Mínimo"      = c(s$min, "#f0a202"),
    "1er Cuartil" = c(s$q1, "#1f7a4d"),
    "Mediana"     = c(s$median, "#7a1f3d"),
    "Media"       = c(s$mean, "#2a6f97"),
    "3er Cuartil" = c(s$q3, "#1f7a4d"),
    "Máximo"      = c(s$max, "#f0a202")
  )
  lineas_df <- do.call(rbind, lapply(names(puntos), function(nombre) {
    if (nombre %in% params_sel) {
      data.frame(nombre = nombre, valor = as.numeric(puntos[[nombre]][1]),
                 color = puntos[[nombre]][2])
    }
  }))

  if (!is.null(lineas_df) && nrow(lineas_df) > 0) {
    p <- p + geom_hline(data = lineas_df,
                         aes(yintercept = valor, color = nombre),
                         linewidth = 1, linetype = "dashed") +
      scale_color_manual(name = "Parámetro",
                          values = setNames(lineas_df$color, lineas_df$nombre))
  }

  p
}

# Gráfica de barras para una variable categórica, resaltando la moda
plot_barras_categorica <- function(x, var_name) {
  x <- x[!(is.na(x) | trimws(as.character(x)) == "")]
  df <- as.data.frame(table(x))
  names(df) <- c("categoria", "frecuencia")
  moda <- df$categoria[which.max(df$frecuencia)]
  df$es_moda <- ifelse(df$categoria == moda, "Moda", "Otra categoría")

  ggplot(df, aes(x = reorder(categoria, -frecuencia), y = frecuencia, fill = es_moda)) +
    geom_col() +
    scale_fill_manual(name = NULL, values = c("Moda" = "#7a1f3d", "Otra categoría" = "#b98ca0")) +
    labs(title = paste("Frecuencias de", var_name), x = var_name, y = "Frecuencia") +
    theme_minimal(base_size = 13) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

# Construye el data.frame de resumen para columnas numéricas
build_tabla_numerica <- function(df) {
  cols_num <- names(df)[sapply(df, is.numeric)]
  if (length(cols_num) == 0) return(NULL)
  do.call(rbind, lapply(cols_num, function(col) {
    s <- summarize_numeric(df[[col]])
    data.frame(
      Variable      = col,
      n             = s$n,
      Faltantes     = s$n_missing,
      Min           = round(s$min, 3),
      Q1            = round(s$q1, 3),
      Mediana       = round(s$median, 3),
      Media         = round(s$mean, 3),
      Q3            = round(s$q3, 3),
      Max           = round(s$max, 3),
      DE            = round(s$sd, 3),
      Varianza      = round(s$var, 3),
      Rango         = round(s$range, 3),
      RIC           = round(s$iqr, 3),
      `CV(%)`       = round(s$cv, 2),
      Asimetria     = round(s$skewness, 3),
      Curtosis      = round(s$kurtosis, 3),
      `Error Est.`  = round(s$se, 3),
      `IC95% inf`   = round(s$ci_lower, 3),
      `IC95% sup`   = round(s$ci_upper, 3),
      check.names   = FALSE
    )
  }))
}

# Construye el data.frame de resumen para columnas categóricas
build_tabla_categorica <- function(df) {
  cols_cat <- names(df)[!sapply(df, is.numeric)]
  if (length(cols_cat) == 0) return(NULL)
  do.call(rbind, lapply(cols_cat, function(col) {
    s <- summarize_categorical(df[[col]])
    data.frame(
      Variable            = col,
      n                   = s$n,
      Faltantes           = s$n_missing,
      `Categorias unicas` = s$n_unique,
      Moda                = s$mode,
      `Frec. moda`        = s$mode_freq,
      `% moda`            = s$mode_pct,
      check.names         = FALSE
    )
  }))
}

# Dibuja una tabla en el PDF, partiéndola en varias páginas si no cabe,
# repitiendo el encabezado de columnas en cada página.
dibujar_tabla_paginada <- function(datos_tabla, titulo, base_size = 7, filas_por_pagina = 20) {
  n <- nrow(datos_tabla)
  paginas <- max(1, ceiling(n / filas_por_pagina))
  for (p in seq_len(paginas)) {
    ini <- (p - 1) * filas_por_pagina + 1
    fin <- min(p * filas_por_pagina, n)
    chunk <- datos_tabla[ini:fin, , drop = FALSE]

    grid.newpage()
    subtitulo <- if (paginas > 1) paste0(titulo, "  (página ", p, " de ", paginas, ")") else titulo
    grid.text(subtitulo, y = 0.97, gp = gpar(fontsize = 15, fontface = "bold"))

    tg <- tableGrob(chunk, rows = NULL,
               theme = ttheme_default(base_size = base_size, padding = unit(c(3, 2), "mm")))
    tg$vp <- viewport(y = 0.45)
    grid.draw(tg)
  }
}

# ---------------------------------------------------------
# UI
# ---------------------------------------------------------
ui <- fluidPage(
  titlePanel("📊 Resumen estadístico"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      fileInput("archivo", "Sube tu archivo Excel",
                accept = c(".xlsx", ".xls")),
      uiOutput("selector_hoja"),
      hr(),
      textInput("hecho_por", "Hecho por (opcional)", placeholder = "Tu nombre"),
      downloadButton("descargar_reporte", "📄 Reporte", class = "btn-block"),
      hr(),
      helpText("Las columnas numéricas y categóricas se ",
               "resumen por separado, ya que no todos los ",
               "parámetros aplican a ambos tipos de dato."),
      helpText("El reporte incluye las tablas resumen completas, ",
               "y las gráficas de todas las variables numéricas y ",
               "categóricas que tengas seleccionadas en las pestañas ",
               "de gráficas, con los parámetros marcados en ese momento.")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Variables numéricas", br(), DTOutput("tabla_numerica")),
        tabPanel("Variables categóricas", br(), DTOutput("tabla_categorica")),
        tabPanel("Gráficas numéricas", br(),
          fluidRow(
            column(4, uiOutput("selector_var_num")),
            column(8, checkboxGroupInput("params_graf", "Parámetros a graficar",
                     choices = c("Mínimo","1er Cuartil","Mediana","Media","3er Cuartil","Máximo",
                                 "Rango","RIC (Q1-Q3)","± 1 Desv. Est.","IC 95% de la media"),
                     selected = c("Media","Mediana"), inline = TRUE))
          ),
          uiOutput("plot_histograma_ui"),
          br(),
          uiOutput("plot_boxplot_ui")
        ),
        tabPanel("Gráficas categóricas", br(),
          uiOutput("selector_var_cat"),
          uiOutput("plot_barras_ui")
        ),
        tabPanel("Vista previa de datos", br(), DTOutput("tabla_datos"))
      )
    )
  )
)

# ---------------------------------------------------------
# SERVER
# ---------------------------------------------------------
server <- function(input, output, session) {

  # Detecta las hojas del archivo subido
  output$selector_hoja <- renderUI({
    req(input$archivo)
    hojas <- excel_sheets(input$archivo$datapath)
    selectInput("hoja", "Hoja del archivo", choices = hojas, selected = hojas[1])
  })

  # Lee los datos de la hoja seleccionada
  datos <- reactive({
    req(input$archivo, input$hoja)
    as.data.frame(read_excel(input$archivo$datapath, sheet = input$hoja))
  })

  output$tabla_datos <- renderDT({
    req(datos())
    datatable(datos(), options = list(scrollX = TRUE, pageLength = 10))
  })

  # Tabla resumen: variables numéricas
  output$tabla_numerica <- renderDT({
    resumen <- build_tabla_numerica(datos())
    validate(need(!is.null(resumen), "No se detectaron columnas numéricas."))
    datatable(resumen, options = list(scrollX = TRUE, pageLength = 15), rownames = FALSE)
  })

  # Tabla resumen: variables categóricas / texto
  output$tabla_categorica <- renderDT({
    resumen <- build_tabla_categorica(datos())
    validate(need(!is.null(resumen), "No se detectaron columnas categóricas."))
    datatable(resumen, options = list(scrollX = TRUE, pageLength = 15), rownames = FALSE)
  })

  # --- Selectores de variable para las pestañas de gráficas (selección múltiple) ---
  output$selector_var_num <- renderUI({
    df <- datos()
    req(df)
    cols_num <- names(df)[sapply(df, is.numeric)]
    validate(need(length(cols_num) > 0, "No hay columnas numéricas para graficar."))
    selectInput("var_num", "Variable(s) numérica(s)", choices = cols_num,
                selected = cols_num[1], multiple = TRUE)
  })

  output$selector_var_cat <- renderUI({
    df <- datos()
    req(df)
    cols_cat <- names(df)[!sapply(df, is.numeric)]
    validate(need(length(cols_cat) > 0, "No hay columnas categóricas para graficar."))
    selectInput("var_cat", "Variable(s) categórica(s)", choices = cols_cat,
                selected = cols_cat[1], multiple = TRUE)
  })

  # --- Gráficas numéricas: una fila por variable seleccionada ---
  output$plot_histograma_ui <- renderUI({
    req(input$var_num)
    plotOutput("plot_histograma", height = paste0(320 * length(input$var_num), "px"))
  })
  output$plot_histograma <- renderPlot({
    req(input$var_num)
    df <- datos()
    plots <- lapply(input$var_num, function(v) plot_histograma(df[[v]], v, input$params_graf))
    grid.arrange(grobs = plots, ncol = 1)
  })

  output$plot_boxplot_ui <- renderUI({
    req(input$var_num)
    plotOutput("plot_boxplot", height = paste0(200 * length(input$var_num), "px"))
  })
  output$plot_boxplot <- renderPlot({
    req(input$var_num)
    df <- datos()
    plots <- lapply(input$var_num, function(v) plot_boxplot(df[[v]], v, input$params_graf))
    grid.arrange(grobs = plots, ncol = 1)
  })

  # --- Gráfica categórica: una fila por variable seleccionada ---
  output$plot_barras_ui <- renderUI({
    req(input$var_cat)
    plotOutput("plot_barras", height = paste0(380 * length(input$var_cat), "px"))
  })
  output$plot_barras <- renderPlot({
    req(input$var_cat)
    df <- datos()
    plots <- lapply(input$var_cat, function(v) plot_barras_categorica(df[[v]], v))
    grid.arrange(grobs = plots, ncol = 1)
  })

  # --- Reporte PDF completo (tablas + gráficas) ---
  output$descargar_reporte <- downloadHandler(
    filename = function() {
      paste0("Reporte_estadistico_", format(Sys.Date(), "%Y%m%d"), ".pdf")
    },
    content = function(file) {
      df <- datos()
      req(df)
      cols_num <- names(df)[sapply(df, is.numeric)]
      cols_cat <- names(df)[!sapply(df, is.numeric)]
      params_sel <- input$params_graf
      if (is.null(params_sel)) params_sel <- character(0)

      pdf(file, width = 11, height = 8.5)
      on.exit(dev.off(), add = TRUE)

      # --- Portada ---
      grid.newpage()
      grid.text("Reporte Estadístico", y = 0.65, gp = gpar(fontsize = 26, fontface = "bold"))
      grid.text(paste("Archivo:", if (!is.null(input$archivo)) input$archivo$name else "—"),
                 y = 0.55, gp = gpar(fontsize = 13))
      grid.text(paste("Hoja:", if (!is.null(input$hoja)) input$hoja else "—"),
                 y = 0.50, gp = gpar(fontsize = 13))
      grid.text(paste("Fecha de generación:", format(Sys.time(), "%d/%m/%Y %H:%M")),
                 y = 0.45, gp = gpar(fontsize = 13))
      grid.text(paste0("Observaciones: ", nrow(df), "   |   Variables: ", ncol(df)),
                 y = 0.40, gp = gpar(fontsize = 13))
      if (!is.null(input$hecho_por) && trimws(input$hecho_por) != "") {
        grid.text(paste("Hecho por:", trimws(input$hecho_por)),
                   y = 0.35, gp = gpar(fontsize = 13, fontface = "italic"))
      }

      # --- Tabla resumen numérica ---
      tryCatch({
        tabla_num <- build_tabla_numerica(df)
        if (!is.null(tabla_num)) {
          dibujar_tabla_paginada(tabla_num, "Resumen de variables numéricas",
                                  base_size = 7, filas_por_pagina = 18)
        }
      }, error = function(e) {
        grid.newpage()
        grid.text(paste("No se pudo generar la tabla numérica:\n", conditionMessage(e)),
                   gp = gpar(fontsize = 10, col = "red"))
      })

      # --- Tabla resumen categórica ---
      tryCatch({
        tabla_cat <- build_tabla_categorica(df)
        if (!is.null(tabla_cat)) {
          dibujar_tabla_paginada(tabla_cat, "Resumen de variables categóricas",
                                  base_size = 9, filas_por_pagina = 28)
        }
      }, error = function(e) {
        grid.newpage()
        grid.text(paste("No se pudo generar la tabla categórica:\n", conditionMessage(e)),
                   gp = gpar(fontsize = 10, col = "red"))
      })

      # --- Gráficas de las variables numéricas seleccionadas ---
      for (col in intersect(input$var_num, cols_num)) {
        tryCatch({
          print(plot_histograma(df[[col]], col, params_sel))
        }, error = function(e) {
          grid.newpage()
          grid.text(paste0("No se pudo generar el histograma de '", col, "':\n", conditionMessage(e)),
                     gp = gpar(fontsize = 10, col = "red"))
        })
        tryCatch({
          print(plot_boxplot(df[[col]], col, params_sel))
        }, error = function(e) {
          grid.newpage()
          grid.text(paste0("No se pudo generar el boxplot de '", col, "':\n", conditionMessage(e)),
                     gp = gpar(fontsize = 10, col = "red"))
        })
      }

      # --- Gráficas de las variables categóricas seleccionadas ---
      for (col in intersect(input$var_cat, cols_cat)) {
        tryCatch({
          print(plot_barras_categorica(df[[col]], col))
        }, error = function(e) {
          grid.newpage()
          grid.text(paste0("No se pudo generar la gráfica de '", col, "':\n", conditionMessage(e)),
                     gp = gpar(fontsize = 10, col = "red"))
        })
      }
    }
  )
}

shinyApp(ui, server)
