library(ggplot2)

#' Tema de los gráficos
#'
#' @param titulo_x   Título del eje x.
#' @param titulo_y   Título del eje y.
#' @param usar_linea TRUE agrega geom_line() con estilo definido.
#'                   Usar FALSE con autoplot(), ggseasonplot(), ggsubseriesplot(),
#'                   gg_season(), etc., que no admiten el objeto.
#' @param fuente     Texto de la fuente, alineado a la izquierda al pie.
#' @param color_linea Color de la línea (azul marino por defecto).
#' @param familia    Familia tipográfica.
#' @return Una lista de componentes que se suma al gráfico con `+`.
tema_graficos <- function(
    titulo_x,
    titulo_y,
    usar_linea  = TRUE,
    fuente      = "Fuente: Elaboración propia con datos del U.S. Energy Information Administration, 2026",
    color_linea = "#4682B4",
    familia     = ""
) {
  
  tema <- theme_classic(base_size = 11, base_family = familia) +
    theme(
      # Sin título del gráfico
      plot.title    = element_blank(),
      plot.subtitle = element_blank(),
      
      # Títulos de ejes
      axis.title.x = element_text(size = 12, color = "grey10",
                                  margin = margin(t = 8)),
      axis.title.y = element_text(size = 10, color = "grey10",
                                  margin = margin(r = 8)),
      
      # Texto y marcas de los ejes
      axis.text  = element_text(size = 10, color = "grey20"),
      axis.line  = element_line(color = "grey20", linewidth = 0.4),
      axis.ticks = element_line(color = "grey20", linewidth = 0.4),
      
      # Leyenda discreta
      legend.title    = element_text(size = 10),
      legend.text     = element_text(size = 9),
      legend.position = "bottom",
      legend.key.size = unit(0.4, "cm"),
      
      # Fuente al pie, gris claro, alineada a la izquierda
      plot.caption          = element_text(size = 9, color = "grey60",
                                           hjust = 0, margin = margin(t = 10)),
      plot.caption.position = "plot",
      
      plot.margin      = margin(10, 15, 10, 10),
      plot.background  = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA)
    )
  
  componentes <- list(
    labs(x = titulo_x, y = titulo_y, title = NULL, caption = fuente),
    tema
  )
  
  # Línea solo si la figura lo admite
  if (usar_linea) {
    componentes <- c(
      list(geom_line(color = color_linea, linewidth = 0.6, linetype = "solid")),
      componentes
    )
  }
  
  componentes
}

#' Tabla estandarizada de indicadores de desempeño
#'
#' Genera la tabla de indicadores (Modelo, RMSE, MAE, MAPE, AIC, BIC)
#' evaluando los pronósticos sobre el conjunto de prueba.
#'
#' @param modelos      Lista nombrada de modelos ajustados.
#' @param test         Serie de tiempo del conjunto de prueba.
#' @param xreg_list    Lista opcional de matrices xreg (para regresión dinámica).
#' @param newdata_list Lista opcional de data.frames newdata (para tslm con Fourier).
#' @return data.frame con Modelo, RMSE, MAE, MAPE, AIC y BIC.
tabla_indicadores <- function(modelos, test, xreg_list = NULL, newdata_list = NULL) {
  nombres <- names(modelos)
  n <- length(modelos)

  rmse <- numeric(n)
  mae  <- numeric(n)
  mape <- numeric(n)
  aic  <- numeric(n)
  bic  <- numeric(n)

  for (i in seq_len(n)) {
    m <- modelos[[i]]

    if (!is.null(xreg_list) && !is.null(xreg_list[[i]])) {
      fc <- forecast::forecast(m, xreg = xreg_list[[i]])
    } else if (!is.null(newdata_list) && !is.null(newdata_list[[i]])) {
      fc <- forecast::forecast(m, newdata = newdata_list[[i]])
    } else {
      fc <- forecast::forecast(m, h = length(test))
    }

    met <- forecast::accuracy(fc, test)["Test set", c("RMSE", "MAE", "MAPE")]
    rmse[i] <- met["RMSE"]
    mae[i]  <- met["MAE"]
    mape[i] <- met["MAPE"]

    if (inherits(m, "HoltWinters")) {
      aic[i] <- NA_real_
      bic[i] <- NA_real_
    } else if (!is.null(m$aic)) {
      aic[i] <- m$aic
      bic[i] <- m$bic
    } else {
      aic[i] <- stats::AIC(m)
      bic[i] <- stats::BIC(m)
    }
  }

  data.frame(
    Modelo = nombres,
    RMSE   = round(rmse, 2),
    MAE    = round(mae, 2),
    MAPE   = round(mape, 2),
    AIC    = round(aic, 2),
    BIC    = round(bic, 2),
    row.names = NULL
  )
}

#' Diagnóstico de residuos (no autocorrelación y normalidad)
#'
#' Evalúa no autocorrelación (Breusch-Godfrey en regresión lineal, Ljung-Box
#' en los demás modelos) y normalidad (Shapiro-Wilk), con p-values a 3 decimales.
#'
#' @param modelos Lista nombrada de modelos ajustados.
#' @param lag     Número de rezagos para la prueba de autocorrelación (por defecto 24).
#' @return data.frame con Modelo, columna de autocorrelación con el nombre de la prueba
#'         y Shapiro-Wilk (Valor-p).
diagnostico_residuos <- function(modelos, lag = 24) {
  nombres <- names(modelos)
  n <- length(modelos)

  es_lm  <- logical(n)
  p_auto <- numeric(n)
  p_norm <- numeric(n)

  for (i in seq_len(n)) {
    m <- modelos[[i]]
    res <- as.numeric(stats::na.omit(stats::residuals(m)))
    es_lm[i] <- inherits(m, "lm")

    if (es_lm[i]) {
      p_auto[i] <- lmtest::bgtest(m, order = lag)$p.value
    } else {
      fitdf <- if (inherits(m, "Arima")) sum(m$arma[1:4]) else 0
      p_auto[i] <- stats::Box.test(res, lag = lag, type = "Ljung-Box", fitdf = fitdf)$p.value
    }

    p_norm[i] <- stats::shapiro.test(res)$p.value
  }

  col_auto <- if (all(es_lm)) {
    "Breusch-Godfrey (Valor-p)"
  } else if (!any(es_lm)) {
    "Ljung-Box (Valor-p)"
  } else {
    "Autocorrelación (Valor-p)"
  }

  out <- data.frame(
    Modelo = nombres,
    p_auto = sprintf("%.3f", p_auto),
    p_norm = sprintf("%.3f", p_norm),
    check.names = FALSE,
    row.names = NULL
  )
  names(out) <- c("Modelo", col_auto, "Shapiro-Wilk (Valor-p)")
  out
}

#' Ejecuta checkresiduals() y Shapiro-Wilk para cada modelo de una lista
#'
#' @param modelos Lista nombrada de modelos ajustados.
#' @param lag     Número de rezagos para checkresiduals (por defecto 24).
verificar_supuestos_modelos <- function(modelos, lag = 24) {
  for (nombre in names(modelos)) {
    cat("\n===", nombre, "===\n")
    m <- modelos[[nombre]]
    forecast::checkresiduals(m, lag = lag, plot = FALSE)
    res <- as.numeric(stats::na.omit(stats::residuals(m)))
    print(stats::shapiro.test(res))
  }
}

#' Gráfico de residuos en el tiempo con el tema del proyecto
#'
#' @param modelo   Modelo ajustado del cual extraer residuos.
#' @param titulo_y Etiqueta del eje y.
#' @return Objeto ggplot.
grafico_residuos_tiempo <- function(modelo, titulo_y = "Residuos") {
  res_ts <- stats::na.omit(stats::residuals(modelo))
  df_res <- data.frame(
    tiempo  = as.numeric(stats::time(res_ts)),
    residuo = as.numeric(res_ts)
  )

  ggplot(df_res, aes(x = tiempo, y = residuo)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50", linewidth = 0.4) +
    tema_graficos(
      titulo_x   = "Año",
      titulo_y   = titulo_y,
      usar_linea = TRUE,
      fuente     = NULL
    )
}

#' Gráfico de cuantiles normales (Q-Q plot) de residuos con el tema del proyecto
#'
#' @param modelo Modelo ajustado del cual extraer residuos.
#' @return Objeto ggplot.
grafico_qq_residuos <- function(modelo) {
  df_res <- data.frame(
    residuo = as.numeric(stats::na.omit(stats::residuals(modelo)))
  )

  ggplot(df_res, aes(sample = residuo)) +
    stat_qq(color = "#4682B4", alpha = 0.7, size = 1.1) +
    stat_qq_line(color = "#1A365D", linewidth = 0.6) +
    tema_graficos(
      titulo_x   = "Cuantiles teóricos",
      titulo_y   = "Cuantiles muestrales",
      usar_linea = FALSE,
      fuente     = NULL
    )
}
