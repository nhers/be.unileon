#' Resumen general de un data.frame
#'
#' Ofrece una vista rápida de todas las variables de un data.frame: su
#' tipo, el número de valores válidos y missings, el número de valores
#' únicos, y un breve resumen (media y desviación estándar si es numérica,
#' o la categoría más frecuente si es cualitativa).
#'
#' @param datos Un data.frame (o tibble) a resumir.
#' @param umbral_categorica Número máximo de valores únicos para que una
#'   variable numérica se trate automáticamente como cualitativa en el
#'   resumen (por defecto 5). Por ejemplo, una variable numérica 0/1 solo
#'   tiene 2 valores únicos y se describirá con su moda y %, no con media
#'   y desviación estándar. Pon \code{umbral_categorica = 0} para
#'   desactivar esta detección automática.
#' @param ordenar_por Cómo ordenar las filas del resultado: "original"
#'   (por defecto, el orden de las columnas en \code{datos}), "missing"
#'   (de mayor a menor % de NA, útil para detectar problemas de calidad
#'   de datos primero) o "alfabetico" (por nombre de variable).
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 2).
#'
#' @return Un data.frame (de clase "resumen_datos") con una fila por cada
#'   variable de \code{datos}, con las columnas: variable, tipo, n, n_na,
#'   pct_na, unicos y resumen.
#' @export
#'
#' @examples
#' set.seed(123)
#' datos <- data.frame(
#'   edad = c(rnorm(48, 40, 12), NA, NA),
#'   sexo = sample(c("Hombre", "Mujer"), 50, replace = TRUE),
#'   fuma = sample(c("Si", "No", NA), 50, replace = TRUE,
#'                 prob = c(0.3, 0.65, 0.05))
#' )
#' resumen_datos(datos)
#' # Variable numerica 0/1 detectada automaticamente como categorica
#' datos$hta <- sample(c(0, 1), 50, replace = TRUE)
#' resumen_datos(datos)
#'
#' # Ver primero las variables con mas missing
#' resumen_datos(datos, ordenar_por = "missing")
resumen_datos <- function(datos, umbral_categorica = 5,
                          ordenar_por = c("original", "missing", "alfabetico"),
                          redondeo = 2) {

  ordenar_por <- match.arg(ordenar_por)

  if (!is.data.frame(datos)) {
    stop("'datos' debe ser un data.frame.")
  }

  if (ncol(datos) == 0) {
    stop("El data.frame no tiene ninguna columna.")
  }

  n_filas <- nrow(datos)

  variable <- character(0)
  tipo <- character(0)
  n_validos <- integer(0)
  n_missing <- integer(0)
  pct_missing <- numeric(0)
  n_unicos <- integer(0)
  resumen <- character(0)

  for (nombre_col in colnames(datos)) {

    v <- datos[[nombre_col]]

    tipo_v <- if (is.numeric(v)) {
      "numerica"
    } else if (is.logical(v)) {
      "logica"
    } else if (is.factor(v)) {
      "factor"
    } else if (is.character(v)) {
      "character"
    } else {
      class(v)[1]
    }

    n_na <- sum(is.na(v))
    n_val <- n_filas - n_na
    pct_na <- round((n_na / n_filas) * 100, redondeo)
    v_validos <- v[!is.na(v)]
    n_unic <- length(unique(v_validos))

    # Una variable numerica con pocos valores unicos se trata como categorica
    es_categorica_num <- is.numeric(v) && n_unic > 0 &&
      n_unic <= umbral_categorica

    if (es_categorica_num) {
      tipo_v <- paste0(tipo_v, " (categ.)")
    }

    if (length(v_validos) == 0) {

      texto_resumen <- "Sin datos validos"

    } else if (is.numeric(v) && !es_categorica_num) {

      media <- round(mean(v_validos), redondeo)
      de <- if (length(v_validos) > 1) round(stats::sd(v_validos), redondeo) else NA
      minimo <- round(min(v_validos), redondeo)
      maximo <- round(max(v_validos), redondeo)
      texto_resumen <- paste0("Media=", media, ", DE=", de,
                              " [", minimo, ", ", maximo, "]")

    } else {

      tabla <- sort(table(v_validos), decreasing = TRUE)
      categoria_top <- names(tabla)[1]
      pct_top <- round((as.numeric(tabla[1]) / length(v_validos)) * 100, redondeo)
      texto_resumen <- paste0("Moda=", categoria_top, " (", pct_top, "%)")
    }

    variable <- c(variable, nombre_col)
    tipo <- c(tipo, tipo_v)
    n_validos <- c(n_validos, n_val)
    n_missing <- c(n_missing, n_na)
    pct_missing <- c(pct_missing, pct_na)
    n_unicos <- c(n_unicos, n_unic)
    resumen <- c(resumen, texto_resumen)
  }

  resultado <- data.frame(
    variable = variable,
    tipo = tipo,
    n = n_validos,
    n_na = n_missing,
    pct_na = pct_missing,
    unicos = n_unicos,
    resumen = resumen,
    stringsAsFactors = FALSE
  )

  if (ordenar_por == "missing") {
    resultado <- resultado[order(-resultado$pct_na), ]
  } else if (ordenar_por == "alfabetico") {
    resultado <- resultado[order(resultado$variable), ]
  }
  rownames(resultado) <- NULL

  attr(resultado, "n_filas") <- n_filas
  attr(resultado, "n_columnas") <- ncol(datos)

  class(resultado) <- c("resumen_datos", "data.frame")
  return(resultado)
}

#' @export
print.resumen_datos <- function(x, ...) {
  cat("Resumen del data.frame\n")
  cat(attr(x, "n_filas"), "filas x", attr(x, "n_columnas"), "variables\n")
  cat("--------------------------------------------\n")
  print.data.frame(x, row.names = FALSE)
}
