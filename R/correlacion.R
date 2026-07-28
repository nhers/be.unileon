#' Correlación entre dos variables cuantitativas
#'
#' Calcula el coeficiente de correlación entre dos variables numéricas
#' (Pearson por defecto, o Spearman/Kendall), junto con su p-valor y, si
#' procede, su intervalo de confianza.
#'
#' @param x Vector numérico con la primera variable.
#' @param y Vector numérico con la segunda variable. Debe tener la misma
#'   longitud que \code{x}.
#' @param metodo Método de correlación: "pearson" (por defecto, mide
#'   relación lineal, requiere normalidad para el p-valor exacto),
#'   "spearman" (basado en rangos, no requiere normalidad ni relación
#'   lineal) o "kendall" (basado en rangos, mas robusto con muestras
#'   pequeñas o muchos empates).
#' @param confianza Nivel de confianza para el intervalo (por defecto
#'   0.95). Se calcula de forma exacta con Pearson, y de forma
#'   aproximada (transformacion de Fisher) con Spearman. Con Kendall no
#'   se calcula, ya que no existe un metodo estandar sencillo.
#' @param na.rm Lógico. Si es TRUE (por defecto), se eliminan (de forma
#'   conjunta) los casos con NA en \code{x} o \code{y}.
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 4).
#'
#' @return Un objeto de clase "correlacion_be" con el coeficiente de
#'   correlación, su intervalo de confianza (si procede), el estadístico
#'   del test, el p-valor y una interpretación orientativa de la fuerza
#'   de la relación.
#' @export
#'
#' @examples
#' set.seed(123)
#' peso <- rnorm(50, 70, 10)
#' talla <- peso * 0.02 + rnorm(50, 1, 0.3)
#'
#' # Pearson (por defecto)
#' correlacion(peso, talla)
#'
#' # Spearman
#' correlacion(peso, talla, metodo = "spearman")
#'
#' # Kendall
#' correlacion(peso, talla, metodo = "kendall")
correlacion <- function(x, y, metodo = c("pearson", "spearman", "kendall"),
                        confianza = 0.95, na.rm = TRUE, redondeo = 4) {

  metodo <- match.arg(metodo)

  nombre_x <- deparse(substitute(x))
  nombre_y <- deparse(substitute(y))
  if (nchar(nombre_x) > 30) nombre_x <- "x"
  if (nchar(nombre_y) > 30) nombre_y <- "y"

  if (length(x) != length(y)) {
    stop("'x' e 'y' deben tener la misma longitud.")
  }

  if (!is.numeric(x) || !is.numeric(y)) {
    stop("'x' e 'y' deben ser variables numericas.")
  }

  if (confianza <= 0 || confianza >= 1) {
    stop("El nivel de confianza debe estar entre 0 y 1 (ej. 0.95).")
  }

  if (na.rm) {
    completos <- !is.na(x) & !is.na(y)
    x <- x[completos]
    y <- y[completos]
  }

  n <- length(x)
  if (n < 4) {
    stop("Se necesitan al menos 4 observaciones completas para calcular ",
         "la correlacion.")
  }

  # --- 1. Calcular el test de correlacion ---
  test <- suppressWarnings(stats::cor.test(x, y, method = metodo))
  estimacion <- as.numeric(test$estimate)
  p_valor <- test$p.value

  estadistico <- if (!is.null(test$statistic)) as.numeric(test$statistic) else NA_real_
  nombre_estadistico <- if (metodo == "pearson") "t" else if (metodo == "kendall") "z" else "S"

  # --- 2. Intervalo de confianza (exacto en Pearson, aproximado en Spearman) ---
  ic_inferior <- NA_real_
  ic_superior <- NA_real_
  nota_ic <- ""

  if (metodo == "pearson") {

    ic_inferior <- test$conf.int[1]
    ic_superior <- test$conf.int[2]

  } else if (metodo == "spearman") {

    # Aproximacion via transformacion z de Fisher sobre rho
    z_fisher <- atanh(estimacion)
    se <- 1 / sqrt(n - 3)
    z_critico <- stats::qnorm(1 - (1 - confianza) / 2)
    ic_inferior <- tanh(z_fisher - z_critico * se)
    ic_superior <- tanh(z_fisher + z_critico * se)
    nota_ic <- "IC aproximado (transformacion de Fisher)"

  } else {
    nota_ic <- "IC no calculado para Kendall"
  }

  # --- 3. Interpretacion orientativa de la fuerza de la relacion ---
  r_abs <- abs(estimacion)
  fuerza <- if (r_abs < 0.10) {
    "muy debil o nula"
  } else if (r_abs < 0.30) {
    "debil"
  } else if (r_abs < 0.50) {
    "moderada"
  } else if (r_abs < 0.70) {
    "moderada-fuerte"
  } else if (r_abs < 0.90) {
    "fuerte"
  } else {
    "muy fuerte"
  }
  sentido <- if (estimacion > 0) "positiva" else if (estimacion < 0) "negativa" else "nula"

  resultado <- list(
    variable_x = nombre_x,
    variable_y = nombre_y,
    x = x,
    y = y,
    metodo = metodo,
    n = n,
    estimacion = estimacion,
    ic_inferior = ic_inferior,
    ic_superior = ic_superior,
    confianza = confianza,
    nota_ic = nota_ic,
    estadistico = estadistico,
    nombre_estadistico = nombre_estadistico,
    p_valor = p_valor,
    fuerza = fuerza,
    sentido = sentido,
    redondeo = redondeo
  )

  class(resultado) <- "correlacion_be"
  return(resultado)
}

#' @export
print.correlacion_be <- function(x, ...) {

  r <- x$redondeo
  nombre_metodo <- switch(x$metodo,
                          pearson = "Pearson",
                          spearman = "Spearman",
                          kendall = "Kendall"
  )
  simbolo <- switch(x$metodo, pearson = "r", spearman = "rho", kendall = "tau")

  cat("Correlacion de", nombre_metodo, "entre '", x$variable_x, "' y '",
      x$variable_y, "'\n", sep = "")
  cat("--------------------------------------------------\n")
  cat("n =", x$n, "\n")
  cat(simbolo, "=", round(x$estimacion, r), "(", x$sentido, ",", x$fuerza, ")\n")

  if (!is.na(x$ic_inferior)) {
    cat("IC", x$confianza * 100, "%: [", round(x$ic_inferior, r), ",",
        round(x$ic_superior, r), "]")
    if (nzchar(x$nota_ic)) cat(" -", x$nota_ic)
    cat("\n")
  } else if (nzchar(x$nota_ic)) {
    cat(x$nota_ic, "\n")
  }

  if (!is.na(x$estadistico)) {
    cat(x$nombre_estadistico, "=", round(x$estadistico, r), ", ")
  }
  cat("p-valor =", format.pval(x$p_valor, digits = 4), "\n")
}

#' Diagrama de dispersion con recta de regresion
#'
#' Dibuja el diagrama de dispersión de las dos variables analizadas por
#' \code{\link{correlacion}}, junto con la recta de regresión lineal
#' ajustada por mínimos cuadrados, su ecuación, el R² y el coeficiente de
#' correlación ya calculado (Pearson, Spearman o Kendall, según se haya
#' indicado en \code{correlacion()}).
#'
#' @param x Un objeto de clase "correlacion_be", devuelto por
#'   \code{\link{correlacion}}.
#' @param linea Lógico (por defecto TRUE). Si es TRUE, añade la recta de
#'   regresión lineal (ajuste por mínimos cuadrados) y su ecuación. Nota:
#'   la recta es siempre la de regresión lineal clásica, aunque el
#'   coeficiente mostrado sea Spearman o Kendall (que no asumen
#'   linealidad); en esos casos, la recta es solo una referencia visual.
#' @param color_puntos Color de los puntos (por defecto "steelblue").
#' @param color_linea Color de la recta de regresión (por defecto
#'   "firebrick").
#' @param titulo Título del gráfico. Si es NULL (por defecto), se genera
#'   uno automáticamente.
#' @param xlab Etiqueta del eje X. Si es NULL (por defecto), se usa el
#'   nombre de la variable \code{x} original.
#' @param ylab Etiqueta del eje Y. Si es NULL (por defecto), se usa el
#'   nombre de la variable \code{y} original.
#' @param ... Argumentos adicionales pasados a \code{plot()}.
#'
#' @return Invisiblemente, el modelo de regresión lineal (\code{lm}) si
#'   \code{linea = TRUE}, o NULL en caso contrario. La función se usa
#'   principalmente por su efecto de dibujar el gráfico.
#' @export
#'
#' @examples
#' set.seed(123)
#' peso <- rnorm(50, 70, 10)
#' talla <- peso * 0.02 + rnorm(50, 1, 0.3)
#' resultado <- correlacion(peso, talla)
#' plot(resultado)
#' plot(resultado, titulo = "Relacion peso-talla", xlab = "Peso (kg)",
#'      ylab = "Talla (m)")
plot.correlacion_be <- function(x, linea = TRUE, color_puntos = "steelblue",
                                color_linea = "firebrick", titulo = NULL,
                                xlab = NULL, ylab = NULL, ...) {

  r <- x$redondeo

  if (is.null(xlab)) xlab <- x$variable_x
  if (is.null(ylab)) ylab <- x$variable_y

  # Filtro defensivo: por si quedara algun NA/NaN/Inf en los datos guardados
  completos <- is.finite(x$x) & is.finite(x$y)
  x_datos <- x$x[completos]
  y_datos <- x$y[completos]

  if (length(x_datos) < 2) {
    stop("No hay suficientes valores finitos en 'x' e 'y' para dibujar ",
         "el grafico. Revisa si tus variables originales tienen NA, ",
         "NaN o Inf.")
  }

  if (is.null(titulo)) {
    titulo <- paste0("Diagrama de dispersion: ", x$variable_x, " vs ", x$variable_y)
  }

  graphics::plot(x_datos, y_datos, pch = 19, col = color_puntos,
                 xlab = xlab, ylab = ylab, main = titulo, ...)

  modelo <- NULL

  if (linea) {

    modelo <- stats::lm(y_datos ~ x_datos)
    graphics::abline(modelo, col = color_linea, lwd = 2)

    intercepto <- round(stats::coef(modelo)[1], r)
    pendiente <- round(stats::coef(modelo)[2], r)
    r2 <- round(summary(modelo)$r.squared, r)

    signo <- if (intercepto >= 0) "+" else "-"
    ecuacion_texto <- paste0("y = ", pendiente, "x ", signo, " ", abs(intercepto))

    simbolo <- switch(x$metodo, pearson = "r", spearman = "rho", kendall = "tau")
    corr_texto <- paste0(simbolo, " = ", round(x$estimacion, r),
                         ", p ", format.pval(x$p_valor, digits = 3))

    etiqueta <- paste0(ecuacion_texto, "\n", "R\u00b2 = ", r2, "\n", corr_texto)

    usr <- graphics::par("usr")
    graphics::text(x = usr[1] + 0.05 * (usr[2] - usr[1]),
                   y = usr[4] - 0.05 * (usr[4] - usr[3]),
                   labels = etiqueta, adj = c(0, 1), col = color_linea)
  }

  invisible(modelo)
}
