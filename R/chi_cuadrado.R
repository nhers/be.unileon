#' Prueba de Chi-cuadrado de independencia
#'
#' Realiza la prueba de Chi-cuadrado de independencia entre dos variables
#' cualitativas. Si la tabla de contingencia resultante es 2x2 (es decir,
#' ambas variables son dicotómicas), calcula además el Odds Ratio (OR) y
#' su intervalo de confianza.
#'
#' @param x Vector con la primera variable cualitativa.
#' @param y Vector con la segunda variable cualitativa. Debe tener la
#'   misma longitud que \code{x}.
#' @param correccion Lógico (por defecto TRUE). Si es TRUE, aplica la
#'   corrección de continuidad de Yates (recomendable en tablas 2x2 con
#'   muestras pequeñas).
#' @param confianza Nivel de confianza para el intervalo del OR, si
#'   procede (por defecto 0.95).
#' @param pct_tabla Qué frecuencia relativa mostrar junto a la n en la
#'   tabla de contingencia impresa: "fila" (por defecto, % dentro de
#'   cada categoría de \code{x}), "columna" (% dentro de cada categoría
#'   de \code{y}) o "total" (% sobre el total general).
#' @param na.rm Lógico. Si es TRUE (por defecto), se eliminan los casos
#'   con NA en \code{x} o \code{y} antes de construir la tabla.
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 2).
#'
#' @return Un objeto de clase "chi_cuadrado" con la tabla de contingencia,
#'   el estadístico Chi-cuadrado, los grados de libertad, el p-valor, un
#'   aviso si alguna frecuencia esperada es menor que 5, y (si la tabla es
#'   2x2) el Odds Ratio con su intervalo de confianza.
#' @export
#'
#' @examples
#' set.seed(123)
#' fuma <- sample(c("Si", "No"), 200, replace = TRUE, prob = c(0.35, 0.65))
#' hta <- sample(c("Si", "No"), 200, replace = TRUE, prob = c(0.4, 0.6))
#' chi_cuadrado(fuma, hta)
#'
#' # Con una variable de más de dos categorias (no calcula OR)
#' diagnostico <- sample(c("Leve", "Moderado", "Grave"), 200, replace = TRUE)
#' chi_cuadrado(diagnostico, hta)
chi_cuadrado <- function(x, y, correccion = TRUE, confianza = 0.95,
                         pct_tabla = c("fila", "columna", "total"),
                         na.rm = TRUE, redondeo = 2) {

  pct_tabla <- match.arg(pct_tabla)

  nombre_x <- deparse(substitute(x))
  nombre_y <- deparse(substitute(y))
  if (nchar(nombre_x) > 30) nombre_x <- "x"
  if (nchar(nombre_y) > 30) nombre_y <- "y"

  if (length(x) != length(y)) {
    stop("'x' e 'y' deben tener la misma longitud.")
  }

  if (confianza <= 0 || confianza >= 1) {
    stop("El nivel de confianza debe estar entre 0 y 1 (ej. 0.95).")
  }

  # --- 1. Eliminar NA de forma conjunta ---
  if (na.rm) {
    completos <- !is.na(x) & !is.na(y)
    x <- x[completos]
    y <- y[completos]
  }

  if (length(x) == 0) {
    stop("No quedan datos validos tras eliminar los NA.")
  }

  x <- as.factor(x)
  y <- as.factor(y)

  tabla <- table(x, y)

  if (any(dim(tabla) < 2)) {
    stop("Alguna de las variables tiene menos de 2 categorias con datos; ",
         "no se puede calcular la prueba de Chi-cuadrado.")
  }

  # --- 2. Prueba de Chi-cuadrado ---
  test <- suppressWarnings(stats::chisq.test(tabla, correct = correccion))
  esperadas_bajas <- any(test$expected < 5)

  resultado <- list(
    variable_x = nombre_x,
    variable_y = nombre_y,
    tabla = tabla,
    estadistico = as.numeric(test$statistic),
    gl = as.numeric(test$parameter),
    p_valor = test$p.value,
    correccion_yates = correccion,
    esperadas_bajas = esperadas_bajas,
    redondeo = redondeo,
    pct_tabla = pct_tabla,
    or = NULL
  )

  # --- 3. Si la tabla es 2x2, calcular el Odds Ratio y su IC ---
  if (nrow(tabla) == 2 && ncol(tabla) == 2) {

    a <- tabla[1, 1]
    b <- tabla[1, 2]
    c <- tabla[2, 1]
    d <- tabla[2, 2]

    if (a == 0 || b == 0 || c == 0 || d == 0) {

      warning("Alguna celda de la tabla 2x2 tiene un 0; el OR y su IC ",
              "no se pueden calcular de forma fiable (se ha usado la ",
              "correccion de Haldane-Anscombe, sumando 0.5 a cada celda).")
      a <- a + 0.5; b <- b + 0.5; c <- c + 0.5; d <- d + 0.5
    }

    or <- (a * d) / (b * c)
    log_or <- log(or)
    se_log_or <- sqrt(1 / a + 1 / b + 1 / c + 1 / d)
    z <- stats::qnorm(1 - (1 - confianza) / 2)

    resultado$or <- or
    resultado$or_li <- exp(log_or - z * se_log_or)
    resultado$or_ls <- exp(log_or + z * se_log_or)
    resultado$or_confianza <- confianza
  }

  class(resultado) <- "chi_cuadrado"
  return(resultado)
}

#' @export
print.chi_cuadrado <- function(x, ...) {

  r <- x$redondeo

  cat("Prueba de Chi-cuadrado:", x$variable_x, "x", x$variable_y, "\n")
  cat("--------------------------------------------\n")

  # Tabla con n y frecuencia relativa (fila, columna o total), con margenes
  n_mat <- as.matrix(x$tabla)
  n_mat <- cbind(n_mat, Total = rowSums(n_mat))
  n_mat <- rbind(n_mat, Total = colSums(n_mat))

  pct_mat <- switch(x$pct_tabla,
                    fila = round(sweep(n_mat, 1, n_mat[, "Total"], "/") * 100, r),
                    columna = round(sweep(n_mat, 2, n_mat["Total", ], "/") * 100, r),
                    total = round(n_mat / sum(x$tabla) * 100, r)
  )

  tabla_texto <- matrix(
    paste0(n_mat, " (", format(pct_mat, nsmall = r), "%)"),
    nrow = nrow(n_mat),
    dimnames = dimnames(n_mat)
  )

  print(as.data.frame.matrix(tabla_texto))
  cat("(n (%", x$pct_tabla, "))\n\n", sep = "")

  cat("Chi-cuadrado =", round(x$estadistico, r),
      "| gl =", x$gl,
      "| p-valor =", format.pval(x$p_valor, digits = 4), "\n")

  if (x$correccion_yates) {
    cat("(con correccion de continuidad de Yates)\n")
  }

  if (x$esperadas_bajas) {
    cat("Aviso: alguna frecuencia esperada es menor que 5; ",
        "considera usar el test exacto de Fisher.\n", sep = "")
  }

  if (!is.null(x$or)) {
    cat("\nOdds Ratio (OR) =", round(x$or, r), "\n")
    cat("IC", x$or_confianza * 100, "%: [",
        round(x$or_li, r), ",", round(x$or_ls, r), "]\n")
  }
}
