#' ANOVA de un factor para comparar una variable cuantitativa entre grupos
#'
#' Realiza el ANOVA de un factor para comparar la media de una variable
#' numérica entre más de 2 categorías de una variable cualitativa. Si las
#' varianzas no son homogéneas se puede aplicar la corrección de Welch.
#'
#' @param x Vector numérico con la variable a comparar.
#' @param grupo Vector (factor, character o numérico) con 2 o más
#'   categorías. Debe tener la misma longitud que \code{x}.
#' @param welch Lógico (por defecto FALSE). Si es FALSE (por defecto), se
#'   asume homogeneidad de varianzas (ANOVA clásico). Si es TRUE, se
#'   aplica la corrección de Welch para varianzas distintas.
#' @param na.rm Lógico. Si es TRUE (por defecto), se eliminan los casos
#'   con NA en \code{x} o \code{grupo}.
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 4).
#'
#' @return Un objeto de clase "anova_test_be" con los estadísticos
#'   descriptivos de cada grupo, y el valor de F, los grados de libertad
#'   y el p-valor del test.
#' @export
#'
#' @examples
#' set.seed(123)
#' grupo <- rep(c("A", "B", "C"), each = 25)
#' x <- c(rnorm(25, 10, 2), rnorm(25, 12, 2), rnorm(25, 11, 2))
#'
#' # ANOVA clasico (varianzas iguales)
#' anova_test(x, grupo)
#'
#' # Con correccion de Welch (varianzas distintas)
#' anova_test(x, grupo, welch = TRUE)
anova_test <- function(x, grupo, welch = FALSE, na.rm = TRUE, redondeo = 4) {

  nombre_x <- deparse(substitute(x))
  nombre_grupo <- deparse(substitute(grupo))
  if (nchar(nombre_x) > 30) nombre_x <- "x"
  if (nchar(nombre_grupo) > 30) nombre_grupo <- "grupo"

  if (length(x) != length(grupo)) {
    stop("'x' y 'grupo' deben tener la misma longitud.")
  }

  if (na.rm) {
    completos <- !is.na(x) & !is.na(grupo)
    x <- x[completos]
    grupo <- grupo[completos]
  }

  grupo <- droplevels(as.factor(grupo))
  niveles <- levels(grupo)

  if (length(niveles) < 2) {
    stop("'grupo' debe tener al menos 2 categorias con datos.")
  }

  # --- Ejecutar el ANOVA ---
  if (welch) {
    test <- stats::oneway.test(x ~ grupo, var.equal = FALSE)
    estadistico <- as.numeric(test$statistic)
    gl1 <- as.numeric(test$parameter[1])
    gl2 <- as.numeric(test$parameter[2])
    p_valor <- test$p.value
  } else {
    modelo <- stats::aov(x ~ grupo)
    resumen <- summary(modelo)[[1]]
    estadistico <- resumen[["F value"]][1]
    gl1 <- resumen[["Df"]][1]
    gl2 <- resumen[["Df"]][2]
    p_valor <- resumen[["Pr(>F)"]][1]
  }

  # --- Descriptivos por grupo ---
  calcular_desc <- function(v) {
    c(n = length(v), media = mean(v),
      de = if (length(v) > 1) stats::sd(v) else NA,
      mediana = stats::median(v),
      p25 = as.numeric(stats::quantile(v, 0.25)),
      p75 = as.numeric(stats::quantile(v, 0.75)))
  }

  descriptivos <- do.call(rbind, lapply(niveles, function(nivel) {
    round(calcular_desc(x[grupo == nivel]), 2)
  }))
  descriptivos <- data.frame(grupo = niveles, descriptivos, row.names = NULL)

  resultado <- list(
    variable = nombre_x,
    variable_grupo = nombre_grupo,
    niveles = niveles,
    welch = welch,
    descriptivos = descriptivos,
    estadistico = estadistico,
    gl1 = gl1,
    gl2 = gl2,
    p_valor = p_valor,
    redondeo = redondeo
  )

  class(resultado) <- "anova_test_be"
  return(resultado)
}

#' @export
print.anova_test_be <- function(x, ...) {

  r <- x$redondeo

  cat("ANOVA de un factor: '", x$variable, "' entre grupos de '",
      x$variable_grupo, "'\n", sep = "")
  cat(if (x$welch) "Correccion de Welch (varianzas distintas)"
      else "Clasico (varianzas iguales)", "\n")
  cat("--------------------------------------------------\n")

  cat("Descriptivos:\n")
  print.data.frame(x$descriptivos, row.names = FALSE)
  cat("\n")

  cat("F =", round(x$estadistico, r),
      ", gl1 =", round(x$gl1, 2), ", gl2 =", round(x$gl2, 2),
      ", p-valor =", format.pval(x$p_valor, digits = 4), "\n")
}
