#' Test de Kruskal-Wallis para comparar una variable cuantitativa entre grupos
#'
#' Realiza el test no paramétrico de Kruskal-Wallis para comparar una
#' variable numérica entre más de 2 categorías de una variable cualitativa.
#'
#' @param x Vector numérico con la variable a comparar.
#' @param grupo Vector (factor, character o numérico) con 2 o más
#'   categorías. Debe tener la misma longitud que \code{x}.
#' @param na.rm Lógico. Si es TRUE (por defecto), se eliminan los casos
#'   con NA en \code{x} o \code{grupo}.
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 4).
#'
#' @return Un objeto de clase "kruskal_test_be" con los estadísticos
#'   descriptivos de cada grupo, y el estadístico H (Chi-cuadrado), los
#'   grados de libertad y el p-valor del test.
#' @export
#'
#' @examples
#' set.seed(123)
#' grupo <- rep(c("A", "B", "C"), each = 25)
#' x <- c(rexp(25, 1), rexp(25, 0.5), rexp(25, 0.2))
#' kruskal_test(x, grupo)
kruskal_test <- function(x, grupo, na.rm = TRUE, redondeo = 4) {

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

  # --- Ejecutar el test de Kruskal-Wallis ---
  test <- stats::kruskal.test(x, grupo)
  estadistico <- as.numeric(test$statistic)
  gl <- as.numeric(test$parameter)
  p_valor <- test$p.value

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
    descriptivos = descriptivos,
    estadistico = estadistico,
    gl = gl,
    p_valor = p_valor,
    redondeo = redondeo
  )

  class(resultado) <- "kruskal_test_be"
  return(resultado)
}

#' @export
print.kruskal_test_be <- function(x, ...) {

  r <- x$redondeo

  cat("Test de Kruskal-Wallis: '", x$variable, "' entre grupos de '",
      x$variable_grupo, "'\n", sep = "")
  cat("--------------------------------------------------\n")

  cat("Descriptivos:\n")
  print.data.frame(x$descriptivos, row.names = FALSE)
  cat("\n")

  cat("H =", round(x$estadistico, r),
      ", gl =", round(x$gl, 2),
      ", p-valor =", format.pval(x$p_valor, digits = 4), "\n")
}
