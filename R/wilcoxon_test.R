#' Test de Wilcoxon para comparar una variable cuantitativa entre 2 grupos
#'
#' Realiza el test no paramétrico de Wilcoxon para comparar una variable
#' numérica entre dos categorías de una variable cualitativa: el test de
#' Wilcoxon-Mann-Whitney (rangos, para grupos independientes) o el test
#' de Wilcoxon de rangos con signo (para datos pareados).
#'
#' @param x Vector numérico con la variable a comparar.
#' @param grupo Vector (factor, character o numérico) con exactamente 2
#'   categorías. Debe tener la misma longitud que \code{x}.
#' @param pareado Lógico (por defecto FALSE, es decir, grupos
#'   independientes). Si es TRUE, indica que los datos son pareados
#'   (mismos sujetos medidos en ambas condiciones); en ese caso, \code{x}
#'   y \code{grupo} deben estar ordenados de forma que la observación
#'   i-ésima de cada grupo corresponda al mismo sujeto, y ambos grupos
#'   deben tener el mismo número de observaciones.
#' @param correccion Lógico (por defecto TRUE). Si es TRUE, aplica la
#'   corrección de continuidad al calcular el p-valor con aproximación
#'   normal (recomendable cuando hay empates o \code{n} grande).
#' @param na.rm Lógico. Si es TRUE (por defecto) y los datos NO son
#'   pareados, se eliminan los casos con NA en \code{x} o \code{grupo}. Si
#'   son pareados, revisa que no haya NA de antemano (no se recomienda
#'   eliminarlos automáticamente, ya que rompería el emparejamiento).
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 4).
#'
#' @return Un objeto de clase "wilcoxon_test_be" con los estadísticos
#'   descriptivos de cada grupo, y el estadístico del test (W o V) y el
#'   p-valor.
#' @export
#'
#' @examples
#' set.seed(123)
#' grupo <- rep(c("Control", "Tratamiento"), each = 30)
#' x <- c(rexp(30, 1), rexp(30, 0.5))
#'
#' # Grupos independientes (Wilcoxon-Mann-Whitney)
#' wilcoxon_test(x, grupo)
#'
#' # Datos pareados (Wilcoxon de rangos con signo)
#' antes <- rexp(20, 0.5)
#' despues <- antes + rnorm(20, 1, 2)
#' datos_pareados <- data.frame(
#'   valor = c(antes, despues),
#'   momento = rep(c("Antes", "Despues"), each = 20)
#' )
#' wilcoxon_test(datos_pareados$valor, datos_pareados$momento, pareado = TRUE)
wilcoxon_test <- function(x, grupo, pareado = FALSE, correccion = TRUE,
                          na.rm = TRUE, redondeo = 4) {

  nombre_x <- deparse(substitute(x))
  nombre_grupo <- deparse(substitute(grupo))
  if (nchar(nombre_x) > 30) nombre_x <- "x"
  if (nchar(nombre_grupo) > 30) nombre_grupo <- "grupo"

  if (length(x) != length(grupo)) {
    stop("'x' y 'grupo' deben tener la misma longitud.")
  }

  if (!pareado && na.rm) {
    completos <- !is.na(x) & !is.na(grupo)
    x <- x[completos]
    grupo <- grupo[completos]
  }

  grupo <- droplevels(as.factor(grupo))
  niveles <- levels(grupo)

  if (length(niveles) != 2) {
    stop("'grupo' debe tener exactamente 2 categorias con datos.")
  }

  x1 <- x[grupo == niveles[1]]
  x2 <- x[grupo == niveles[2]]

  if (pareado) {
    if (length(x1) != length(x2)) {
      stop("Para datos pareados, ambos grupos deben tener el mismo ",
           "numero de observaciones (mismos sujetos, mismo orden).")
    }
    if (anyNA(x1) || anyNA(x2)) {
      stop("Hay valores NA en datos pareados: revisalos manualmente, ",
           "ya que eliminarlos automaticamente rompe el emparejamiento.")
    }
  }

  # --- Ejecutar el test de Wilcoxon ---
  test <- suppressWarnings(
    stats::wilcox.test(x1, x2, paired = pareado, correct = correccion)
  )

  estadistico <- as.numeric(test$statistic)
  p_valor <- test$p.value

  # --- Descriptivos por grupo ---
  calcular_desc <- function(v) {
    c(n = length(v), media = mean(v),
      de = if (length(v) > 1) stats::sd(v) else NA,
      mediana = stats::median(v),
      p25 = as.numeric(stats::quantile(v, 0.25)),
      p75 = as.numeric(stats::quantile(v, 0.75)))
  }

  descriptivos <- data.frame(
    grupo = niveles,
    rbind(round(calcular_desc(x1), 2), round(calcular_desc(x2), 2)),
    row.names = NULL
  )

  resultado <- list(
    variable = nombre_x,
    variable_grupo = nombre_grupo,
    niveles = niveles,
    pareado = pareado,
    correccion = correccion,
    descriptivos = descriptivos,
    estadistico = estadistico,
    p_valor = p_valor,
    redondeo = redondeo
  )

  class(resultado) <- "wilcoxon_test_be"
  return(resultado)
}

#' @export
print.wilcoxon_test_be <- function(x, ...) {

  r <- x$redondeo
  nombre_estadistico <- if (x$pareado) "V" else "W"

  cat("Test de Wilcoxon: '", x$variable, "' entre grupos de '",
      x$variable_grupo, "'\n", sep = "")
  cat("Datos", if (x$pareado) "pareados (rangos con signo)"
      else "independientes (Wilcoxon-Mann-Whitney)", "\n")
  cat("--------------------------------------------------\n")

  cat("Descriptivos:\n")
  print.data.frame(x$descriptivos, row.names = FALSE)
  cat("\n")

  cat(nombre_estadistico, "=", round(x$estadistico, r),
      ", p-valor =", format.pval(x$p_valor, digits = 4), "\n")
}
