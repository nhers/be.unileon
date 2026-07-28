#' Test t de Student para comparar una variable cuantitativa entre 2 grupos
#'
#' Realiza el test t de Student para comparar la media de una variable
#' numérica entre dos categorías de una variable cualitativa. Si las
#' varianzas no son homogéneas se puede aplicar la corrección de Welch.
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
#' @param welch Lógico (por defecto FALSE). Si es FALSE (por defecto), se
#'   asume homogeneidad de varianzas (test t clásico). Si es TRUE, se
#'   aplica la corrección de Welch para varianzas distintas. No tiene
#'   efecto si \code{pareado = TRUE}.
#' @param na.rm Lógico. Si es TRUE (por defecto) y los datos NO son
#'   pareados, se eliminan los casos con NA en \code{x} o \code{grupo}. Si
#'   son pareados, revisa que no haya NA de antemano (no se recomienda
#'   eliminarlos automáticamente, ya que rompería el emparejamiento).
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 4).
#'
#' @return Un objeto de clase "t_test_be" con los estadísticos
#'   descriptivos de cada grupo, y el valor de t, los grados de libertad
#'   y el p-valor del test.
#' @export
#'
#' @examples
#' set.seed(123)
#' grupo <- rep(c("Control", "Tratamiento"), each = 30)
#' x <- c(rnorm(30, 10, 2), rnorm(30, 12, 2))
#'
#' # Test t clasico (varianzas iguales), grupos independientes
#' t_test(x, grupo)
#'
#' # Con correccion de Welch (varianzas distintas)
#' t_test(x, grupo, welch = TRUE)
#'
#' # Datos pareados
#' antes <- rnorm(20, 70, 8)
#' despues <- antes + rnorm(20, 2, 3)
#' datos_pareados <- data.frame(
#'   valor = c(antes, despues),
#'   momento = rep(c("Antes", "Despues"), each = 20)
#' )
#' t_test(datos_pareados$valor, datos_pareados$momento, pareado = TRUE)
t_test <- function(x, grupo, pareado = FALSE, welch = FALSE,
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

  # --- Ejecutar el test t ---
  if (pareado) {
    test <- stats::t.test(x1, x2, paired = TRUE)
  } else {
    test <- stats::t.test(x1, x2, paired = FALSE, var.equal = !welch)
  }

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
    welch = welch,
    descriptivos = descriptivos,
    estadistico = estadistico,
    gl = gl,
    p_valor = p_valor,
    redondeo = redondeo
  )

  class(resultado) <- "t_test_be"
  return(resultado)
}

#' @export
print.t_test_be <- function(x, ...) {

  r <- x$redondeo

  cat("Test t de Student: '", x$variable, "' entre grupos de '",
      x$variable_grupo, "'\n", sep = "")
  cat("Datos", if (x$pareado) "pareados" else "independientes",
      if (!x$pareado && x$welch) "(correccion de Welch)"
      else if (!x$pareado) "(varianzas iguales)" else "",
      "\n")
  cat("--------------------------------------------------\n")

  cat("Descriptivos:\n")
  print.data.frame(x$descriptivos, row.names = FALSE)
  cat("\n")

  cat("t =", round(x$estadistico, r),
      ", gl =", round(x$gl, 2),
      ", p-valor =", format.pval(x$p_valor, digits = 4), "\n")
}
