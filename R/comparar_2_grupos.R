#' Comparación de una variable cuantitativa entre 2 grupos
#'
#' Compara una variable numérica entre dos categorías de una variable
#' cualitativa, seleccionando automáticamente el test más adecuado según
#' se cumplan o no sus supuestos: t de Student (con o sin corrección de
#' Welch, según homogeneidad de varianzas) si se cumple la normalidad, o
#' el test no paramétrico de Wilcoxon en caso contrario. Permite indicar
#' si los datos son pareados o independientes, y también forzar el
#' método deseado.
#'
#' @param x Vector numérico con la variable a comparar.
#' @param grupo Vector (factor, character o numérico) con exactamente 2
#'   categorías. Debe tener la misma longitud que \code{x}.
#' @param pareado Lógico (por defecto FALSE). Si es TRUE, indica que los
#'   datos son pareados (mismos sujetos medidos en ambas condiciones). En
#'   ese caso, \code{x} y \code{grupo} deben estar ordenados de forma que
#'   la observación i-ésima de cada grupo corresponda al mismo sujeto, y
#'   ambos grupos deben tener el mismo número de observaciones.
#' @param metodo Qué test usar: "auto" (por defecto, se decide según los
#'   supuestos), "t" (fuerza el test de Student) o "wilcoxon" (fuerza el
#'   test no paramétrico de Wilcoxon).
#' @param alfa Nivel de significación usado para valorar la normalidad y
#'   la homogeneidad de varianzas, y para la conclusión final del test
#'   (por defecto 0.05).
#' @param na.rm Lógico. Si es TRUE (por defecto) y los datos NO son
#'   pareados, se eliminan los casos con NA en \code{x} o \code{grupo}. Si
#'   son pareados, revisa que no haya NA de antemano (no se recomienda
#'   eliminarlos automáticamente, ya que rompería el emparejamiento).
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 2 para los descriptivos y 4 para los p-valores).
#'
#' @return Un objeto de clase "comparar_2_grupos" con los estadísticos
#'   descriptivos de cada grupo, los resultados de las comprobaciones de
#'   normalidad (y de homogeneidad de varianzas si procede), el método
#'   finalmente utilizado, el estadístico del test, los grados de
#'   libertad (si aplica) y el p-valor.
#' @export
#'
#' @examples
#' set.seed(123)
#' # Datos independientes, normales, varianzas similares -> t-test
#' grupo <- rep(c("Control", "Tratamiento"), each = 30)
#' x <- c(rnorm(30, 10, 2), rnorm(30, 12, 2))
#' comparar_2_grupos(x, grupo)
#'
#' # Datos independientes, no normales -> Wilcoxon
#' x2 <- c(rexp(30, 1), rexp(30, 0.5))
#' comparar_2_grupos(x2, grupo)
#'
#' # Datos pareados (mismo orden de sujetos en ambos grupos)
#' antes <- rnorm(20, 70, 8)
#' despues <- antes + rnorm(20, 2, 3)
#' datos_pareados <- data.frame(
#'   valor = c(antes, despues),
#'   momento = rep(c("Antes", "Despues"), each = 20)
#' )
#' comparar_2_grupos(datos_pareados$valor, datos_pareados$momento, pareado = TRUE)
#'
#' # Forzar un metodo concreto
#' comparar_2_grupos(x, grupo, metodo = "wilcoxon")
comparar_2_grupos <- function(x, grupo, pareado = FALSE,
                              metodo = c("auto", "t", "wilcoxon"),
                              alfa = 0.05, na.rm = TRUE, redondeo = 4) {

  metodo <- match.arg(metodo)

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

  # --- Funcion auxiliar: Shapiro-Wilk seguro (NA si no aplicable) ---
  shapiro_seguro <- function(v) {
    n <- length(v)
    if (n < 3 || n > 5000) return(NA_real_)
    stats::shapiro.test(v)$p.value
  }

  # --- 1. Comprobar normalidad ---
  if (pareado) {
    diferencias <- x1 - x2
    p_normal_dif <- shapiro_seguro(diferencias)
    p_normal_x1 <- NA_real_
    p_normal_x2 <- NA_real_
  } else {
    p_normal_x1 <- shapiro_seguro(x1)
    p_normal_x2 <- shapiro_seguro(x2)
    p_normal_dif <- NA_real_
  }

  # --- 2. Decidir metodo si es "auto" ---
  if (metodo == "auto") {
    if (pareado) {
      es_normal <- !is.na(p_normal_dif) && p_normal_dif >= alfa
    } else {
      es_normal <- !is.na(p_normal_x1) && !is.na(p_normal_x2) &&
        p_normal_x1 >= alfa && p_normal_x2 >= alfa
    }
    metodo_usado <- if (es_normal) "t" else "wilcoxon"
  } else {
    metodo_usado <- metodo
  }

  # --- 3. Homogeneidad de varianzas (solo si no pareado y se usa t) ---
  p_varianzas <- NA_real_
  var_equal <- TRUE

  if (!pareado && metodo_usado == "t" && length(x1) > 1 && length(x2) > 1) {
    test_var <- stats::var.test(x1, x2)
    p_varianzas <- test_var$p.value
    var_equal <- p_varianzas >= alfa
  }

  # --- 4. Ejecutar el test elegido ---
  if (metodo_usado == "t") {

    if (pareado) {
      test <- stats::t.test(x1, x2, paired = TRUE)
    } else {
      test <- stats::t.test(x1, x2, paired = FALSE, var.equal = var_equal)
    }

    estadistico <- as.numeric(test$statistic)
    gl <- as.numeric(test$parameter)
    p_valor <- test$p.value

  } else {

    test <- suppressWarnings(
      stats::wilcox.test(x1, x2, paired = pareado)
    )
    estadistico <- as.numeric(test$statistic)
    gl <- NA_real_
    p_valor <- test$p.value
  }

  # --- 5. Descriptivos por grupo ---
  calcular_desc <- function(v) {
    c(n = length(v), media = mean(v), de = if (length(v) > 1) stats::sd(v) else NA,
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
    descriptivos = descriptivos,
    p_normal_x1 = p_normal_x1,
    p_normal_x2 = p_normal_x2,
    p_normal_dif = p_normal_dif,
    p_varianzas = p_varianzas,
    var_equal = var_equal,
    metodo = metodo,
    metodo_usado = metodo_usado,
    estadistico = estadistico,
    gl = gl,
    p_valor = p_valor,
    alfa = alfa,
    redondeo = redondeo
  )

  class(resultado) <- "comparar_2_grupos"
  return(resultado)
}

#' @export
print.comparar_2_grupos <- function(x, ...) {

  r <- x$redondeo

  cat("Comparacion de '", x$variable, "' entre grupos de '",
      x$variable_grupo, "'\n", sep = "")
  cat("Datos", if (x$pareado) "pareados" else "independientes", "\n")
  cat("--------------------------------------------------\n")

  cat("Descriptivos:\n")
  print.data.frame(x$descriptivos, row.names = FALSE)
  cat("\n")

  cat("Comprobacion de supuestos:\n")
  if (x$pareado) {
    cat(" - Normalidad de las diferencias (Shapiro-Wilk): p =",
        format.pval(x$p_normal_dif, digits = 4), "\n")
  } else {
    cat(" - Normalidad", x$niveles[1], "(Shapiro-Wilk): p =",
        format.pval(x$p_normal_x1, digits = 4), "\n")
    cat(" - Normalidad", x$niveles[2], "(Shapiro-Wilk): p =",
        format.pval(x$p_normal_x2, digits = 4), "\n")
    if (!is.na(x$p_varianzas)) {
      cat(" - Homogeneidad de varianzas (test F): p =",
          format.pval(x$p_varianzas, digits = 4),
          "->", if (x$var_equal) "varianzas iguales" else "varianzas distintas (Welch)",
          "\n")
    }
  }

  cat("\n")
  nombre_test <- if (x$metodo_usado == "t") {
    if (x$pareado) "t de Student (pareado)" else "t de Student (independiente)"
  } else {
    if (x$pareado) "Wilcoxon (rangos con signo, pareado)" else "Wilcoxon-Mann-Whitney (independiente)"
  }

  if (x$metodo == "auto") {
    cat("Test utilizado (seleccionado automaticamente):", nombre_test, "\n")
  } else {
    cat("Test utilizado (forzado por el usuario):", nombre_test, "\n")
  }

  if (!is.na(x$gl)) {
    cat("Estadistico =", round(x$estadistico, r), ", gl =", round(x$gl, 2),
        ", p-valor =", format.pval(x$p_valor, digits = 4), "\n")
  } else {
    cat("Estadistico =", round(x$estadistico, r),
        ", p-valor =", format.pval(x$p_valor, digits = 4), "\n")
  }

  conclusion <- if (x$p_valor < x$alfa) {
    "Se rechaza la hipotesis nula: hay diferencias significativas entre grupos."
  } else {
    "No se rechaza la hipotesis nula: no hay evidencia de diferencias significativas."
  }
  cat("\n", conclusion, "\n", sep = "")
}
