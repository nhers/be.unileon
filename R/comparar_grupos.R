#' Comparación de una variable cuantitativa entre más de 2 grupos
#'
#' Compara una variable numérica entre 3 o más categorías de una variable
#' cualitativa, seleccionando automáticamente el test más adecuado según
#' se cumplan o no sus supuestos: ANOVA de un factor (clásico, si se
#' cumple normalidad y homogeneidad de varianzas), ANOVA de Welch (si hay
#' normalidad pero no homogeneidad de varianzas), o el test no paramétrico
#' de Kruskal-Wallis (si no se cumple la normalidad).
#'
#' @param x Vector numérico con la variable a comparar.
#' @param grupo Vector (factor, character o numérico) con 2 o más
#'   categorías. Debe tener la misma longitud que \code{x}.
#' @param metodo Qué test usar: "auto" (por defecto, se decide según los
#'   supuestos), "anova" (fuerza ANOVA clásico) o "kruskal" (fuerza el
#'   test no paramétrico de Kruskal-Wallis).
#' @param alfa Nivel de significación usado para valorar la normalidad, la
#'   homogeneidad de varianzas y la conclusión final del test (por
#'   defecto 0.05).
#' @param na.rm Lógico. Si es TRUE (por defecto), se eliminan los casos
#'   con NA en \code{x} o \code{grupo}.
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 4).
#'
#' @return Un objeto de clase "comparar_grupos" con los estadísticos
#'   descriptivos de cada grupo, los resultados de las comprobaciones de
#'   normalidad y homogeneidad de varianzas, el método finalmente
#'   utilizado, el estadístico del test, los grados de libertad y el
#'   p-valor.
#' @export
#'
#' @examples
#' set.seed(123)
#' grupo <- rep(c("A", "B", "C"), each = 25)
#'
#' # Normal y homogeneo -> ANOVA clasico
#' x1 <- c(rnorm(25, 10, 2), rnorm(25, 12, 2), rnorm(25, 11, 2))
#' comparar_grupos(x1, grupo)
#'
#' # Normal pero varianzas distintas -> ANOVA de Welch
#' x2 <- c(rnorm(25, 10, 1), rnorm(25, 10, 4), rnorm(25, 10, 8))
#' comparar_grupos(x2, grupo)
#'
#' # No normal -> Kruskal-Wallis
#' x3 <- c(rexp(25, 1), rexp(25, 0.5), rexp(25, 0.2))
#' comparar_grupos(x3, grupo)
comparar_grupos <- function(x, grupo, metodo = c("auto", "anova", "kruskal"),
                            alfa = 0.05, na.rm = TRUE, redondeo = 4) {

  metodo <- match.arg(metodo)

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

  # --- 1. Descriptivos por grupo ---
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

  # --- 2. Comprobar normalidad por grupo (Shapiro-Wilk) ---
  shapiro_seguro <- function(v) {
    n <- length(v)
    if (n < 3 || n > 5000) return(NA_real_)
    stats::shapiro.test(v)$p.value
  }

  p_normalidad <- sapply(niveles, function(nivel) shapiro_seguro(x[grupo == nivel]))
  names(p_normalidad) <- niveles

  # --- 3. Comprobar homogeneidad de varianzas (Levene, centro = mediana) ---
  centros <- tapply(x, grupo, stats::median)
  z <- abs(x - centros[as.character(grupo)])
  modelo_levene <- stats::aov(z ~ grupo)
  resumen_levene <- summary(modelo_levene)[[1]]
  p_levene <- resumen_levene[["Pr(>F)"]][1]

  # --- 4. Decidir metodo si es "auto" ---
  todas_normales <- all(!is.na(p_normalidad) & p_normalidad >= alfa)
  varianzas_homogeneas <- !is.na(p_levene) && p_levene >= alfa

  if (metodo == "auto") {
    if (!todas_normales) {
      metodo_usado <- "kruskal"
    } else if (varianzas_homogeneas) {
      metodo_usado <- "anova"
    } else {
      metodo_usado <- "welch"
    }
  } else if (metodo == "anova") {
    metodo_usado <- if (varianzas_homogeneas) "anova" else "welch"
  } else {
    metodo_usado <- "kruskal"
  }

  # --- 5. Ejecutar el test elegido ---
  if (metodo_usado == "anova") {

    modelo <- stats::aov(x ~ grupo)
    resumen <- summary(modelo)[[1]]
    estadistico <- resumen[["F value"]][1]
    gl1 <- resumen[["Df"]][1]
    gl2 <- resumen[["Df"]][2]
    p_valor <- resumen[["Pr(>F)"]][1]

  } else if (metodo_usado == "welch") {

    test <- stats::oneway.test(x ~ grupo, var.equal = FALSE)
    estadistico <- as.numeric(test$statistic)
    gl1 <- as.numeric(test$parameter[1])
    gl2 <- as.numeric(test$parameter[2])
    p_valor <- test$p.value

  } else {

    test <- stats::kruskal.test(x, grupo)
    estadistico <- as.numeric(test$statistic)
    gl1 <- as.numeric(test$parameter)
    gl2 <- NA_real_
    p_valor <- test$p.value
  }

  resultado <- list(
    variable = nombre_x,
    variable_grupo = nombre_grupo,
    niveles = niveles,
    descriptivos = descriptivos,
    p_normalidad = p_normalidad,
    p_levene = p_levene,
    metodo = metodo,
    metodo_usado = metodo_usado,
    estadistico = estadistico,
    gl1 = gl1,
    gl2 = gl2,
    p_valor = p_valor,
    alfa = alfa,
    redondeo = redondeo
  )

  class(resultado) <- "comparar_grupos"
  return(resultado)
}

#' @export
print.comparar_grupos <- function(x, ...) {

  r <- x$redondeo

  cat("Comparacion de '", x$variable, "' entre grupos de '",
      x$variable_grupo, "'\n", sep = "")
  cat("--------------------------------------------------\n")

  cat("Descriptivos:\n")
  print.data.frame(x$descriptivos, row.names = FALSE)
  cat("\n")

  cat("Comprobacion de supuestos:\n")
  for (nivel in x$niveles) {
    cat(" - Normalidad", nivel, "(Shapiro-Wilk): p =",
        format.pval(x$p_normalidad[nivel], digits = 4), "\n")
  }
  cat(" - Homogeneidad de varianzas (Levene): p =",
      format.pval(x$p_levene, digits = 4), "\n")

  cat("\n")
  nombre_test <- switch(x$metodo_usado,
                        anova = "ANOVA de un factor (clasico)",
                        welch = "ANOVA de Welch (varianzas distintas)",
                        kruskal = "Kruskal-Wallis"
  )

  if (x$metodo == "auto") {
    cat("Test utilizado (seleccionado automaticamente):", nombre_test, "\n")
  } else {
    cat("Test utilizado:", nombre_test, "\n")
  }

  if (!is.na(x$gl2)) {
    cat("Estadistico =", round(x$estadistico, r),
        ", gl1 =", round(x$gl1, 2), ", gl2 =", round(x$gl2, 2),
        ", p-valor =", format.pval(x$p_valor, digits = 4), "\n")
  } else {
    cat("Estadistico =", round(x$estadistico, r),
        ", gl =", round(x$gl1, 2),
        ", p-valor =", format.pval(x$p_valor, digits = 4), "\n")
  }

  conclusion <- if (x$p_valor < x$alfa) {
    "Se rechaza la hipotesis nula: hay diferencias significativas entre al menos dos grupos."
  } else {
    "No se rechaza la hipotesis nula: no hay evidencia de diferencias significativas."
  }
  cat("\n", conclusion, "\n", sep = "")
}
