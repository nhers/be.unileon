#' Comparaciones post-hoc entre más de 2 grupos (Tukey o Dunn)
#'
#' Realiza comparaciones múltiples por pares entre las categorías de una
#' variable cualitativa, tras un ANOVA (test de Tukey HSD) o tras un
#' Kruskal-Wallis (test de Dunn, con corrección por empates), para saber
#' entre qué grupos concretos hay diferencias significativas. Por
#' defecto, decide automáticamente cuál aplicar según se cumplan o no los
#' supuestos de normalidad y homogeneidad de varianzas.
#'
#' @param x Vector numérico con la variable a comparar.
#' @param grupo Vector (factor, character o numérico) con 3 o más
#'   categorías. Debe tener la misma longitud que \code{x}.
#' @param metodo Qué test post-hoc usar: "auto" (por defecto, se decide
#'   según los supuestos), "tukey" (fuerza el test de Tukey HSD, tras
#'   ANOVA) o "dunn" (fuerza el test de Dunn, tras Kruskal-Wallis).
#' @param ajuste Método de corrección por comparaciones múltiples para el
#'   test de Dunn: "bonferroni" (por defecto), "holm", "BH" (Benjamini-
#'   Hochberg) o "none". No se usa con Tukey, que ya incorpora su propia
#'   corrección.
#' @param alfa Nivel de significación (por defecto 0.05), usado para
#'   decidir el método en "auto" y para marcar qué comparaciones son
#'   significativas.
#' @param na.rm Lógico. Si es TRUE (por defecto), se eliminan los casos
#'   con NA en \code{x} o \code{grupo}.
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 4).
#'
#' @return Un objeto de clase "post_hoc_be" con la tabla de comparaciones
#'   por pares (diferencias, estadístico, p-valor y p-valor ajustado) y el
#'   método finalmente utilizado.
#' @export
#'
#' @examples
#' set.seed(123)
#' grupo <- rep(c("A", "B", "C"), each = 25)
#'
#' # Normal y homogeneo -> Tukey
#' x1 <- c(rnorm(25, 10, 2), rnorm(25, 15, 2), rnorm(25, 11, 2))
#' post_hoc(x1, grupo)
#'
#' # No normal -> Dunn
#' x2 <- c(rexp(25, 1), rexp(25, 0.3), rexp(25, 0.6))
#' post_hoc(x2, grupo)
#'
#' # Forzar un metodo concreto
#' post_hoc(x1, grupo, metodo = "dunn", ajuste = "holm")
post_hoc <- function(x, grupo, metodo = c("auto", "tukey", "dunn"),
                     ajuste = c("bonferroni", "holm", "BH", "none"),
                     alfa = 0.05, na.rm = TRUE, redondeo = 4) {

  metodo <- match.arg(metodo)
  ajuste <- match.arg(ajuste)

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

  if (length(niveles) < 3) {
    stop("'grupo' debe tener al menos 3 categorias con datos ",
         "(para 2 grupos, usa t_test() o wilcoxon_test()).")
  }

  # --- 1. Decidir metodo si es "auto" (misma logica que comparar_grupos) ---
  if (metodo == "auto") {

    shapiro_seguro <- function(v) {
      n <- length(v)
      if (n < 3 || n > 5000) return(NA_real_)
      stats::shapiro.test(v)$p.value
    }
    p_normalidad <- sapply(niveles, function(nivel) shapiro_seguro(x[grupo == nivel]))
    todas_normales <- all(!is.na(p_normalidad) & p_normalidad >= alfa)

    centros <- tapply(x, grupo, stats::median)
    z_lev <- abs(x - centros[as.character(grupo)])
    resumen_levene <- summary(stats::aov(z_lev ~ grupo))[[1]]
    p_levene <- resumen_levene[["Pr(>F)"]][1]
    varianzas_homogeneas <- !is.na(p_levene) && p_levene >= alfa

    metodo_usado <- if (todas_normales && varianzas_homogeneas) "tukey" else "dunn"

  } else {
    metodo_usado <- metodo
  }

  # --- 2. Ejecutar el post-hoc elegido ---
  if (metodo_usado == "tukey") {

    modelo <- stats::aov(x ~ grupo)
    tukey <- stats::TukeyHSD(modelo)$grupo

    tabla <- data.frame(
      comparacion = rownames(tukey),
      diferencia = round(tukey[, "diff"], redondeo),
      ic_inferior = round(tukey[, "lwr"], redondeo),
      ic_superior = round(tukey[, "upr"], redondeo),
      p_ajustado = round(tukey[, "p adj"], redondeo),
      stringsAsFactors = FALSE
    )
    tabla$significativo <- ifelse(tabla$p_ajustado < alfa, "Si", "No")

  } else {

    # --- Test de Dunn (manual, con correccion por empates) ---
    N <- length(x)
    rangos <- rank(x)
    rango_medio <- tapply(rangos, grupo, mean)
    n_grupo <- tapply(rangos, grupo, length)

    empates <- table(x)
    correccion_empates <- sum(empates^3 - empates)
    sigma2 <- (N * (N + 1) / 12) - (correccion_empates / (12 * (N - 1)))

    pares <- utils::combn(niveles, 2)

    filas <- lapply(seq_len(ncol(pares)), function(i) {
      g1 <- pares[1, i]
      g2 <- pares[2, i]

      diferencia_rangos <- rango_medio[g1] - rango_medio[g2]
      se <- sqrt(sigma2 * (1 / n_grupo[g1] + 1 / n_grupo[g2]))
      z <- diferencia_rangos / se
      p_valor <- 2 * (1 - stats::pnorm(abs(z)))

      data.frame(
        comparacion = paste0(g2, "-", g1),
        diferencia_rangos = round(diferencia_rangos, redondeo),
        z = round(z, redondeo),
        p_valor = p_valor,
        stringsAsFactors = FALSE
      )
    })

    tabla <- do.call(rbind, filas)
    tabla$p_ajustado <- round(stats::p.adjust(tabla$p_valor, method = ajuste), redondeo)
    tabla$p_valor <- round(tabla$p_valor, redondeo)
    tabla$significativo <- ifelse(tabla$p_ajustado < alfa, "Si", "No")
  }

  resultado <- list(
    variable = nombre_x,
    variable_grupo = nombre_grupo,
    metodo = metodo,
    metodo_usado = metodo_usado,
    ajuste = ajuste,
    tabla = tabla,
    alfa = alfa,
    redondeo = redondeo
  )

  class(resultado) <- "post_hoc_be"
  return(resultado)
}

#' @export
print.post_hoc_be <- function(x, ...) {

  nombre_test <- if (x$metodo_usado == "tukey") {
    "Tukey HSD (tras ANOVA)"
  } else {
    paste0("Dunn (tras Kruskal-Wallis, ajuste = ", x$ajuste, ")")
  }

  cat("Post-hoc: '", x$variable, "' entre grupos de '",
      x$variable_grupo, "'\n", sep = "")

  if (x$metodo == "auto") {
    cat("Test utilizado (seleccionado automaticamente):", nombre_test, "\n")
  } else {
    cat("Test utilizado:", nombre_test, "\n")
  }
  cat("--------------------------------------------------\n")

  print.data.frame(x$tabla, row.names = FALSE)
}
