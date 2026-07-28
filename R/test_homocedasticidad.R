#' Prueba de homogeneidad de varianzas entre grupos
#'
#' Comprueba si la varianza de una o varias variables numéricas es igual
#' entre las categorías de una variable cualitativa, usando el test de
#' Levene (mas robusto, no requiere normalidad) o el de Bartlett (asume
#' normalidad, mas sensible si se cumple).
#'
#' @param x Vector numérico, o un data.frame/matrix con varias variables
#'   numéricas (cada una se analiza por separado). Las columnas no
#'   numéricas de un data.frame se ignoran automáticamente (con un aviso).
#' @param grupo Vector (factor, character o numérico) que define los
#'   grupos a comparar. Es obligatorio: debe tener la misma longitud que
#'   \code{x} (o el mismo número de filas si \code{x} es un data.frame),
#'   y al menos 2 categorías.
#' @param metodo Método a utilizar: "levene" (por defecto, implementado
#'   mediante ANOVA sobre las desviaciones absolutas respecto al centro
#'   de cada grupo) o "bartlett" (\code{stats::bartlett.test()}, asume
#'   que los datos siguen una distribución normal dentro de cada grupo).
#' @param centro Solo se usa si \code{metodo = "levene"}. Qué medida usar
#'   como centro de cada grupo: "mediana" (por defecto, version de
#'   Brown-Forsythe, mas robusta ante datos no normales) o "media"
#'   (version clasica de Levene).
#' @param alfa Nivel de significación para decidir si se rechaza la
#'   homocedasticidad (por defecto 0.05). Si el p-valor es menor que
#'   \code{alfa}, se concluye que las varianzas NO son homogeneas.
#' @param na.rm Lógico. Si es TRUE (por defecto), se eliminan los casos
#'   con NA en cada variable (y en \code{grupo}) antes de calcular el test.
#' @param redondeo Número de decimales a mostrar en el estadístico y el
#'   p-valor (por defecto 4).
#'
#' @return Un data.frame (de clase "test_homocedasticidad") con una fila
#'   por variable, con las columnas: variable, metodo, estadistico, gl1,
#'   gl2 (NA si no aplica, como en Bartlett), p_valor, homogenea (Si/No,
#'   según \code{alfa}) y nota.
#' @export
#'
#' @examples
#' set.seed(123)
#' grupo <- rep(c("A", "B", "C"), each = 30)
#' # Varianzas similares
#' x1 <- c(rnorm(30, 10, 2), rnorm(30, 12, 2), rnorm(30, 11, 2))
#' test_homocedasticidad(x1, grupo)
#'
#' # Varianzas distintas
#' x2 <- c(rnorm(30, 10, 1), rnorm(30, 10, 5), rnorm(30, 10, 10))
#' test_homocedasticidad(x2, grupo)
#' test_homocedasticidad(x2, grupo, metodo = "bartlett")
#'
#' # Varias variables a la vez
#' datos <- data.frame(x1 = x1, x2 = x2)
#' test_homocedasticidad(datos, grupo)
test_homocedasticidad <- function(x, grupo,
                                  metodo = c("levene", "bartlett"),
                                  centro = c("mediana", "media"),
                                  alfa = 0.05, na.rm = TRUE, redondeo = 4) {

  metodo <- match.arg(metodo)
  centro <- match.arg(centro)

  if (missing(grupo) || is.null(grupo)) {
    stop("'grupo' es obligatorio: la homocedasticidad se evalua ",
         "comparando la varianza entre las categorias de 'grupo'.")
  }

  # --- 1. Normalizar x a data.frame de variables numericas ---
  if (is.numeric(x) && is.null(dim(x))) {

    nombre_var <- deparse(substitute(x))
    if (nchar(nombre_var) > 30) nombre_var <- "x"
    datos <- data.frame(x)
    colnames(datos) <- nombre_var

  } else if (is.data.frame(x) || is.matrix(x)) {

    datos <- as.data.frame(x)
    son_numericas <- sapply(datos, is.numeric)

    if (!all(son_numericas)) {
      descartadas <- colnames(datos)[!son_numericas]
      warning("Se han ignorado columnas no numericas: ",
              paste(descartadas, collapse = ", "))
    }

    datos <- datos[, son_numericas, drop = FALSE]

    if (ncol(datos) == 0) {
      stop("No se ha encontrado ninguna columna numerica en 'x'.")
    }

  } else {
    stop("'x' debe ser un vector numerico, un data.frame o una matrix.")
  }

  n_filas <- nrow(datos)

  if (length(grupo) != n_filas) {
    stop("'grupo' debe tener la misma longitud (numero de filas) que 'x'.")
  }

  # --- 2. Funcion interna: test de Levene (manual, via ANOVA) ---
  calcular_levene <- function(v, g) {

    z <- if (centro == "mediana") {
      centros <- tapply(v, g, stats::median)
      abs(v - centros[as.character(g)])
    } else {
      centros <- tapply(v, g, mean)
      abs(v - centros[as.character(g)])
    }

    modelo <- stats::aov(z ~ g)
    resumen <- summary(modelo)[[1]]

    list(estadistico = resumen[["F value"]][1],
         gl1 = resumen[["Df"]][1],
         gl2 = resumen[["Df"]][2],
         p_valor = resumen[["Pr(>F)"]][1])
  }

  # --- 3. Funcion interna: test de Bartlett ---
  calcular_bartlett <- function(v, g) {
    test <- stats::bartlett.test(v, g)
    list(estadistico = as.numeric(test$statistic),
         gl1 = as.numeric(test$parameter),
         gl2 = NA_real_,
         p_valor = test$p.value)
  }

  # --- 4. Acumular resultados en vectores (evita problemas con rbind) ---
  col_variable <- character(0)
  col_metodo <- character(0)
  col_estadistico <- numeric(0)
  col_gl1 <- numeric(0)
  col_gl2 <- numeric(0)
  col_p <- numeric(0)
  col_homogenea <- character(0)
  col_nota <- character(0)

  for (nombre_col in colnames(datos)) {

    v <- datos[[nombre_col]]
    g <- grupo

    if (na.rm) {
      completos <- !is.na(v) & !is.na(g)
      v <- v[completos]
      g <- g[completos]
    }

    g <- droplevels(as.factor(g))
    n_por_grupo <- table(g)

    nota <- ""

    if (length(levels(g)) < 2) {

      resultado_test <- list(estadistico = NA_real_, gl1 = NA_real_,
                             gl2 = NA_real_, p_valor = NA_real_)
      nota <- "menos de 2 grupos con datos: test no aplicable"

    } else if (any(n_por_grupo < 2)) {

      resultado_test <- list(estadistico = NA_real_, gl1 = NA_real_,
                             gl2 = NA_real_, p_valor = NA_real_)
      nota <- "algun grupo tiene menos de 2 observaciones: test no aplicable"

    } else if (metodo == "levene") {

      resultado_test <- calcular_levene(v, g)

    } else {

      resultado_test <- calcular_bartlett(v, g)
    }

    homogenea_txt <- if (is.na(resultado_test$p_valor)) {
      NA_character_
    } else if (resultado_test$p_valor < alfa) {
      "No"
    } else {
      "Si"
    }

    col_variable[length(col_variable) + 1] <- nombre_col
    col_metodo[length(col_metodo) + 1] <- metodo
    col_estadistico[length(col_estadistico) + 1] <- resultado_test$estadistico
    col_gl1[length(col_gl1) + 1] <- resultado_test$gl1
    col_gl2[length(col_gl2) + 1] <- resultado_test$gl2
    col_p[length(col_p) + 1] <- resultado_test$p_valor
    col_homogenea[length(col_homogenea) + 1] <- homogenea_txt
    col_nota[length(col_nota) + 1] <- nota
  }

  # --- 5. Construir el data.frame final de una sola vez ---
  resultado <- data.frame(
    variable = col_variable,
    metodo = col_metodo,
    estadistico = round(col_estadistico, redondeo),
    gl1 = col_gl1,
    gl2 = col_gl2,
    p_valor = round(col_p, redondeo),
    homogenea = col_homogenea,
    nota = col_nota,
    stringsAsFactors = FALSE
  )

  attr(resultado, "alfa") <- alfa
  class(resultado) <- c("test_homocedasticidad", "data.frame")
  return(resultado)
}

#' @export
print.test_homocedasticidad <- function(x, ...) {
  cat("Test de homocedasticidad (", unique(x$metodo), ")\n", sep = "")
  cat("Nivel de significacion (alfa):", attr(x, "alfa"), "\n")
  cat("-------------------------------------------\n")
  print.data.frame(x, row.names = FALSE, na.print = "-")
}
