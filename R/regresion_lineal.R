#' Regresión lineal múltiple
#'
#' Ajusta un modelo de regresión lineal múltiple y muestra los
#' coeficientes con su intervalo de confianza y p-valor, junto con las
#' medidas globales de ajuste del modelo (R², R² ajustado y el test F).
#'
#' @param formula Fórmula del modelo, por ejemplo
#'   \code{peso ~ talla + edad + sexo}.
#' @param datos Un data.frame con las variables de la fórmula.
#' @param confianza Nivel de confianza para el IC de los coeficientes
#'   (por defecto 0.95). También se usa como referencia para marcar qué
#'   variables son significativas (p-valor < 1 - \code{confianza}).
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 4).
#'
#' @return Un objeto de clase "regresion_lineal_be" con la tabla de
#'   resultados (coeficiente, IC, p-valor) por cada variable del modelo,
#'   medidas globales de ajuste (R², R² ajustado, F, p-valor del modelo,
#'   n), y un aviso si se detecta multicolinealidad importante (VIF alto).
#' @export
#'
#' @examples
#' set.seed(123)
#' n <- 100
#' talla <- rnorm(n, 170, 8)
#' edad <- rnorm(n, 40, 12)
#' sexo <- sample(c("Hombre", "Mujer"), n, replace = TRUE)
#' peso <- 0.9 * talla - 0.3 * edad + ifelse(sexo == "Hombre", 5, 0) +
#'   rnorm(n, 0, 5)
#' datos <- data.frame(peso, talla, edad, sexo)
#'
#' regresion_lineal(peso ~ talla + edad + sexo, datos)
regresion_lineal <- function(formula, datos, confianza = 0.95, redondeo = 4) {

  if (!is.data.frame(datos)) {
    stop("'datos' debe ser un data.frame.")
  }

  if (confianza <= 0 || confianza >= 1) {
    stop("El nivel de confianza debe estar entre 0 y 1 (ej. 0.95).")
  }

  alfa <- 1 - confianza

  # --- 1. Ajustar el modelo ---
  modelo <- stats::lm(formula, data = datos)
  resumen <- summary(modelo)
  coeficientes_tabla <- resumen$coefficients

  beta <- coeficientes_tabla[, "Estimate"]
  se <- coeficientes_tabla[, "Std. Error"]
  p_valor <- coeficientes_tabla[, "Pr(>|t|)"]
  gl_residuales <- modelo$df.residual

  t_critico <- stats::qt(1 - alfa / 2, df = gl_residuales)
  ic_inferior <- beta - t_critico * se
  ic_superior <- beta + t_critico * se

  tabla <- data.frame(
    variable = names(beta),
    coeficiente = round(beta, redondeo),
    IC_inferior = round(ic_inferior, redondeo),
    IC_superior = round(ic_superior, redondeo),
    p_valor = round(p_valor, redondeo),
    stringsAsFactors = FALSE
  )
  tabla$significativo <- ifelse(tabla$p_valor < alfa, "Si", "No")

  # --- 2. Comprobar multicolinealidad (VIF), si hay mas de 1 predictor ---
  matriz_diseno <- stats::model.matrix(modelo)
  nombres_predictores <- setdiff(colnames(matriz_diseno), "(Intercept)")

  vif <- NULL
  colinealidad <- FALSE

  if (length(nombres_predictores) >= 2) {

    vif <- sapply(nombres_predictores, function(nombre) {
      formula_aux <- stats::as.formula(
        paste(nombre, "~", paste(setdiff(nombres_predictores, nombre), collapse = " + "))
      )
      datos_aux <- as.data.frame(matriz_diseno)
      r2_aux <- summary(stats::lm(formula_aux, data = datos_aux))$r.squared
      1 / (1 - r2_aux)
    })

    colinealidad <- any(vif > 10)
  }

  # --- 3. Medidas globales de ajuste ---
  f_stat <- resumen$fstatistic
  f_valor <- as.numeric(f_stat["value"])
  gl1 <- as.numeric(f_stat["numdf"])
  gl2 <- as.numeric(f_stat["dendf"])
  p_modelo <- stats::pf(f_valor, gl1, gl2, lower.tail = FALSE)

  resultado <- list(
    tabla = tabla,
    modelo = modelo,
    r2 = round(resumen$r.squared, redondeo),
    r2_ajustado = round(resumen$adj.r.squared, redondeo),
    f = round(f_valor, redondeo),
    gl1 = gl1,
    gl2 = gl2,
    p_modelo = p_modelo,
    n = stats::nobs(modelo),
    confianza = confianza,
    vif = vif,
    colinealidad = colinealidad,
    redondeo = redondeo
  )

  class(resultado) <- "regresion_lineal_be"
  return(resultado)
}

#' @export
print.regresion_lineal_be <- function(x, ...) {

  cat("Regresion lineal multiple (n =", x$n, ")\n")
  cat("--------------------------------------------------\n")
  print.data.frame(x$tabla, row.names = FALSE)
  cat("\n")

  cat("IC", x$confianza * 100, "% | R2 =", x$r2,
      "| R2 ajustado =", x$r2_ajustado, "\n")
  cat("F =", x$f, ", gl1 =", x$gl1, ", gl2 =", x$gl2,
      ", p-valor del modelo =", format.pval(x$p_modelo, digits = 4), "\n")

  if (x$colinealidad) {
    cat("\n")
    cat("Aviso: se ha detectado un VIF > 10 en alguna variable, lo cual\n")
    cat("sugiere multicolinealidad importante entre los predictores (sus\n")
    cat("coeficientes pueden ser inestables y dificiles de interpretar).\n")
    cat("VIF por variable:\n")
    print(round(x$vif, 2))
    cat("Considera eliminar o combinar variables muy correlacionadas entre si.\n")
  }
}
