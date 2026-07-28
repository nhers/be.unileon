#' Regresión logística (con Odds Ratio e IC)
#'
#' Ajusta un modelo de regresión logística binaria y muestra los
#' resultados en términos de Odds Ratio (OR), más intuitivos de
#' interpretar que los coeficientes en escala logarítmica (log-odds).
#'
#' @param formula Fórmula del modelo, por ejemplo
#'   \code{evento ~ edad + sexo}. La variable dependiente debe ser binaria
#'   (0/1, o un factor/lógico con 2 niveles).
#' @param datos Un data.frame con las variables de la fórmula.
#' @param confianza Nivel de confianza para el IC del OR (por defecto
#'   0.95). También se usa como referencia para marcar qué variables son
#'   significativas (p-valor < 1 - \code{confianza}).
#' @param mostrar_coeficientes Lógico (por defecto FALSE). Si es TRUE,
#'   añade también los coeficientes en escala logarítmica (log-odds) y su
#'   error estándar, además del OR.
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 4).
#'
#' @return Un objeto de clase "regresion_logistica_be" con la tabla de
#'   resultados (OR, IC, p-valor) por cada variable del modelo, y medidas
#'   globales de ajuste (AIC, pseudo R² de McFadden, n).
#' @export
#'
#' @examples
#' set.seed(123)
#' n <- 200
#' edad <- rnorm(n, 50, 12)
#' sexo <- sample(c("Hombre", "Mujer"), n, replace = TRUE)
#' logit_p <- -5 + 0.08 * edad + ifelse(sexo == "Hombre", 0.5, 0)
#' p <- 1 / (1 + exp(-logit_p))
#' evento <- rbinom(n, 1, p)
#' datos <- data.frame(evento, edad, sexo)
#'
#' regresion_logistica(evento ~ edad + sexo, datos)
#'
#' # Mostrando tambien los coeficientes en escala logaritmica
#' regresion_logistica(evento ~ edad + sexo, datos, mostrar_coeficientes = TRUE)
regresion_logistica <- function(formula, datos, confianza = 0.95,
                                mostrar_coeficientes = FALSE,
                                redondeo = 4) {

  if (!is.data.frame(datos)) {
    stop("'datos' debe ser un data.frame.")
  }

  if (confianza <= 0 || confianza >= 1) {
    stop("El nivel de confianza debe estar entre 0 y 1 (ej. 0.95).")
  }

  alfa <- 1 - confianza

  # --- 1. Ajustar el modelo ---
  modelo <- stats::glm(formula, data = datos, family = stats::binomial())
  resumen <- summary(modelo)
  coeficientes_tabla <- resumen$coefficients

  beta <- coeficientes_tabla[, "Estimate"]
  se <- coeficientes_tabla[, "Std. Error"]
  p_valor <- coeficientes_tabla[, "Pr(>|z|)"]

  z_critico <- stats::qnorm(1 - alfa / 2)

  or <- exp(beta)
  ic_inferior <- exp(beta - z_critico * se)
  ic_superior <- exp(beta + z_critico * se)

  tabla <- data.frame(
    variable = names(beta),
    OR = round(or, redondeo),
    IC_inferior = round(ic_inferior, redondeo),
    IC_superior = round(ic_superior, redondeo),
    p_valor = round(p_valor, redondeo),
    stringsAsFactors = FALSE
  )
  tabla$significativo <- ifelse(tabla$p_valor < alfa, "Si", "No")

  # --- Deteccion de posible separacion de datos (SE u OR extremos) ---
  separacion <- any(se > 5 | !is.finite(se) | or > 1e4 | !is.finite(or))

  if (mostrar_coeficientes) {
    tabla$coeficiente <- round(beta, redondeo)
    tabla$error_estandar <- round(se, redondeo)
  }

  # --- 2. Medidas globales de ajuste ---
  modelo_nulo <- stats::glm(
    stats::update(formula, . ~ 1), data = datos, family = stats::binomial()
  )
  pseudo_r2 <- 1 - (as.numeric(stats::logLik(modelo)) /
                      as.numeric(stats::logLik(modelo_nulo)))

  resultado <- list(
    tabla = tabla,
    modelo = modelo,
    aic = stats::AIC(modelo),
    pseudo_r2 = round(pseudo_r2, redondeo),
    n = stats::nobs(modelo),
    confianza = confianza,
    separacion = separacion,
    redondeo = redondeo
  )

  class(resultado) <- "regresion_logistica_be"
  return(resultado)
}

#' @export
print.regresion_logistica_be <- function(x, ...) {

  cat("Regresion logistica (n =", x$n, ")\n")
  cat("--------------------------------------------------\n")
  print.data.frame(x$tabla, row.names = FALSE)
  cat("\n")
  cat("IC", x$confianza * 100, "% | AIC =", round(x$aic, 2),
      "| Pseudo R2 (McFadden) =", x$pseudo_r2, "\n")

  if (x$separacion) {
    cat("\n")
    cat("Aviso: algun OR o error estandar es extremadamente grande (o el IC\n")
    cat("llega a 0 o Inf), lo cual sugiere una posible separacion completa o\n")
    cat("cuasi-completa de los datos (alguna categoria predice el desenlace\n")
    cat("casi perfectamente, con muy pocos casos). Revisa la tabla cruzada\n")
    cat("entre esa variable y el desenlace, por ejemplo: table(datos$variable, datos$evento)\n")
    cat("Considera combinar categorias con pocos casos o usar un metodo\n")
    cat("penalizado (ej. regresion de Firth) en ese caso.\n")
  }
}

#' Forest plot del Odds Ratio (con IC)
#'
#' Dibuja un forest plot (grafico de bosque) con el Odds Ratio y su
#' intervalo de confianza para cada variable de un modelo ajustado con
#' \code{\link{regresion_logistica}}: un punto por el OR, una linea
#' horizontal con su IC, y una linea vertical de referencia en OR = 1,
#' en escala logaritmica (la habitual para representar OR).
#'
#' @param x Un objeto de clase "regresion_logistica_be", devuelto por
#'   \code{\link{regresion_logistica}}.
#' @param excluir_intercepto Lógico (por defecto TRUE). Si es TRUE, no
#'   incluye el "(Intercept)" en el grafico (su interpretacion como OR
#'   rara vez interesa).
#' @param color Color de los puntos y las lineas de IC (por defecto
#'   "steelblue").
#' @param titulo Título del gráfico. Si es NULL (por defecto), se genera
#'   uno automáticamente.
#' @param xlab Etiqueta del eje X. Si es NULL (por defecto), se usa
#'   "Odds Ratio (escala logaritmica)".
#' @param ... Argumentos adicionales pasados a \code{plot()}.
#'
#' @return NULL de forma invisible. La función se usa por su efecto de
#'   dibujar el gráfico.
#' @export
#'
#' @examples
#' set.seed(123)
#' n <- 200
#' edad <- rnorm(n, 50, 12)
#' sexo <- sample(c("Hombre", "Mujer"), n, replace = TRUE)
#' logit_p <- -5 + 0.08 * edad + ifelse(sexo == "Hombre", 0.5, 0)
#' p <- 1 / (1 + exp(-logit_p))
#' evento <- rbinom(n, 1, p)
#' datos <- data.frame(evento, edad, sexo)
#'
#' resultado <- regresion_logistica(evento ~ edad + sexo, datos)
#' plot(resultado)
#' plot(resultado, titulo = "Factores asociados al evento",
#'      xlab = "Odds Ratio")
plot.regresion_logistica_be <- function(x, excluir_intercepto = TRUE,
                                        color = "steelblue", titulo = NULL,
                                        xlab = NULL, ...) {

  tabla <- x$tabla

  if (is.null(xlab)) xlab <- "Odds Ratio (escala logaritmica)"

  if (excluir_intercepto) {
    tabla <- tabla[tabla$variable != "(Intercept)", ]
  }

  # Filtro defensivo: excluir variables con OR/IC no finitos (ej. separacion)
  validas <- is.finite(tabla$OR) & is.finite(tabla$IC_inferior) &
    is.finite(tabla$IC_superior) & tabla$IC_inferior > 0

  if (!all(validas)) {
    warning("Se han excluido del forest plot las variables con OR/IC no ",
            "finitos (posible separacion de datos): ",
            paste(tabla$variable[!validas], collapse = ", "))
  }

  tabla <- tabla[validas, , drop = FALSE]

  if (nrow(tabla) == 0) {
    stop("No quedan variables con valores finitos para dibujar el forest plot.")
  }

  n <- nrow(tabla)
  y <- n:1  # para que la primera variable de la tabla aparezca arriba

  if (is.null(titulo)) titulo <- "Forest plot: Odds Ratio (IC)"

  # Espacio extra a la derecha para anotar "OR (IC_inf-IC_sup)"
  xlim <- c(min(tabla$IC_inferior) * 0.7, max(tabla$IC_superior) * 4)

  oldpar <- graphics::par(mar = c(5, 10, 4, 1))
  on.exit(graphics::par(oldpar))

  graphics::plot(tabla$OR, y, log = "x", xlim = xlim, ylim = c(0.5, n + 0.5),
                 yaxt = "n", ylab = "", xlab = xlab,
                 pch = 15, col = color, main = titulo, ...)

  graphics::axis(2, at = y, labels = tabla$variable, las = 1)
  graphics::abline(v = 1, lty = 2, col = "grey40")
  graphics::segments(tabla$IC_inferior, y, tabla$IC_superior, y,
                     col = color, lwd = 2)

  etiqueta <- sprintf("%.2f (%.2f-%.2f)", tabla$OR, tabla$IC_inferior,
                      tabla$IC_superior)
  texto_x <- max(tabla$IC_superior) * 1.3
  graphics::text(x = texto_x, y = y, labels = etiqueta, adj = 0, cex = 0.85)

  invisible(NULL)
}
