#' Intervalo de confianza para la media
#'
#' Calcula la media, la desviación estándar y el intervalo de confianza
#' para la media de una variable numérica, usando el método t o z.
#'
#' @param x Vector numérico con los datos de la variable.
#' @param confianza Nivel de confianza (por defecto 0.95).
#' @param metodo Método a utilizar: "t" (por defecto, recomendado cuando
#'   no se conoce la desviación poblacional) o "z" (cuando se conoce la
#'   desviación poblacional o la muestra es grande).
#' @param sigma Desviación estándar poblacional. Solo se usa si
#'   \code{metodo = "z"} y se conoce su valor. Si es NULL (por defecto),
#'   se usa la desviación muestral como aproximación.
#' @param na.rm Lógico. Si es TRUE, ignora los valores NA. Por defecto TRUE.
#'
#' @return Un objeto de clase "ic_media" con media, desviación estándar,
#'   tamaño muestral, error estándar, margen de error y límites del intervalo.
#' @export
#'
#' @examples
#' set.seed(123)
#' datos <- rnorm(30, mean = 50, sd = 10)
#' ic_media(datos)
#' ic_media(datos, metodo = "z")
#' ic_media(datos, confianza = 0.90, metodo = "z", sigma = 10)
ic_media <- function(x, confianza = 0.95, metodo = c("t", "z"),
                     sigma = NULL, na.rm = TRUE) {

  metodo <- match.arg(metodo)

  if (!is.numeric(x)) {
    stop("La variable 'x' debe ser numérica.")
  }
  if (confianza <= 0 || confianza >= 1) {
    stop("El nivel de confianza debe estar entre 0 y 1 (ej. 0.95).")
  }
  if (!is.null(sigma) && (!is.numeric(sigma) || sigma <= 0)) {
    stop("'sigma' debe ser un número positivo.")
  }

  if (na.rm) {
    x <- x[!is.na(x)]
  }

  n <- length(x)
  if (n < 2) {
    stop("Se necesitan al menos 2 observaciones para calcular el intervalo.")
  }

  media <- mean(x)
  desviacion <- stats::sd(x)
  alpha <- 1 - confianza

  if (metodo == "t") {

    error_estandar <- desviacion / sqrt(n)
    critico <- stats::qt(1 - alpha / 2, df = n - 1)

  } else {

    desviacion_usada <- if (!is.null(sigma)) sigma else desviacion
    error_estandar <- desviacion_usada / sqrt(n)
    critico <- stats::qnorm(1 - alpha / 2)

  }

  margen_error <- critico * error_estandar
  limite_inferior <- media - margen_error
  limite_superior <- media + margen_error

  resultado <- list(
    n = n,
    media = media,
    desviacion_estandar = desviacion,
    metodo = metodo,
    valor_critico = critico,
    error_estandar = error_estandar,
    nivel_confianza = confianza,
    margen_error = margen_error,
    limite_inferior = limite_inferior,
    limite_superior = limite_superior
  )

  class(resultado) <- "ic_media"
  return(resultado)
}

#' @export
print.ic_media <- function(x, ...) {
  metodo_txt <- if (x$metodo == "t") "t de Student" else "Normal (z)"
  cat("Intervalo de confianza para la media\n")
  cat("--------------------------------------\n")
  cat("Método            :", metodo_txt, "\n")
  cat("n                 :", x$n, "\n")
  cat("Media             :", round(x$media, 4), "\n")
  cat("Desv. estándar    :", round(x$desviacion_estandar, 4), "\n")
  cat("Valor crítico     :", round(x$valor_critico, 4), "\n")
  cat("Error estándar    :", round(x$error_estandar, 4), "\n")
  cat("Nivel de confianza:", x$nivel_confianza * 100, "%\n")
  cat("IC:  [", round(x$limite_inferior, 4), ",", round(x$limite_superior, 4), "]\n")
}
