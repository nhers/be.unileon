#' Intervalo de confianza para una proporción
#'
#' Calcula la proporcion muestral y el intervalo de confianza para una
#' variable categórica, indicando qué categoría se considera "éxito".
#' También permite trabajar directamente con el numero de éxitos y el
#' tamano muestral si no se dispone del vector de datos. Si la variable
#' es de texto, se puede indicar el éxito en cualquier formato (mayúsculas,
#' minúsculas, con o sin tildes) gracias al argumento
#' \code{ignorar_mayusculas}.
#'
#' @param x Vector con los datos (factor, character, numerico o logico).
#'   Si se usa este argumento, no se deben indicar \code{exitos} ni \code{n}.
#' @param exito Valor de \code{x} que se considera "exito" (ej. "Si", "si",
#'   "Yes", 1, TRUE, etc.). No es necesario si \code{x} es logico (se usara
#'   TRUE por defecto).
#' @param exitos Numero de exitos, como alternativa a indicar \code{x}.
#'   Debe usarse junto con \code{n}.
#' @param n Tamano muestral, usado junto con \code{exitos}.
#' @param confianza Nivel de confianza (por defecto 0.95).
#' @param metodo Metodo de calculo: "wald" (por defecto, el clasico basado
#'   en la normal), "wilson" (recomendado, mas robusto en muestras pequenas
#'   o proporciones cercanas a 0 o 1) o "exacto" (Clopper-Pearson, basado
#'   en la distribucion binomial).
#' @param na.rm Logico. Si es TRUE, ignora los NA cuando se usa \code{x}.
#' @param ignorar_mayusculas Logico (por defecto TRUE). Si \code{x} es de
#'   texto, ignora diferencias de mayusculas/minusculas y tildes al
#'   comparar con \code{exito} (ej. "Si", "si", "SI", "sÍ" se tratan igual).
#'
#' @return Un objeto de clase "ic_proporcion" con la proporcion, tamano
#'   muestral, numero de exitos, metodo usado y limites del intervalo.
#' @export
#'
#' @examples
#' # Usando un vector de texto (distintos formatos de escritura)
#' resultado <- c("Si", "No", "si", "SI", "no", "Si", "sI", "No", "Si", "Si")
#' ic_proporcion(resultado, exito = "si")
#'
#' # Usando un vector lógico
#' enfermo <- c(TRUE, FALSE, TRUE, TRUE, FALSE)
#' ic_proporcion(enfermo)
#'
#' # Usando datos numericos 0/1
#' datos01 <- c(1, 0, 1, 1, 0, 1, 1, 0, 1, 1)
#' ic_proporcion(datos01, exito = 1)
#'
#' # Usando directamente el numero de exitos y el tamano muestral
#' ic_proporcion(exitos = 45, n = 100)
#' ic_proporcion(exitos = 45, n = 100, metodo = "wilson")
#' ic_proporcion(exitos = 45, n = 100, metodo = "exacto")
ic_proporcion <- function(x = NULL, exito = NULL, exitos = NULL, n = NULL,
                          confianza = 0.95,
                          metodo = c("wald", "wilson", "exacto"),
                          na.rm = TRUE,
                          ignorar_mayusculas = TRUE) {

  metodo <- match.arg(metodo)

  if (confianza <= 0 || confianza >= 1) {
    stop("El nivel de confianza debe estar entre 0 y 1 (ej. 0.95).")
  }

  # --- Caso 1: se proporciona x (vector de datos) ---
  if (!is.null(x)) {

    if (!is.null(exitos) || !is.null(n)) {
      stop("Indica 'x' o bien 'exitos'/'n', pero no ambas cosas.")
    }

    if (na.rm) {
      x <- x[!is.na(x)]
    }

    if (is.logical(x)) {

      if (is.null(exito)) exito <- TRUE
      exitos <- sum(x == exito)
      n <- length(x)

    } else if (is.numeric(x)) {

      if (is.null(exito)) {
        stop("Debes indicar el valor de 'exito' (ej. 1) cuando 'x' es numerico.")
      }
      exitos <- sum(x == exito)
      n <- length(x)

    } else {

      if (is.null(exito)) {
        stop("Debes indicar el valor de 'exito' (la categoria de interes) ",
             "cuando 'x' no es un vector logico ni numerico.")
      }

      x_comparar <- as.character(x)
      exito_comparar <- as.character(exito)

      if (ignorar_mayusculas) {
        normalizar <- function(v) {
          v <- tolower(v)
          v <- iconv(v, from = "UTF-8", to = "ASCII//TRANSLIT")  # quita tildes
          trimws(v)
        }
        x_comparar <- normalizar(x_comparar)
        exito_comparar <- normalizar(exito_comparar)
      }

      if (!(exito_comparar %in% x_comparar)) {
        stop("El valor indicado en 'exito' no aparece en 'x' ",
             "(revisa mayusculas/tildes si 'ignorar_mayusculas = FALSE').")
      }

      exitos <- sum(x_comparar == exito_comparar)
      n <- length(x)
    }

    # --- Caso 2: se proporcionan exitos y n directamente ---
  } else {

    if (is.null(exitos) || is.null(n)) {
      stop("Debes indicar 'x' (con 'exito' si procede), o bien 'exitos' y 'n'.")
    }
    if (exitos > n) {
      stop("'exitos' no puede ser mayor que 'n'.")
    }
  }

  if (n < 1) {
    stop("El tamano muestral debe ser mayor que 0.")
  }

  p <- exitos / n
  alpha <- 1 - confianza

  if (metodo == "wald") {

    error_estandar <- sqrt(p * (1 - p) / n)
    z <- stats::qnorm(1 - alpha / 2)
    margen_error <- z * error_estandar
    limite_inferior <- max(0, p - margen_error)
    limite_superior <- min(1, p + margen_error)

  } else if (metodo == "wilson") {

    z <- stats::qnorm(1 - alpha / 2)
    denominador <- 1 + z^2 / n
    centro <- (p + z^2 / (2 * n)) / denominador
    margen_error <- (z * sqrt((p * (1 - p) / n) + (z^2 / (4 * n^2)))) / denominador

    limite_inferior <- max(0, centro - margen_error)
    limite_superior <- min(1, centro + margen_error)
    error_estandar <- sqrt(p * (1 - p) / n)  # informativo

  } else { # metodo == "exacto" (Clopper-Pearson)

    limite_inferior <- if (exitos == 0) {
      0
    } else {
      stats::qbeta(alpha / 2, exitos, n - exitos + 1)
    }

    limite_superior <- if (exitos == n) {
      1
    } else {
      stats::qbeta(1 - alpha / 2, exitos + 1, n - exitos)
    }

    error_estandar <- sqrt(p * (1 - p) / n)  # informativo
  }

  resultado <- list(
    n = n,
    exitos = exitos,
    proporcion = p,
    metodo = metodo,
    error_estandar = error_estandar,
    nivel_confianza = confianza,
    limite_inferior = limite_inferior,
    limite_superior = limite_superior
  )

  class(resultado) <- "ic_proporcion"
  return(resultado)
}

#' @export
print.ic_proporcion <- function(x, ...) {
  metodo_txt <- switch(x$metodo,
                       wald = "Wald (normal)",
                       wilson = "Wilson",
                       exacto = "Exacto (Clopper-Pearson)")
  cat("Intervalo de confianza para una proporcion\n")
  cat("--------------------------------------------\n")
  cat("Metodo            :", metodo_txt, "\n")
  cat("n                 :", x$n, "\n")
  cat("Exitos            :", x$exitos, "\n")
  cat("Proporcion        :", round(x$proporcion, 4), "\n")
  cat("Nivel de confianza:", x$nivel_confianza * 100, "%\n")
  cat("IC:  [", round(x$limite_inferior, 4), ",", round(x$limite_superior, 4), "]\n")
}
