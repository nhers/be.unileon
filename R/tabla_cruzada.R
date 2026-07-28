#' Tabla de contingencia (con % fila y/o columna)
#'
#' Construye una tabla de contingencia clásica entre dos variables
#' cualitativas, con la frecuencia absoluta (n) y, opcionalmente, el
#' porcentaje por fila y/o por columna, incluyendo totales de fila,
#' columna y el total general.
#'
#' @param fila Vector con la variable que se mostrará en las filas
#'   (factor, character, numérico o lógico).
#' @param columna Vector con la variable que se mostrará en las columnas.
#'   Debe tener la misma longitud que \code{fila}.
#' @param porcentaje Qué porcentajes calcular y mostrar: "fila" (solo %
#'   fila), "columna" (solo % columna), "ambas" (% fila y % columna) o
#'   "ninguna" (solo la frecuencia absoluta n). Por defecto "ambas".
#' @param na.rm Lógico. Si es TRUE (por defecto), se eliminan los casos
#'   con NA en \code{fila} o \code{columna} antes de construir la tabla.
#' @param redondeo Número de decimales a mostrar en los porcentajes
#'   (por defecto 2).
#'
#' @return Un objeto de clase "tabla_cruzada" (basado en un data.frame) con
#'   una fila por cada categoría de \code{fila} (más una fila TOTAL), y
#'   dentro de cada una, sub-filas de n, % fila y/o % columna según lo
#'   indicado en \code{porcentaje}. Las columnas son las categorías de
#'   \code{columna}, más una columna Total.
#' @export
#'
#' @examples
#' set.seed(123)
#' fuma <- sample(c("Nunca", "Exfumador", "Fumador"), 4800, replace = TRUE,
#'                 prob = c(0.44, 0.37, 0.19))
#' hta <- sample(c(0, 1), 4800, replace = TRUE, prob = c(0.56, 0.44))
#'
#' # Con % fila y % columna (por defecto)
#' tabla_cruzada(fuma, hta)
#'
#' # Solo % fila
#' tabla_cruzada(fuma, hta, porcentaje = "fila")
#'
#' # Solo la frecuencia absoluta, sin porcentajes
#' tabla_cruzada(fuma, hta, porcentaje = "ninguna")
tabla_cruzada <- function(fila, columna,
                          porcentaje = c("ambas", "fila", "columna", "ninguna"),
                          na.rm = TRUE, redondeo = 2) {

  porcentaje <- match.arg(porcentaje)

  nombre_fila <- deparse(substitute(fila))
  nombre_columna <- deparse(substitute(columna))
  if (nchar(nombre_fila) > 30) nombre_fila <- "fila"
  if (nchar(nombre_columna) > 30) nombre_columna <- "columna"

  if (length(fila) != length(columna)) {
    stop("'fila' y 'columna' deben tener la misma longitud.")
  }

  # --- 1. Eliminar NA de forma conjunta ---
  if (na.rm) {
    completos <- !is.na(fila) & !is.na(columna)
    fila <- fila[completos]
    columna <- columna[completos]
  }

  if (length(fila) == 0) {
    stop("No quedan datos validos tras eliminar los NA.")
  }

  fila <- as.factor(fila)
  columna <- as.factor(columna)

  # --- 2. Tabla de frecuencias absolutas, con margenes (Total) ---
  tabla_n <- table(fila, columna)

  n_mat <- as.matrix(tabla_n)
  n_mat <- cbind(n_mat, Total = rowSums(n_mat))
  n_mat <- rbind(n_mat, Total = colSums(n_mat))

  # --- 3. Porcentajes por fila y por columna (formula valida tambien
  #        para la fila/columna de Total, gracias al margen ya incluido) ---
  pct_fila <- round(sweep(n_mat, 1, n_mat[, "Total"], "/") * 100, redondeo)
  pct_columna <- round(sweep(n_mat, 2, n_mat["Total", ], "/") * 100, redondeo)

  # --- 4. Construir el data.frame final, bloque a bloque ---
  categorias_fila <- rownames(n_mat)  # incluye "Total" al final
  nombres_columnas_tabla <- colnames(n_mat)  # incluye "Total" al final

  filas_resultado <- list()

  for (cat_fila in categorias_fila) {

    etiqueta <- if (cat_fila == "Total") "TOTAL" else cat_fila

    fila_n <- c(list(categoria = etiqueta, tipo = "n"),
                as.list(n_mat[cat_fila, ]))
    filas_resultado[[length(filas_resultado) + 1]] <- fila_n

    if (porcentaje %in% c("fila", "ambas")) {
      fila_pf <- c(list(categoria = "", tipo = "% fila"),
                   as.list(pct_fila[cat_fila, ]))
      filas_resultado[[length(filas_resultado) + 1]] <- fila_pf
    }

    if (porcentaje %in% c("columna", "ambas")) {
      fila_pc <- c(list(categoria = "", tipo = "% columna"),
                   as.list(pct_columna[cat_fila, ]))
      filas_resultado[[length(filas_resultado) + 1]] <- fila_pc
    }
  }

  columnas_finales <- c("categoria", "tipo", nombres_columnas_tabla)

  resultado <- data.frame(matrix(nrow = length(filas_resultado),
                                 ncol = length(columnas_finales)),
                          stringsAsFactors = FALSE)
  colnames(resultado) <- columnas_finales

  for (i in seq_along(filas_resultado)) {
    resultado[i, ] <- filas_resultado[[i]][columnas_finales]
  }

  # Las columnas numericas (todas menos categoria/tipo) deben ser numeric
  for (col in nombres_columnas_tabla) {
    resultado[[col]] <- as.numeric(resultado[[col]])
  }

  colnames(resultado)[colnames(resultado) == "categoria"] <- nombre_fila

  attr(resultado, "nombre_fila") <- nombre_fila
  attr(resultado, "nombre_columna") <- nombre_columna
  attr(resultado, "porcentaje") <- porcentaje
  attr(resultado, "redondeo") <- redondeo

  class(resultado) <- c("tabla_cruzada", "data.frame")
  return(resultado)
}

#' @export
print.tabla_cruzada <- function(x, ...) {

  nombre_fila <- attr(x, "nombre_fila")
  redondeo <- attr(x, "redondeo")

  cat("Tabla cruzada:", nombre_fila, "x", attr(x, "nombre_columna"), "\n")
  cat(strrep("-", 40), "\n")

  x_mostrar <- x
  columnas_valores <- setdiff(colnames(x), c(nombre_fila, "tipo"))
  es_n <- x$tipo == "n"

  for (col in columnas_valores) {
    valores <- x[[col]]
    x_mostrar[[col]] <- ifelse(
      es_n,
      as.character(round(valores)),
      sprintf(paste0("%.", redondeo, "f"), valores)
    )
  }

  print.data.frame(x_mostrar, row.names = FALSE, na.print = "")
}
