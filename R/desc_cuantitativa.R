#' Descripción de variables cuantitativas
#'
#' Calcula estadísticos descriptivos (n, media, desviación estándar,
#' mediana, mínimo, máximo, percentil 25, percentil 75, rango
#' intercuartílico, asimetría y curtosis) para una o varias variables
#' numéricas. Permite además
#' estratificar los resultados por una variable cualitativa.
#'
#' @param x Vector numérico, o un data.frame/matrix con varias variables
#'   numéricas. Las columnas no numéricas de un data.frame se ignoran
#'   automáticamente (con un aviso).
#' @param grupo Vector opcional (factor, character o numérico) con el que
#'   estratificar los resultados. Debe tener la misma longitud que \code{x}
#'   (o el mismo número de filas si \code{x} es un data.frame/matrix).
#' @param na.rm Lógico. Si es TRUE (por defecto), se ignoran los NA al
#'   calcular cada estadístico.
#' @param redondeo Número de decimales a mostrar en los resultados
#'   (por defecto 2).
#'
#' @return Un data.frame (de clase "desc_cuantitativa") con una fila por
#'   variable (y por grupo, si se indica \code{grupo}), con las columnas:
#'   variable, grupo (si procede), n, media, de, mediana, min, max, p25,
#'   p75, ric, asimetria, curtosis.
#' @export
#'
#' @examples
#' # Una sola variable
#' set.seed(123)
#' edad <- rnorm(50, mean = 40, sd = 12)
#' desc_cuantitativa(edad)
#'
#' # Una variable estratificada por un grupo
#' sexo <- sample(c("Hombre", "Mujer"), 50, replace = TRUE)
#' desc_cuantitativa(edad, grupo = sexo)
#'
#' # Varias variables a la vez (data.frame)
#' datos <- data.frame(
#'   edad = rnorm(50, 40, 12),
#'   peso = rnorm(50, 70, 10),
#'   talla = rnorm(50, 170, 8)
#' )
#' desc_cuantitativa(datos)
#'
#' # Varias variables, estratificadas por grupo
#' datos$sexo <- sample(c("Hombre", "Mujer"), 50, replace = TRUE)
#' desc_cuantitativa(datos[, c("edad", "peso", "talla")], grupo = datos$sexo)
desc_cuantitativa <- function(x, grupo = NULL, na.rm = TRUE, redondeo = 2) {

  # --- 1. Normalizar x a data.frame de variables numéricas ---
  if (is.numeric(x) && is.null(dim(x))) {

    nombre_var <- deparse(substitute(x))
    if (nchar(nombre_var) > 30) nombre_var <- "x"  # por si es una expresión larga
    datos <- data.frame(x)
    colnames(datos) <- nombre_var

  } else if (is.data.frame(x) || is.matrix(x)) {

    datos <- as.data.frame(x)
    son_numericas <- sapply(datos, is.numeric)

    if (!all(son_numericas)) {
      descartadas <- colnames(datos)[!son_numericas]
      warning("Se han ignorado columnas no numéricas: ",
              paste(descartadas, collapse = ", "))
    }

    datos <- datos[, son_numericas, drop = FALSE]

    if (ncol(datos) == 0) {
      stop("No se ha encontrado ninguna columna numérica en 'x'.")
    }

  } else {
    stop("'x' debe ser un vector numérico, un data.frame o una matrix.")
  }

  n_filas <- nrow(datos)

  # --- 2. Validar grupo ---
  if (!is.null(grupo)) {
    if (length(grupo) != n_filas) {
      stop("'grupo' debe tener la misma longitud (número de filas) que 'x'.")
    }
    grupo <- as.factor(grupo)
  }

  # --- 3. Función interna para calcular estadísticos de un vector ---
  calcular_stats <- function(v) {

    if (na.rm) v <- v[!is.na(v)]
    n <- length(v)

    if (n == 0) {
      return(list(n = 0, media = NA_real_, de = NA_real_, mediana = NA_real_,
                  min = NA_real_, max = NA_real_, p25 = NA_real_,
                  p75 = NA_real_, ric = NA_real_, asimetria = NA_real_,
                  curtosis = NA_real_))
    }

    media <- mean(v)
    de <- if (n > 1) stats::sd(v) else NA_real_
    mediana <- stats::median(v)
    minimo <- min(v)
    maximo <- max(v)
    p25 <- as.numeric(stats::quantile(v, 0.25))
    p75 <- as.numeric(stats::quantile(v, 0.75))
    ric <- p75 - p25

    asimetria <- if (n > 2 && !is.na(de) && de > 0) {
      (sum((v - media)^3) / n) / de^3
    } else {
      NA_real_
    }

    curtosis <- if (n > 3 && !is.na(de) && de > 0) {
      (sum((v - media)^4) / n) / de^4 - 3
    } else {
      NA_real_
    }

    list(n = n, media = media, de = de, mediana = mediana, min = minimo,
         max = maximo, p25 = p25, p75 = p75, ric = ric,
         asimetria = asimetria, curtosis = curtosis)
  }

  # --- 4. Calcular resultados, acumulando cada columna en un vector ---
  col_variable <- character(0)
  col_grupo <- character(0)
  col_n <- numeric(0)
  col_media <- numeric(0)
  col_de <- numeric(0)
  col_mediana <- numeric(0)
  col_min <- numeric(0)
  col_max <- numeric(0)
  col_p25 <- numeric(0)
  col_p75 <- numeric(0)
  col_ric <- numeric(0)
  col_asimetria <- numeric(0)
  col_curtosis <- numeric(0)

  agregar_fila <- function(nombre_col, nivel, stats) {
    col_variable[length(col_variable) + 1] <<- nombre_col
    if (!is.null(grupo)) {
      col_grupo[length(col_grupo) + 1] <<- nivel
    }
    col_n[length(col_n) + 1] <<- stats$n
    col_media[length(col_media) + 1] <<- stats$media
    col_de[length(col_de) + 1] <<- stats$de
    col_mediana[length(col_mediana) + 1] <<- stats$mediana
    col_min[length(col_min) + 1] <<- stats$min
    col_max[length(col_max) + 1] <<- stats$max
    col_p25[length(col_p25) + 1] <<- stats$p25
    col_p75[length(col_p75) + 1] <<- stats$p75
    col_ric[length(col_ric) + 1] <<- stats$ric
    col_asimetria[length(col_asimetria) + 1] <<- stats$asimetria
    col_curtosis[length(col_curtosis) + 1] <<- stats$curtosis
  }

  for (nombre_col in colnames(datos)) {

    v <- datos[[nombre_col]]

    if (is.null(grupo)) {

      stats <- calcular_stats(v)
      agregar_fila(nombre_col, NA, stats)

    } else {

      for (nivel in levels(grupo)) {
        v_grupo <- v[grupo == nivel]
        stats <- calcular_stats(v_grupo)
        agregar_fila(nombre_col, nivel, stats)
      }
    }
  }

  # --- 5. Construir el data.frame final de una sola vez ---
  if (is.null(grupo)) {
    resultado <- data.frame(
      variable = col_variable,
      n = round(col_n, redondeo),
      media = round(col_media, redondeo),
      de = round(col_de, redondeo),
      mediana = round(col_mediana, redondeo),
      min = round(col_min, redondeo),
      max = round(col_max, redondeo),
      p25 = round(col_p25, redondeo),
      p75 = round(col_p75, redondeo),
      ric = round(col_ric, redondeo),
      asimetria = round(col_asimetria, redondeo),
      curtosis = round(col_curtosis, redondeo),
      stringsAsFactors = FALSE
    )
  } else {
    resultado <- data.frame(
      variable = col_variable,
      grupo = col_grupo,
      n = round(col_n, redondeo),
      media = round(col_media, redondeo),
      de = round(col_de, redondeo),
      mediana = round(col_mediana, redondeo),
      min = round(col_min, redondeo),
      max = round(col_max, redondeo),
      p25 = round(col_p25, redondeo),
      p75 = round(col_p75, redondeo),
      ric = round(col_ric, redondeo),
      asimetria = round(col_asimetria, redondeo),
      curtosis = round(col_curtosis, redondeo),
      stringsAsFactors = FALSE
    )
  }

  class(resultado) <- c("desc_cuantitativa", "data.frame")
  return(resultado)
}

#' @export
print.desc_cuantitativa <- function(x, ...) {
  cat("Descripción de variables numéricas\n")
  cat("-------------------------------------\n")
  print.data.frame(x, row.names = FALSE)
}

#' Gráfico a partir de un resumen de desc_cuantitativa() (boxplot, barras o histograma)
#'
#' Dibuja un boxplot (por defecto) o un gráfico de barras directamente a
#' partir de los estadísticos ya calculados por
#' \code{\link{desc_cuantitativa}} (media, DE, min, p25, mediana, p75,
#' max), sin necesitar los datos originales. Si el resumen incluye varias
#' variables y/o grupos, se muestran todos en el mismo gráfico (con un
#' color por grupo, y opción de renombrarlos). Para un histograma, al
#' ser necesarios los valores individuales (no solo el resumen), hay que
#' aportarlos aparte con el argumento \code{valores}.
#'
#' @param x Un objeto de clase "desc_cuantitativa", devuelto por
#'   \code{\link{desc_cuantitativa}}.
#' @param tipo Tipo de gráfico: "boxplot" (por defecto), "barras" (medias
#'   con barras de error ± DE, recomendable para variables cuantitativas
#'   discretas) o "histograma" (requiere \code{valores}, recomendable
#'   para el resto de variables continuas).
#' @param etiquetas_grupo Solo si el resumen tiene grupo: vector con los
#'   nombres a mostrar para cada grupo en el gráfico, en sustitución de
#'   los originales. Puede ser un vector con nombres (ej.
#'   \code{c(Hombre = "H", Mujer = "M")}) o un vector sin nombres en el
#'   mismo orden en que aparecen los grupos en \code{x} (usa
#'   \code{unique(x$grupo)} para comprobar ese orden).
#' @param valores Solo se usa con \code{tipo = "histograma"}: un vector
#'   numérico (si el resumen es de 1 sola variable sin grupo), o una
#'   lista de vectores nombrada por variable y/o grupo (deben coincidir
#'   los nombres con los de \code{x$variable} o \code{x$grupo}).
#' @param color Color(es) a usar. Si es NULL (por defecto), se genera
#'   una paleta automática (un color por grupo, si lo hay).
#' @param titulo Título del gráfico. Si es NULL (por defecto), se genera
#'   uno automáticamente.
#' @param xlab Etiqueta del eje X. Si es NULL (por defecto), se genera
#'   una por defecto.
#' @param ylab Etiqueta del eje Y. Si es NULL (por defecto), se genera
#'   una por defecto.
#' @param ... Argumentos adicionales pasados a \code{barplot()},
#'   \code{graphics::bxp()} o \code{hist()}.
#'
#' @return NULL de forma invisible. La función se usa por su efecto de
#'   dibujar el gráfico.
#' @export
#'
#' @examples
#' set.seed(123)
#' edad <- rnorm(50, 40, 12)
#' sexo <- sample(c("Hombre", "Mujer"), 50, replace = TRUE)
#' resumen <- desc_cuantitativa(edad, grupo = sexo)
#'
#' plot(resumen)                    # boxplot (por defecto), etiquetas = solo grupo
#' plot(resumen, ylab = "Edad")     # nombre de la variable indicado con ylab
#' plot(resumen, tipo = "barras")   # barras de medias, 1 color por grupo
#' plot(resumen, etiquetas_grupo = c(Hombre = "H", Mujer = "M"))
#'
#' # Histograma: hace falta pasar los datos originales
#' plot(resumen, tipo = "histograma",
#'      valores = list(Hombre = edad[sexo == "Hombre"],
#'                     Mujer = edad[sexo == "Mujer"]))
plot.desc_cuantitativa <- function(x, tipo = c("boxplot", "barras", "histograma"),
                                   etiquetas_grupo = NULL, valores = NULL,
                                   color = NULL, titulo = NULL,
                                   xlab = NULL, ylab = NULL, ...) {

  tipo <- match.arg(tipo)
  con_grupo <- "grupo" %in% colnames(x)

  # --- Renombrar grupos para el grafico, si se indica ---
  if (con_grupo && !is.null(etiquetas_grupo)) {

    niveles_originales <- unique(x$grupo)

    if (!is.null(names(etiquetas_grupo))) {
      mapa <- etiquetas_grupo
    } else {
      if (length(etiquetas_grupo) != length(niveles_originales)) {
        stop("'etiquetas_grupo' debe tener la misma longitud que el numero ",
             "de grupos (", length(niveles_originales), "), o venir con ",
             "nombres (ej. c(Hombre = \"H\", Mujer = \"M\")).")
      }
      mapa <- stats::setNames(etiquetas_grupo, niveles_originales)
    }

    if (!all(x$grupo %in% names(mapa))) {
      stop("'etiquetas_grupo' no incluye todos los grupos presentes en x: ",
           paste(setdiff(unique(x$grupo), names(mapa)), collapse = ", "))
    }

    x$grupo <- unname(mapa[x$grupo])
  }

  # ================== BOXPLOT ==================
  if (tipo == "boxplot") {

    if (is.null(ylab)) ylab <- "Valor"
    if (is.null(xlab)) xlab <- ""
    if (is.null(titulo)) titulo <- "Boxplot"

    n_variables <- length(unique(x$variable))
    etiquetas <- if (con_grupo) {
      if (n_variables == 1) x$grupo else paste0(x$variable, "\n", x$grupo)
    } else {
      x$variable
    }
    matriz_stats <- rbind(x$min, x$p25, x$mediana, x$p75, x$max)

    z <- list(stats = matriz_stats, n = x$n, names = etiquetas,
              conf = NULL, out = numeric(0), group = numeric(0))

    if (is.null(color)) color <- "steelblue"
    graphics::bxp(z, main = titulo, xlab = xlab, ylab = ylab,
                  boxfill = color, ...)

    return(invisible(NULL))
  }

  # ================== BARRAS (medias +/- DE) ==================
  if (tipo == "barras") {

    variables <- unique(x$variable)
    if (is.null(ylab)) ylab <- "Media"
    if (is.null(xlab)) xlab <- ""

    if (con_grupo) {

      niveles_grupo <- unique(x$grupo)
      medias <- matrix(NA_real_, nrow = length(variables), ncol = length(niveles_grupo),
                       dimnames = list(variables, niveles_grupo))
      des <- medias

      for (v in variables) {
        for (g in niveles_grupo) {
          fila <- x[x$variable == v & x$grupo == g, ]
          if (nrow(fila) == 1) {
            medias[v, g] <- fila$media
            des[v, g] <- fila$de
          }
        }
      }

      if (is.null(color)) {
        color <- grDevices::hcl.colors(length(niveles_grupo), palette = "Set2")
      }
      if (is.null(titulo)) titulo <- "Medias por grupo"

      limite_y <- max(medias + des, na.rm = TRUE) * 1.15

      posiciones <- graphics::barplot(
        t(medias), beside = TRUE, col = color, main = titulo,
        xlab = xlab, ylab = ylab, ylim = c(0, limite_y),
        legend.text = niveles_grupo,
        args.legend = list(x = "topright", bty = "n"), ...
      )

      graphics::arrows(posiciones, t(medias) - t(des), posiciones, t(medias) + t(des),
                       angle = 90, code = 3, length = 0.05)

    } else {

      medias <- x$media
      des <- x$de
      names(medias) <- variables

      if (is.null(color)) {
        color <- grDevices::hcl.colors(length(variables), palette = "Set2")
      }
      if (is.null(titulo)) titulo <- "Medias"

      limite_y <- max(medias + des, na.rm = TRUE) * 1.15

      posiciones <- graphics::barplot(
        medias, names.arg = variables, col = color, main = titulo,
        xlab = xlab, ylab = ylab, ylim = c(0, limite_y), ...
      )

      graphics::arrows(posiciones, medias - des, posiciones, medias + des,
                       angle = 90, code = 3, length = 0.05)
    }

    return(invisible(NULL))
  }

  # ================== HISTOGRAMA (requiere 'valores') ==================
  if (tipo == "histograma") {

    if (is.null(valores)) {
      stop("Para tipo = \"histograma\" necesitas aportar los datos ",
           "originales en el argumento 'valores' (un vector numerico, o ",
           "una lista de vectores nombrada por variable/grupo), ya que un ",
           "histograma real necesita los valores individuales, no solo el ",
           "resumen (media, mediana, etc.) que guarda desc_cuantitativa().")
    }

    if (is.null(color)) color <- "steelblue"

    if (is.numeric(valores)) {

      if (is.null(titulo)) titulo <- paste("Histograma de", x$variable[1])
      if (is.null(xlab)) xlab <- x$variable[1]

      graphics::hist(valores, col = color, main = titulo, xlab = xlab,
                     ylab = if (is.null(ylab)) "Frecuencia" else ylab, ...)

    } else if (is.list(valores)) {

      n_paneles <- length(valores)
      oldpar <- graphics::par(mfrow = grDevices::n2mfrow(n_paneles))
      on.exit(graphics::par(oldpar))

      for (nombre in names(valores)) {
        tit <- if (is.null(titulo)) paste("Histograma:", nombre) else titulo
        graphics::hist(valores[[nombre]], col = color, main = tit,
                       xlab = if (is.null(xlab)) nombre else xlab,
                       ylab = if (is.null(ylab)) "Frecuencia" else ylab, ...)
      }

    } else {
      stop("'valores' debe ser un vector numerico o una lista de vectores.")
    }
  }

  invisible(NULL)
}
