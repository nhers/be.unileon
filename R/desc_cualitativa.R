#' Descripción de variables cualitativas
#'
#' Calcula una tabla de frecuencias (absoluta y relativa, con la opción de
#' añadir las acumuladas) para una o varias variables cualitativas a la
#' vez. Si se indica \code{grupo}, se construye para cada variable una
#' tabla tipo tabla de contingencia: las categorías de la variable van en
#' las filas y las categorías de \code{grupo} en las columnas (con su
#' \code{n} y % dentro de cada grupo), incluyendo además una columna y
#' una fila de Total.
#'
#' @param x Vector con los datos de una variable a describir (factor,
#'   character, numérico o lógico), o un data.frame/matrix con varias
#'   variables cualitativas a la vez (cada una se describe por separado).
#' @param grupo Vector opcional (factor, character o numérico) con el que
#'   estratificar los resultados. Debe tener la misma longitud (numero de
#'   filas) que \code{x}. Si se indica, las categorías de cada variable se
#'   muestran en filas y las categorías de \code{grupo} en columnas.
#' @param acumuladas Lógico (por defecto FALSE). Si es TRUE, añade columnas
#'   de frecuencia acumulada y frecuencia relativa acumulada (por cada
#'   grupo y en el Total). Por defecto solo se muestran n y %.
#' @param na.rm Lógico. Si es TRUE (por defecto), para cada variable se
#'   eliminan (de forma independiente) los casos con NA en esa variable
#'   (y en \code{grupo}, si se indica) antes de calcular sus frecuencias.
#' @param redondeo Número de decimales a mostrar en los porcentajes
#'   (por defecto 2).
#'
#' @return Si \code{x} tiene una sola variable y no se indica \code{grupo}:
#'   un data.frame (de clase "desc_cualitativa") con columnas variable,
#'   categoria, n, frec_relativa (y acumuladas si se piden), con una fila
#'   final de Total.
#'   Si \code{x} tiene varias variables y no se indica \code{grupo}: un
#'   data.frame igual al anterior, con las variables apiladas en distintas
#'   filas (cada una con su propia fila de Total).
#'   Si se indica \code{grupo} y \code{x} tiene una sola variable: un
#'   data.frame con columna categoria y, por cada nivel de grupo, columnas
#'   n_<grupo> y pct_<grupo> (y acumuladas si se piden), más columnas
#'   n_Total y pct_Total, con una fila final de Total.
#'   Si se indica \code{grupo} y \code{x} tiene varias variables: una lista
#'   (de clase "desc_cualitativa_lista") con una tabla de las anteriores
#'   por cada variable.
#' @export
#'
#' @examples
#' # Una sola variable
#' resultado <- c("Si", "No", "Si", "Si", "No", "Si", "Si", "No", "Si", "Si")
#' desc_cualitativa(resultado)
#'
#' # Con frecuencias acumuladas
#' desc_cualitativa(resultado, acumuladas = TRUE)
#'
#' # Varias variables a la vez (data.frame)
#' datos <- data.frame(
#'   fuma = c("Si", "No", "Si", "No", "Si"),
#'   alcohol = c("No", "No", "Si", "Si", "No")
#' )
#' desc_cualitativa(datos)
#'
#' # Estratificada por otra variable cualitativa (tabla de contingencia)
#' set.seed(123)
#' diagnostico <- sample(c("Leve", "Moderado", "Grave"), 60, replace = TRUE)
#' sexo <- sample(c("Hombre", "Mujer"), 60, replace = TRUE)
#' desc_cualitativa(diagnostico, grupo = sexo)
#'
#' # Varias variables, estratificadas por grupo (lista de tablas)
#' fumador <- sample(c("Si", "No"), 60, replace = TRUE)
#' desc_cualitativa(data.frame(diagnostico, fumador), grupo = sexo)
desc_cualitativa <- function(x, grupo = NULL, acumuladas = FALSE,
                             na.rm = TRUE, redondeo = 2) {

  # --- 1. Normalizar x a data.frame de una o varias variables ---
  if (is.data.frame(x) || is.matrix(x)) {

    datos <- as.data.frame(x, stringsAsFactors = FALSE)

  } else {

    nombre_var <- deparse(substitute(x))
    if (nchar(nombre_var) > 30) nombre_var <- "x"  # por si es una expresión larga
    datos <- data.frame(x, stringsAsFactors = FALSE)
    colnames(datos) <- nombre_var
  }

  n_filas <- nrow(datos)

  if (!is.null(grupo) && length(grupo) != n_filas) {
    stop("'grupo' debe tener la misma longitud (numero de filas) que 'x'.")
  }

  # --- 2. Funcion interna: tabla simple (sin grupo) de una variable ---
  tabla_simple_variable <- function(nombre_col, v) {

    if (na.rm) v <- v[!is.na(v)]
    if (length(v) == 0) {
      stop("No quedan datos validos en '", nombre_col, "' tras eliminar los NA.")
    }

    v <- as.factor(v)
    tabla <- table(v)
    categorias <- names(tabla)
    n <- as.numeric(tabla)
    n_total <- sum(n)
    frec_relativa <- (n / n_total) * 100

    resultado_var <- data.frame(
      variable = nombre_col,
      categoria = categorias,
      n = n,
      frec_relativa = round(frec_relativa, redondeo),
      stringsAsFactors = FALSE
    )

    if (acumuladas) {
      resultado_var$frec_acumulada <- cumsum(n)
      resultado_var$frec_relativa_acumulada <- round(cumsum(frec_relativa), redondeo)
    }

    fila_total <- data.frame(
      variable = nombre_col,
      categoria = "Total",
      n = n_total,
      frec_relativa = round(sum(frec_relativa), redondeo),
      stringsAsFactors = FALSE
    )
    if (acumuladas) {
      fila_total$frec_acumulada <- n_total
      fila_total$frec_relativa_acumulada <- round(sum(frec_relativa), redondeo)
    }

    rbind(resultado_var, fila_total)
  }

  # --- 3. Funcion interna: tabla de contingencia (con grupo) de una variable ---
  tabla_contingencia_variable <- function(v, g) {

    if (na.rm) {
      completos <- !is.na(v) & !is.na(g)
      v <- v[completos]
      g <- g[completos]
    }
    if (length(v) == 0) {
      stop("No quedan datos validos tras eliminar los NA.")
    }

    v <- as.factor(v)
    g <- as.factor(g)
    categorias <- levels(v)
    niveles_grupo <- levels(g)

    calcular_columna <- function(vv) {
      tabla <- table(factor(vv, levels = categorias))
      n <- as.numeric(tabla)
      n_total <- sum(n)
      pct <- if (n_total > 0) (n / n_total) * 100 else rep(NA_real_, length(n))
      list(n = n, pct = pct)
    }

    resultado_var <- data.frame(categoria = categorias, stringsAsFactors = FALSE)

    for (nivel in niveles_grupo) {
      col <- calcular_columna(v[g == nivel])
      resultado_var[[paste0("n_", nivel)]] <- col$n
      resultado_var[[paste0("pct_", nivel)]] <- round(col$pct, redondeo)
      if (acumuladas) {
        resultado_var[[paste0("acum_n_", nivel)]] <- cumsum(col$n)
        resultado_var[[paste0("acum_pct_", nivel)]] <- round(cumsum(col$pct), redondeo)
      }
    }

    col_total <- calcular_columna(v)
    resultado_var[["n_Total"]] <- col_total$n
    resultado_var[["pct_Total"]] <- round(col_total$pct, redondeo)
    if (acumuladas) {
      resultado_var[["acum_n_Total"]] <- cumsum(col_total$n)
      resultado_var[["acum_pct_Total"]] <- round(cumsum(col_total$pct), redondeo)
    }

    fila_total <- list(categoria = "Total")
    for (nivel in niveles_grupo) {
      n_nivel_total <- sum(resultado_var[[paste0("n_", nivel)]])
      fila_total[[paste0("n_", nivel)]] <- n_nivel_total
      fila_total[[paste0("pct_", nivel)]] <- 100
      if (acumuladas) {
        fila_total[[paste0("acum_n_", nivel)]] <- n_nivel_total
        fila_total[[paste0("acum_pct_", nivel)]] <- 100
      }
    }
    fila_total[["n_Total"]] <- sum(resultado_var[["n_Total"]])
    fila_total[["pct_Total"]] <- 100
    if (acumuladas) {
      fila_total[["acum_n_Total"]] <- sum(resultado_var[["n_Total"]])
      fila_total[["acum_pct_Total"]] <- 100
    }

    rbind(resultado_var, as.data.frame(fila_total, stringsAsFactors = FALSE))
  }

  # --- 4. Recorrer las variables de 'datos' y aplicar lo que corresponda ---
  tablas <- list()

  for (nombre_col in colnames(datos)) {

    v <- datos[[nombre_col]]

    if (is.null(grupo)) {
      tablas[[nombre_col]] <- tabla_simple_variable(nombre_col, v)
    } else {
      tablas[[nombre_col]] <- tabla_contingencia_variable(v, grupo)
    }
  }

  # --- 5. Ensamblar el resultado final segun el caso ---
  if (is.null(grupo)) {

    resultado <- do.call(rbind, tablas)
    rownames(resultado) <- NULL
    class(resultado) <- c("desc_cualitativa", "data.frame")
    return(resultado)

  } else {

    if (length(tablas) == 1) {
      resultado <- tablas[[1]]
      class(resultado) <- c("desc_cualitativa", "data.frame")
      return(resultado)
    } else {
      class(tablas) <- "desc_cualitativa_lista"
      return(tablas)
    }
  }
}

#' @export
print.desc_cualitativa <- function(x, ...) {
  cat("Tabla de frecuencias\n")
  cat("-----------------------\n")
  print.data.frame(x, row.names = FALSE)
}

#' @export
print.desc_cualitativa_lista <- function(x, ...) {
  for (nombre_var in names(x)) {
    cat("Variable:", nombre_var, "\n")
    cat("-----------------------\n")
    print.data.frame(x[[nombre_var]], row.names = FALSE)
    cat("\n")
  }
}

#' Gráfico de barras o de sectores a partir de un resumen de desc_cualitativa()
#'
#' Dibuja un gráfico de barras (por defecto) o de sectores a partir de
#' las frecuencias ya calculadas por \code{\link{desc_cualitativa}}, sin
#' necesitar los datos originales. Si el resumen incluye varias
#' variables, se dibuja un gráfico por cada una. Si incluye un grupo, se
#' dibujan barras agrupadas (o un gráfico de sectores por grupo).
#'
#' @param x Un objeto de clase "desc_cualitativa", devuelto por
#'   \code{\link{desc_cualitativa}} (con una sola variable, con o sin
#'   grupo).
#' @param tipo Tipo de gráfico: "barras" (por defecto) o "sectores".
#' @param color Colores a usar para las categorías. Si es NULL (por
#'   defecto), se genera automáticamente una paleta.
#' @param titulo Título del gráfico. Si es NULL (por defecto), se genera
#'   uno automático.
#' @param ... Argumentos adicionales pasados a \code{barplot()} o
#'   \code{pie()}.
#'
#' @return NULL de forma invisible. La función se usa por su efecto de
#'   dibujar el gráfico.
#' @export
#'
#' @examples
#' resultado <- c("Si", "No", "Si", "Si", "No", "Si", "Si", "No", "Si", "Si")
#' tabla <- desc_cualitativa(resultado)
#' plot(tabla)
#' plot(tabla, tipo = "sectores")
#'
#' set.seed(123)
#' diagnostico <- sample(c("Leve", "Moderado", "Grave"), 60, replace = TRUE)
#' sexo <- sample(c("Hombre", "Mujer"), 60, replace = TRUE)
#' tabla_grupo <- desc_cualitativa(diagnostico, grupo = sexo)
#' plot(tabla_grupo)
#' plot(tabla_grupo, tipo = "sectores")
plot.desc_cualitativa <- function(x, tipo = c("barras", "sectores"),
                                  color = NULL, titulo = NULL, ...) {

  tipo <- match.arg(tipo)
  es_grupo <- any(grepl("^n_", colnames(x)))

  if (es_grupo) {

    # --- Tabla de contingencia: categoria + n_<grupo1> + n_<grupo2> + ... ---
    tabla <- x[x[[1]] != "Total", , drop = FALSE]
    columnas_n <- setdiff(grep("^n_", colnames(tabla), value = TRUE), "n_Total")
    niveles_grupo <- sub("^n_", "", columnas_n)
    categorias <- tabla[[1]]

    matriz_n <- as.matrix(tabla[, columnas_n, drop = FALSE])
    rownames(matriz_n) <- categorias
    colnames(matriz_n) <- niveles_grupo

    if (is.null(color)) {
      color <- grDevices::hcl.colors(length(categorias), palette = "Set2")
    }

    if (tipo == "barras") {

      if (is.null(titulo)) titulo <- "Distribucion por grupo"
      graphics::barplot(matriz_n, beside = TRUE, col = color,
                        legend.text = categorias, main = titulo,
                        args.legend = list(x = "topright", bty = "n"), ...)

    } else {

      oldpar <- graphics::par(mfrow = c(1, length(niveles_grupo)))
      on.exit(graphics::par(oldpar))

      for (nivel in niveles_grupo) {
        tit <- if (is.null(titulo)) nivel else paste(titulo, "-", nivel)
        graphics::pie(matriz_n[, nivel], labels = categorias, col = color,
                      main = tit, ...)
      }
    }

  } else {

    # --- Tabla simple (con o sin varias variables apiladas) ---
    variables <- unique(x$variable)
    tabla <- x[x$categoria != "Total", , drop = FALSE]

    if (is.null(color)) {
      n_categorias <- length(unique(tabla$categoria))
      color <- grDevices::hcl.colors(n_categorias, palette = "Set2")
    }

    if (length(variables) > 1) {
      oldpar <- graphics::par(mfrow = grDevices::n2mfrow(length(variables)))
      on.exit(graphics::par(oldpar))
    }

    for (var in variables) {

      sub_tabla <- tabla[tabla$variable == var, , drop = FALSE]
      tit <- if (is.null(titulo)) var else titulo

      if (tipo == "barras") {
        graphics::barplot(sub_tabla$n, names.arg = sub_tabla$categoria,
                          col = color, main = tit, ylab = "n", ...)
      } else {
        graphics::pie(sub_tabla$n, labels = sub_tabla$categoria,
                      col = color, main = tit, ...)
      }
    }
  }

  invisible(NULL)
}
