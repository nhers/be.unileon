#' Prueba de normalidad de Shapiro-Wilk
#'
#' Aplica el test de Shapiro-Wilk a una o varias variables numéricas, para
#' comprobar si siguen (o no) una distribución normal. Permite además
#' estratificar el análisis por una variable cualitativa.
#'
#' @param x Vector numérico, o un data.frame/matrix con varias variables
#'   numéricas (cada una se analiza por separado). Las columnas no
#'   numéricas de un data.frame se ignoran automáticamente (con un aviso).
#' @param grupo Vector opcional (factor, character o numérico) con el que
#'   estratificar los resultados. Debe tener la misma longitud que \code{x}
#'   (o el mismo número de filas si \code{x} es un data.frame/matrix).
#' @param alfa Nivel de significación para decidir si se rechaza la
#'   normalidad (por defecto 0.05). Si el p-valor es menor que \code{alfa},
#'   se concluye que la variable NO sigue una distribución normal.
#' @param na.rm Lógico. Si es TRUE (por defecto), se eliminan los NA de
#'   cada variable (y grupo) antes de aplicar el test.
#' @param redondeo Número de decimales a mostrar en el estadístico W y el
#'   p-valor (por defecto 4).
#'
#' @return Un data.frame (de clase "test_normalidad") con una fila por
#'   variable (y por grupo, si se indica \code{grupo}), con las columnas:
#'   variable, grupo (si procede), n, w (estadístico de Shapiro-Wilk),
#'   p_valor, normal (Si/No, según \code{alfa}) y nota (avisos, por
#'   ejemplo si n < 3 o n > 5000, casos en los que el test no se puede
#'   aplicar).
#' @export
#'
#' @examples
#' # Una sola variable
#' set.seed(123)
#' edad <- rnorm(50, mean = 40, sd = 12)
#' test_normalidad(edad)
#'
#' # Una variable claramente no normal
#' ingresos <- rexp(50, rate = 0.1)
#' test_normalidad(ingresos)
#'
#' # Estratificada por un grupo
#' sexo <- sample(c("Hombre", "Mujer"), 50, replace = TRUE)
#' test_normalidad(edad, grupo = sexo)
#'
#' # Varias variables a la vez
#' datos <- data.frame(edad = edad, ingresos = ingresos)
#' test_normalidad(datos)
test_normalidad <- function(x, grupo = NULL, alfa = 0.05, na.rm = TRUE,
                            redondeo = 4) {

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

  # --- 2. Validar grupo ---
  if (!is.null(grupo)) {
    if (length(grupo) != n_filas) {
      stop("'grupo' debe tener la misma longitud (numero de filas) que 'x'.")
    }
    grupo <- as.factor(grupo)
  }

  # --- 3. Funcion interna: Shapiro-Wilk de un vector ---
  calcular_shapiro <- function(v) {

    if (na.rm) v <- v[!is.na(v)]
    n <- length(v)

    if (n < 3) {
      return(list(n = n, w = NA_real_, p_valor = NA_real_,
                  nota = "n < 3: test no aplicable"))
    }

    if (n > 5000) {
      return(list(n = n, w = NA_real_, p_valor = NA_real_,
                  nota = "n > 5000: test no aplicable (usa otra prueba)"))
    }

    test <- stats::shapiro.test(v)
    list(n = n, w = as.numeric(test$statistic), p_valor = test$p.value,
         nota = "")
  }

  # --- 4. Acumular resultados en vectores (evita problemas con rbind) ---
  col_variable <- character(0)
  col_grupo <- character(0)
  col_n <- numeric(0)
  col_w <- numeric(0)
  col_p <- numeric(0)
  col_normal <- character(0)
  col_nota <- character(0)

  agregar_fila <- function(nombre_col, nivel, res) {
    col_variable[length(col_variable) + 1] <<- nombre_col
    if (!is.null(grupo)) {
      col_grupo[length(col_grupo) + 1] <<- nivel
    }
    col_n[length(col_n) + 1] <<- res$n
    col_w[length(col_w) + 1] <<- res$w
    col_p[length(col_p) + 1] <<- res$p_valor

    normal_txt <- if (is.na(res$p_valor)) {
      NA_character_
    } else if (res$p_valor < alfa) {
      "No"
    } else {
      "Si"
    }
    col_normal[length(col_normal) + 1] <<- normal_txt
    col_nota[length(col_nota) + 1] <<- res$nota
  }

  for (nombre_col in colnames(datos)) {

    v <- datos[[nombre_col]]

    if (is.null(grupo)) {

      res <- calcular_shapiro(v)
      agregar_fila(nombre_col, NA, res)

    } else {

      for (nivel in levels(grupo)) {
        v_grupo <- v[grupo == nivel]
        res <- calcular_shapiro(v_grupo)
        agregar_fila(nombre_col, nivel, res)
      }
    }
  }

  # --- 5. Construir el data.frame final de una sola vez ---
  if (is.null(grupo)) {
    resultado <- data.frame(
      variable = col_variable,
      n = col_n,
      w = round(col_w, redondeo),
      p_valor = round(col_p, redondeo),
      normal = col_normal,
      nota = col_nota,
      stringsAsFactors = FALSE
    )
  } else {
    resultado <- data.frame(
      variable = col_variable,
      grupo = col_grupo,
      n = col_n,
      w = round(col_w, redondeo),
      p_valor = round(col_p, redondeo),
      normal = col_normal,
      nota = col_nota,
      stringsAsFactors = FALSE
    )
  }

  attr(resultado, "alfa") <- alfa
  class(resultado) <- c("test_normalidad", "data.frame")
  return(resultado)
}

#' @export
print.test_normalidad <- function(x, ...) {
  cat("Test de normalidad (Shapiro-Wilk)\n")
  cat("Nivel de significacion (alfa):", attr(x, "alfa"), "\n")
  cat("-------------------------------------------\n")
  print.data.frame(x, row.names = FALSE, na.print = "-")
}
