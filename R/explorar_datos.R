utils::globalVariables(".data")

#' Exploración rápida y completa de un dataset
#'
#' @description
#' Esta función proporciona un resumen exhaustivo de un data frame, mostrando
#' información sobre dimensiones, valores perdidos, tipos de variables y
#' estadísticas descriptivas. Opcionalmente, puede generar gráficos de
#' distribución y matrices de correlación.
#'
#' @details
#' La función realiza los siguientes análisis en orden:
#' \enumerate{
#'   \item \strong{Dimensiones del dataset}: Número de filas y columnas
#'   \item \strong{Valores perdidos}: Total de NAs y porcentaje por variable
#'   \item \strong{Tipos de variables}: Clasificación por clase (factor, numeric, etc.)
#'   \item \strong{Detalle por variable}: Para variables categóricas muestra frecuencias
#'         y porcentajes; para numéricas muestra estadísticos (media, mediana, cuartiles)
#'   \item \strong{Gráficos (opcional)}: Histogramas para variables numéricas y
#'         barras para categóricas
#'   \item \strong{Matriz de correlación (opcional)}: Matriz de Pearson y heatmap
#' }
#'
#' @param data Data frame o tibble a explorar
#' @param show_all Lógico. Si TRUE, muestra todas las variables
#' @param max_levels Número máximo de niveles únicos para considerar una variable como categórica
#' @param plots Lógico. Si TRUE, genera gráficos (requiere el paquete ggplot2)
#' @param correlation Lógico. Si TRUE, muestra matriz de correlación (requiere
#'   ggplot2 y reshape2)
#' @param max_vars_plot Número máximo de variables para graficar
#'
#' @return Un objeto de clase "exploracion_datos" (lista) con la información
#'   del dataset, devuelto de forma invisible tras imprimirse en consola.
#' @export
#'
#' @examples
#' datos <- data.frame(
#'   id = 1:100,
#'   genero = sample(c("M", "F"), 100, replace = TRUE),
#'   edad = sample(18:65, 100, replace = TRUE),
#'   ciudad = sample(c("Madrid", "Barcelona", "Valencia"), 100, replace = TRUE),
#'   ingreso = round(runif(100, 1000, 5000), 2),
#'   stringsAsFactors = FALSE
#' )
#'
#' explorar_datos(datos)
explorar_datos <- function(data,
                           show_all = FALSE,
                           max_levels = 15,
                           plots = FALSE,
                           correlation = FALSE,
                           max_vars_plot = 4) {

  # Verificar entrada
  if (!is.data.frame(data)) {
    stop("'data' debe ser un data frame")
  }

  # ============================================================
  # 1. INFORMACIÓN GENERAL
  # ============================================================

  cat("\n", rep("=", 70), "\n", sep = "")
  cat("          EXPLORACIÓN RÁPIDA DEL DATASET\n")
  cat(rep("=", 70), "\n\n", sep = "")

  # Dimensiones
  cat("📊 DIMENSIONES:\n")
  cat("  • Filas:", nrow(data), "\n")
  cat("  • Columnas:", ncol(data), "\n\n")

  # Resumen de missing
  missing_count <- colSums(is.na(data))
  total_missing <- sum(missing_count)
  missing_pct <- round(total_missing / (nrow(data) * ncol(data)) * 100, 2)

  cat("🔍 VALORES PERDIDOS (NA):\n")
  cat("  • Total de NAs:", total_missing, "\n")
  cat("  • Porcentaje global:", missing_pct, "%\n")

  if (any(missing_count > 0)) {
    cat("  • Variables con NAs:\n")
    vars_with_na <- missing_count[missing_count > 0]
    for (i in seq_along(vars_with_na)) {
      var_name <- names(vars_with_na)[i]
      na_count <- vars_with_na[i]
      na_pct <- round(na_count / nrow(data) * 100, 2)
      cat("    -", var_name, ":", na_count, "NAs (", na_pct, "%)\n", sep = "")
    }
  } else {
    cat("  • Sin valores perdidos\n")
  }
  cat("\n")

  # Tipos de variables
  cat("📋 TIPOS DE VARIABLES:\n")
  var_types <- sapply(data, function(x) class(x)[1])
  type_summary <- table(var_types)

  for (i in seq_along(type_summary)) {
    type_name <- names(type_summary)[i]
    type_count <- type_summary[i]
    cat("  •", type_name, ":", type_count, "variables\n")
  }
  cat("\n")

  # ============================================================
  # 2. DETALLE POR VARIABLE
  # ============================================================

  cat("📝 DETALLE DE VARIABLES:\n")
  cat(rep("-", 70), "\n", sep = "")

  n_vars <- ncol(data)
  if (!show_all && n_vars > 10) {
    mostrar <- 1:10
    cat("  (Mostrando primeras 10 de", n_vars, "variables)\n")
    cat(rep("-", 70), "\n", sep = "")
  } else {
    mostrar <- 1:n_vars
  }

  # Almacenar detalles para el resultado
  variable_details <- list()

  for (i in mostrar) {
    var_name <- names(data)[i]
    var_class <- class(data[[i]])[1]

    unique_vals <- unique(data[[i]])
    n_unique <- length(unique_vals)
    n_missing <- sum(is.na(data[[i]]))

    is_categorical <- var_class %in% c("factor", "character", "logical") ||
      (var_class %in% c("numeric", "integer") && n_unique <= max_levels)

    cat("\n  🔹", var_name, ":\n")
    cat("     • Tipo:", var_class, "\n")
    cat("     • Valores únicos:", n_unique, "\n")
    cat("     • Missing:", n_missing)

    if (n_missing > 0) {
      cat(" (", round(n_missing / nrow(data) * 100, 2), "%)\n", sep = "")
    } else {
      cat("\n")
    }

    # Guardar detalles
    variable_details[[var_name]] <- list(
      class = var_class,
      n_unique = n_unique,
      n_missing = n_missing,
      missing_pct = round(n_missing / nrow(data) * 100, 2)
    )

    # Mostrar valores para categóricas
    if (is_categorical && n_unique <= 20 && n_unique > 0) {
      freq_table <- table(data[[i]], useNA = "ifany")
      freq_rel <- prop.table(freq_table) * 100

      if (n_unique <= 10) {
        cat("     • Categorías:\n")
        for (j in seq_along(freq_table)) {
          val <- names(freq_table)[j]
          if (is.na(val)) val <- "<NA>"
          freq <- freq_table[j]
          pct <- round(freq_rel[j], 1)
          bar <- paste(rep("\u2588", min(round(pct / 2), 50)), collapse = "")
          cat("       -", val, ":", freq, "(", pct, "%) ", bar, "\n", sep = "")
        }
      } else {
        top_vals <- sort(freq_table, decreasing = TRUE)[1:5]
        cat("     • Principales categorías:\n")
        for (j in seq_along(top_vals)) {
          val <- names(top_vals)[j]
          if (is.na(val)) val <- "<NA>"
          freq <- top_vals[j]
          pct <- round(freq / sum(freq_table) * 100, 1)
          cat("       -", val, ":", freq, "(", pct, "%)\n", sep = "")
        }
        if (length(freq_table) > 5) {
          cat("       ... y", length(freq_table) - 5, "más\n")
        }
      }

      # Guardar frecuencias en detalles
      variable_details[[var_name]]$frequencies <- as.list(freq_table)
      variable_details[[var_name]]$frequencies_pct <- as.list(round(freq_rel, 2))

    } else if (var_class %in% c("numeric", "integer") && !is_categorical) {
      # Variables numéricas
      datos_validos <- data[[i]][!is.na(data[[i]])]
      if (length(datos_validos) > 0) {
        resumen_stats <- summary(datos_validos)
        media <- round(mean(datos_validos), 2)
        desv <- round(stats::sd(datos_validos), 2)

        cat("     • Estadísticos:\n")
        cat("       - Mín:", resumen_stats[1], "\n")
        cat("       - Q1:", resumen_stats[2], "\n")
        cat("       - Mediana:", resumen_stats[3], "\n")
        cat("       - Media:", media, "\n")
        cat("       - Q3:", resumen_stats[5], "\n")
        cat("       - Máx:", resumen_stats[6], "\n")
        cat("       - Desv. típica:", desv, "\n")

        # Guardar estadísticos
        variable_details[[var_name]]$stats <- list(
          min = as.numeric(resumen_stats[1]),
          q1 = as.numeric(resumen_stats[2]),
          median = as.numeric(resumen_stats[3]),
          mean = media,
          q3 = as.numeric(resumen_stats[5]),
          max = as.numeric(resumen_stats[6]),
          sd = desv
        )
      }
    }
  }

  if (!show_all && n_vars > 10) {
    cat("\n")
    cat(rep("-", 70), "\n", sep = "")
    cat("  • Usa show_all = TRUE para ver todas las variables\n")
  }

  cat(rep("-", 70), "\n", sep = "")

  # ============================================================
  # 3. GRÁFICOS (opcional)
  # ============================================================

  if (plots) {
    if (!requireNamespace("ggplot2", quietly = TRUE)) {
      warning("El paquete 'ggplot2' es necesario para generar graficos. ",
              "Instalalo con install.packages('ggplot2')")
    } else {

      cat("\n🎨 GENERANDO GRÁFICOS...\n\n")

      # Identificar tipos de variables
      vars_categoricas <- names(data)[sapply(data, function(x) {
        is.factor(x) || is.character(x) ||
          (is.numeric(x) && length(unique(stats::na.omit(x))) <= max_levels)
      })]

      vars_numericas <- names(data)[sapply(data, function(x) {
        is.numeric(x) && length(unique(stats::na.omit(x))) > max_levels
      })]

      # Gráficos para variables categóricas
      if (length(vars_categoricas) > 0) {
        cat("📊 Variables categóricas:\n")
        n_plot <- min(max_vars_plot, length(vars_categoricas))

        for (idx in 1:n_plot) {
          var <- vars_categoricas[idx]
          freq_table <- table(data[[var]], useNA = "ifany")
          freq_df <- as.data.frame(freq_table)
          names(freq_df) <- c("Categoria", "Frecuencia")

          # Reemplazar NA en la visualizacion
          freq_df$Categoria[is.na(freq_df$Categoria)] <- "<NA>"

          p <- ggplot2::ggplot(
            freq_df,
            ggplot2::aes(x = stats::reorder(.data$Categoria, -.data$Frecuencia),
                         y = .data$Frecuencia, fill = .data$Categoria)
          ) +
            ggplot2::geom_bar(stat = "identity", alpha = 0.7, show.legend = FALSE) +
            ggplot2::theme_minimal() +
            ggplot2::labs(title = paste("Distribucion de", var),
                          x = "", y = "Frecuencia") +
            ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
          print(p)

          if (idx < n_plot && interactive()) {
            readline(prompt = "Presiona Enter para ver el siguiente grafico...")
          }
        }

        if (length(vars_categoricas) > max_vars_plot) {
          cat("  (... y", length(vars_categoricas) - max_vars_plot,
              "variables categoricas mas)\n")
        }
      }

      # Gráficos para variables numéricas
      if (length(vars_numericas) > 0) {
        cat("\n📊 Variables numéricas:\n")
        n_plot <- min(max_vars_plot, length(vars_numericas))

        for (idx in 1:n_plot) {
          var <- vars_numericas[idx]
          p <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[var]])) +
            ggplot2::geom_histogram(fill = "darkgreen", alpha = 0.7, bins = 30) +
            ggplot2::theme_minimal() +
            ggplot2::labs(title = paste("Distribucion de", var),
                          x = var, y = "Frecuencia") +
            ggplot2::geom_vline(
              ggplot2::aes(xintercept = mean(.data[[var]], na.rm = TRUE)),
              color = "red", linetype = "dashed", linewidth = 1
            )
          print(p)

          if (idx < n_plot && interactive()) {
            readline(prompt = "Presiona Enter para ver el siguiente grafico...")
          }
        }

        if (length(vars_numericas) > max_vars_plot) {
          cat("  (... y", length(vars_numericas) - max_vars_plot,
              "variables numericas mas)\n")
        }
      }

      cat("\n✅ Gráficos generados\n")
    }
  }

  # ============================================================
  # 4. MATRIZ DE CORRELACIÓN (opcional)
  # ============================================================

  if (correlation) {
    if (!requireNamespace("ggplot2", quietly = TRUE)) {
      warning("El paquete 'ggplot2' es necesario para la matriz de correlacion")
    } else if (!requireNamespace("reshape2", quietly = TRUE)) {
      warning("El paquete 'reshape2' es necesario para la matriz de correlacion")
    } else {

      vars_numericas <- names(data)[sapply(data, function(x) {
        is.numeric(x) && length(unique(stats::na.omit(x))) > max_levels
      })]

      if (length(vars_numericas) >= 2) {
        cat("\n📈 MATRIZ DE CORRELACIÓN:\n")

        # Calcular correlacion
        cor_matrix <- stats::cor(data[vars_numericas], use = "complete.obs")

        # Mostrar matriz numerica
        cat("\nMatriz de correlaciones (Pearson):\n")
        print(round(cor_matrix, 3))

        # Heatmap
        cat("\nGenerando heatmap de correlaciones...\n")
        cor_melt <- reshape2::melt(cor_matrix)
        names(cor_melt) <- c("Var1", "Var2", "Correlacion")

        p <- ggplot2::ggplot(cor_melt, ggplot2::aes(x = .data$Var1, y = .data$Var2,
                                                    fill = .data$Correlacion)) +
          ggplot2::geom_tile() +
          ggplot2::scale_fill_gradient2(low = "red", mid = "white", high = "blue",
                                        midpoint = 0, limits = c(-1, 1)) +
          ggplot2::geom_text(ggplot2::aes(label = round(.data$Correlacion, 2)), size = 3) +
          ggplot2::theme_minimal() +
          ggplot2::labs(title = "Matriz de Correlacion") +
          ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                         axis.title = ggplot2::element_blank())
        print(p)

      } else {
        cat("\n⚠️ Se necesitan al menos 2 variables numericas para la matriz de correlacion\n")
      }
    }
  }

  # ============================================================
  # 5. FINALIZAR
  # ============================================================

  cat("\n✅ Exploración completada\n")

  # ============================================================
  # 6. CONSTRUIR Y DEVOLVER RESULTADO
  # ============================================================

  result <- list(
    dimensions = c(nrow(data), ncol(data)),
    missing = list(
      total = total_missing,
      percentage = missing_pct,
      by_variable = missing_count[missing_count > 0]
    ),
    variable_types = type_summary,
    variable_details = variable_details
  )

  class(result) <- "exploracion_datos"

  return(invisible(result))
}

#' Método de impresión para objetos de tipo exploracion_datos
#'
#' @param x Objeto de tipo exploracion_datos
#' @param ... Argumentos adicionales
#' @export
print.exploracion_datos <- function(x, ...) {
  cat("\n📦 Objeto de exploración de datos\n")
  cat("  • Dimensiones:", x$dimensions[1], "filas x", x$dimensions[2], "columnas\n")
  cat("  • Total NAs:", x$missing$total, "\n")
  cat("  • Tipos de variables:\n")
  for (i in seq_along(x$variable_types)) {
    cat("    -", names(x$variable_types)[i], ":", x$variable_types[i], "\n")
  }
  cat("\nUsa str() para ver todos los detalles\n")
}
