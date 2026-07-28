
# be.unileon

Paquete de R con funciones de apoyo para la asignatura de Bioestadística
de la Universidad de León.

## Instalación

```r
install.packages("devtools")
devtools::install_github("tu_usuario/be.unileon")
```

## Funciones principales

- `ic_media()`, `ic_proporcion()`: intervalos de confianza
- `desc_cuantitativa()`, `desc_cualitativa()`: estadística descriptiva (con gráficos)
- `resumen_datos()`, `explorar_datos()`: resumen rápido de un dataset
- `test_normalidad()`, `test_homocedasticidad()`: comprobación de supuestos
- `t_test()`, `wilcoxon_test()`, `anova_test()`, `kruskal_test()`, `chi_cuadrado()`, `comparar_2_grupos()`, `comparar_grupos()`, `post_hoc()`: contraste de hipótesis
- `correlacion()`, `regresion_lineal()`, `regresion_logistica()`: relación entre variables (con gráficos)
