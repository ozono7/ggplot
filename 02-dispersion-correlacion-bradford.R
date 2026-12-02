# ==========================================================================
# Ejercicio 02. Dispersión y correlación: curva de calibración de Bradford
# (dispersión + recta de regresión)
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
# Serie "ggplot" — Ejercicio 02
#
# Descripción: Un ejercicio con gráficos de dispersión y correlación de la
#   familia de gráficos de https://r-graph-gallery.com/ (sección Correlation).
#   Usamos mediciones de absorbancia a 595 nm de estándares de
#   albúmina sérica bovina (BSA) para construir la curva de calibración del
#   ensayo de Bradford, un método colorimétrico para cuantificar proteína
#   total. Todo se calcula de cero: los datos van primero como mediciones
#   (CSV) y cada valor (correlación, pendiente, intercepto y R²) se
#   deriva de los datos.
#
# El ensayo de Bradford: el colorante azul de Coomassie se une a las
#   proteínas y cambia de color; la absorbancia a 595 nm crece con la
#   concentración de proteína. La curva de calibración relaciona la
#   absorbancia medida con la concentración conocida de los estándares, y
#   después permite estimar la concentración de una muestra desconocida a
#   partir de su absorbancia.
#
# Objetivos de aprendizaje:
#   - Hacer un gráfico de dispersión con ggplot2.
#   - Ajustar una recta de regresión lineal y calcular el coeficiente de
#     correlación de Pearson (r) y el coeficiente de determinación (R²).
#   - Interpretar la pendiente y el intercepto de la recta de calibración.
#
# Requisitos: tidyverse.
#   Instálalo con: install.packages("tidyverse")
#
# Datos: datos_absorbancia_bradford.csv — absorbancia a 595 nm de estándares
#   de BSA (0, 25, 50, 100, 200, 400, 600 y 800 µg/mL), n = 3 réplicas por
#   concentración. El estándar de 0 µg/mL es el blanco (solo reactivo, sin
#   proteína).
# ==========================================================================

# --------------------------------------------------------------------------
# 1. Cargar paquetes y definir estilo visual (paleta Evangelion / publicación)
# --------------------------------------------------------------------------
# Fijar codificación UTF-8 para que los acentos (ó, í, µ, ²) se dibujen bien
# en el gráfico. Si el sistema no tiene esa locale, no pasa nada: se sigue
# con la locale que ya tenga.
suppressWarnings(try(Sys.setlocale("LC_ALL", "C.UTF-8"), silent = TRUE))

library(tidyverse)

pal_eva <- c(
  control = "#90EE90",
  purpura = "#8E7CC3",
  magenta = "#FF1493",
  violeta = "#5E4396",
  lavanda = "#C5B4E3",
  tinta   = "#1A1A1A"
)

tema_publicacion <- function(base_size = 12) {
  theme_bw(base_size = base_size) +
    theme(
      plot.title = element_text(
        face = "bold", size = base_size + 2, hjust = 0.5,
        color = "#1A1A1A", margin = margin(b = 4)
      ),
      plot.subtitle = element_text(
        size = base_size - 0.5, hjust = 0.5,
        color = "#4A4A4A", margin = margin(b = 10)
      ),
      plot.title.position = "plot",
      axis.title.x = element_text(
        face = "bold", size = base_size, color = "#1A1A1A",
        margin = margin(t = 8)
      ),
      axis.title.y = element_text(
        face = "bold", size = base_size, color = "#1A1A1A",
        margin = margin(r = 8)
      ),
      axis.text = element_text(color = "#1A1A1A", size = base_size - 1),
      axis.ticks = element_line(color = "#1A1A1A", linewidth = 0.55),
      axis.ticks.length = unit(0.16, "cm"),
      panel.border = element_rect(color = "#1A1A1A", fill = NA, linewidth = 0.9),
      panel.grid.major = element_line(color = "gray84", linetype = "dotted", linewidth = 0.45),
      panel.grid.minor = element_blank(),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(14, 18, 12, 14)
    )
}

# --------------------------------------------------------------------------
# 2. Leer los datos (mediciones, formato largo)
# --------------------------------------------------------------------------
datos <- read_csv("datos_absorbancia_bradford.csv", show_col_types = FALSE)

# Revisar los datos
glimpse(datos)
summary(datos$absorbancia_595)

# --------------------------------------------------------------------------
# 3. Correlación y recta de regresión (todo calculado de los datos)
# --------------------------------------------------------------------------
# El coeficiente de correlación de Pearson (r) mide qué tan lineal es la
# relación entre concentración y absorbancia: r = 1 es una línea perfecta
# creciente. La recta de regresión (mínimos cuadrados) da la pendiente y el
# intercepto; R² dice qué proporción de la variación de la absorbancia se
# explica por la concentración.

prueba_cor <- cor.test(datos$concentracion_ug_ml, datos$absorbancia_595)
r_pearson <- unname(prueba_cor$estimate)
p_valor <- prueba_cor$p.value

modelo <- lm(absorbancia_595 ~ concentracion_ug_ml, data = datos)
pendiente <- coef(modelo)[["concentracion_ug_ml"]]
intercepto <- coef(modelo)[["(Intercept)"]]
r_cuadrado <- summary(modelo)$r.squared
n_total <- nrow(datos)

print(paste0("r de Pearson = ", round(r_pearson, 3)))
print(paste0("Pendiente = ", round(pendiente, 6), " unidades de absorbancia por µg/mL"))
print(paste0("Intercepto = ", round(intercepto, 3)))
print(paste0("R² = ", round(r_cuadrado, 3)))

# --------------------------------------------------------------------------
# 4. Gráfico de dispersión + recta de regresión
# --------------------------------------------------------------------------
# Cada punto es una medición (una réplica). La recta magenta es la recta
# de regresión ajustada a todos los puntos; la banda lavanda es su intervalo
# de confianza al 95 %. Las anotaciones estadísticas usan cursivas estándar
# de publicación (y, x, r, R², p, n).

etiqueta_ecuacion <- sprintf(
  "italic(y) == %.6f * italic(x) + %.3f",
  pendiente, intercepto
)
etiqueta_p <- if (p_valor < 0.001) {
  "italic(p) < 0.001"
} else {
  sprintf("italic(p) == %.3f", p_valor)
}
etiqueta_estad <- sprintf(
  "italic(r) == %.3f * ',' ~~ italic(R)^2 == %.3f * ',' ~~ %s",
  r_pearson, r_cuadrado, etiqueta_p
)

grafica_dispersion <- ggplot(
  datos,
  aes(x = concentracion_ug_ml, y = absorbancia_595)
) +
  geom_smooth(
    method = "lm", se = TRUE,
    color = pal_eva[["magenta"]], fill = pal_eva[["lavanda"]],
    alpha = 0.45, linewidth = 1.15
  ) +
  geom_point(
    shape = 21, size = 3.2, stroke = 0.75,
    fill = pal_eva[["purpura"]], color = pal_eva[["tinta"]],
    alpha = 0.92
  ) +
  annotate(
    "rect",
    xmin = 18, xmax = 345, ymin = 0.67, ymax = 0.85,
    fill = "white", color = pal_eva[["tinta"]], linewidth = 0.55, alpha = 0.92
  ) +
  annotate(
    "text",
    x = 34, y = 0.79, label = etiqueta_ecuacion, parse = TRUE,
    hjust = 0, size = 3.85, color = pal_eva[["tinta"]]
  ) +
  annotate(
    "text",
    x = 34, y = 0.715, label = etiqueta_estad, parse = TRUE,
    hjust = 0, size = 3.85, color = pal_eva[["violeta"]]
  ) +
  scale_x_continuous(
    limits = c(-25, 830),
    breaks = seq(0, 800, 200),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 0.90),
    breaks = seq(0, 0.8, 0.2),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    x = expression(bold("Concentración de BSA (" * mu * "g/mL)")),
    y = expression(bold("Absorbancia a 595 nm (") * bolditalic("A")[bold("595")] * bold(")")),
    title = "Curva de calibración de Bradford (BSA)",
    subtitle = bquote(
      "Regresión lineal con intervalo de confianza al 95 % (" *
        italic("n") == .(n_total) * " mediciones, 3 réplicas por estándar)"
    )
  ) +
  tema_publicacion(base_size = 12)

print(grafica_dispersion)
ggsave(
  "02_dispersion_bradford.png", grafica_dispersion,
  width = 8, height = 5, dpi = 300, bg = "white"
)

# --------------------------------------------------------------------------
# Interpretación: dispersión + recta de regresión
# --------------------------------------------------------------------------
# - Eje X: concentración de BSA en microgramos por mililitro (µg/mL). Es la
#   concentración conocida de cada estándar, de 0 (blanco) a 800 µg/mL.
# - Eje Y: absorbancia a 595 nm, adimensional (no tiene unidades: es una
#   medida de cuánta luz absorbe la muestra a 595 nm; crece cuando hay más
#   complejo colorante-proteína).
# - Lo que se aprecia: los puntos suben de forma ordenada de izquierda a
#   derecha, casi sobre una línea recta, y las tres réplicas de cada
#   concentración quedan muy juntas. La recta roja pasa por el centro de
#   los puntos y la banda gris (intervalo de confianza al 95%) es estrecha.
# - Qué significa: hay una relación lineal fuerte entre concentración y
#   absorbancia (r cercano a 1). La pendiente dice cuánto sube la
#   absorbancia por cada µg/mL de proteína; el intercepto es la absorbancia
#   del blanco (sin proteína). Con R² cercano a 1, la recta explica casi
#   toda la variación de la absorbancia, así que esta curva sirve para
#   estimar la concentración de una muestra desconocida a partir de su
#   absorbancia.

# --------------------------------------------------------------------------
# 5. Resumen numérico por concentración (calculado de los datos)
# --------------------------------------------------------------------------
resumen <- datos %>%
  group_by(concentracion_ug_ml) %>%
  summarise(
    n = n(),
    media = mean(absorbancia_595),
    desviacion = sd(absorbancia_595),
    minimo = min(absorbancia_595),
    maximo = max(absorbancia_595),
    .groups = "drop"
  )

print(resumen)

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - El gráfico de dispersión muestra la relación entre dos variables
#   numéricas: aquí, concentración de proteína (µg/mL) y absorbancia a
#   595 nm (adimensional). Cuando los puntos forman una línea, la relación
#   es lineal.
# - El coeficiente de correlación de Pearson (r) mide la fuerza de esa
#   relación lineal; R² dice qué proporción de la variación de la
#   absorbancia se explica por la concentración. Con r y R² cercanos a 1,
#   la curva de calibración es confiable para cuantificar proteína en
#   muestras desconocidas.
# - La pendiente de la recta es la sensibilidad del ensayo (cuánto cambia
#   la absorbancia por cada µg/mL) y el intercepto es la absorbancia del
#   blanco, el estándar sin proteína.
