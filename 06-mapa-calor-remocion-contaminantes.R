# ==========================================================================
# Ejercicio 06. Mapa de calor: remoción de contaminantes del agua según
# el adsorbente (matriz de remoción media por adsorbente y contaminante)
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
# Serie "ggplot" — Ejercicio 06
#
# Descripción: Un ejercicio con un mapa de calor de la familia de
#   gráficos de https://r-graph-gallery.com/ (sección Correlation y
#   Heatmap). Usamos mediciones de la remoción de cinco
#   contaminantes del agua (azul de metileno, fenol, plomo, cadmio y
#   cromo) por cuatro adsorbentes (carbón activado, biochar de cáscara
#   de naranja, zeolita natural y arcilla bentonítica). Todo se calcula
#   de cero: los datos van primero como mediciones (CSV) y cada
#   valor del mapa (la remoción media de cada celda, su desviación
#   estándar, la remoción media de cada adsorbente y el mejor
#   adsorbente para cada contaminante) se deriva de los datos.
#
# La adsorción y el agua: la adsorción es el proceso por el que un
#   contaminante disuelto en el agua se queda retenido en la superficie
#   de un material sólido, el adsorbente. Es una técnica de tratamiento
#   de aguas residuales: el agua contaminada se pone en contacto con el
#   adsorbente, el contaminante se adhiere a su superficie y el agua
#   sale más limpia. El carbón activado tiene una superficie interna
#   enorme y retiene muy bien compuestos orgánicos como los colorantes
#   y el fenol. La zeolita es un mineral con poros de tamaño uniforme
#   que intercambia iones, por eso retiene muy bien metales como el
#   plomo y el cadmio. El biochar y la bentonita son materiales de bajo
#   costo que también retienen contaminantes, aunque en menor medida.
#   Un mapa de calor muestra la matriz completa de un vistazo: cada
#   celda es una combinación adsorbente-contaminante y su color indica
#   cuánta remoción se logró, así se ve de inmediato qué adsorbente
#   funciona para cada contaminante.
#
# Datos: datos_remocion_contaminantes_adsorbentes.csv — porcentaje de
#   remoción de cada contaminante, n = 3 réplicas por celda (4
#   adsorbentes x 5 contaminantes = 20 celdas, 60 mediciones). La
#   remoción se midió en ensayos por lotes: 100 mL de agua con una
#   concentración inicial conocida de cada contaminante se agitaron con
#   0.5 g de adsorbente durante 2 h a 25 °C y pH 6.0; la concentración
#   final se midió por espectrofotometría (azul de metileno y fenol) o
#   por absorción atómica (plomo, cadmio y cromo). El porcentaje de
#   remoción es la concentración eliminada dividida entre la
#   concentración inicial, por cien.
#
# Objetivos de aprendizaje:
#   - Hacer un mapa de calor con ggplot2 usando geom_tile para mostrar
#     una matriz de valores: un adsorbente por columna y un
#     contaminante por fila.
#   - Escribir el valor numérico dentro de cada celda para que el mapa
#     se lea también sin depender solo del color.
#   - Calcular la remoción media y su desviación estándar por celda a
#     partir de las réplicas, y ordenar las filas y columnas por su
#     remoción media para que el patrón se vea con claridad.
#
# Requisitos: tidyverse.
#   Instálalo con: install.packages("tidyverse")
# ==========================================================================

# --------------------------------------------------------------------------
# 1. Cargar paquetes y definir estilo visual (paleta Evangelion / publicación)
# --------------------------------------------------------------------------
# Fijar codificación UTF-8 para que los acentos (ó, í) se dibujen bien en
# el gráfico. Si el sistema no tiene esa locale, no pasa nada: se sigue con
# la locale que ya tenga.
suppressWarnings(try(Sys.setlocale("LC_ALL", "C.UTF-8"), silent = TRUE))

library(tidyverse)

# Tema unificado de nivel publicación para mapas de calor
tema_publicacion_mapa <- function(base_size = 12) {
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
        margin = margin(t = 10)
      ),
      axis.title.y = element_text(
        face = "bold", size = base_size, color = "#1A1A1A",
        margin = margin(r = 10)
      ),
      axis.text.x = element_text(
        color = "#1A1A1A", size = base_size - 1, lineheight = 1.05
      ),
      axis.text.y = element_text(color = "#1A1A1A", size = base_size - 1),
      axis.ticks = element_line(color = "#1A1A1A", linewidth = 0.55),
      axis.ticks.length = unit(0.14, "cm"),
      panel.border = element_rect(color = "#1A1A1A", fill = NA, linewidth = 1.0),
      panel.grid = element_blank(),
      legend.title = element_text(
        face = "bold", size = base_size - 0.5, color = "#1A1A1A",
        margin = margin(b = 6)
      ),
      legend.text = element_text(size = base_size - 1, color = "#1A1A1A"),
      legend.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(14, 18, 12, 14)
    )
}

# --------------------------------------------------------------------------
# 2. Leer los datos (mediciones, formato largo)
# --------------------------------------------------------------------------
datos <- read_csv("datos_remocion_contaminantes_adsorbentes.csv", show_col_types = FALSE)

# Revisar los datos
glimpse(datos)
summary(datos$remocion_porcentaje)

# --------------------------------------------------------------------------
# 3. Remoción media por celda (todo calculado de los datos)
# --------------------------------------------------------------------------
# La remoción media de cada celda es el promedio de las tres réplicas
# medidas para esa combinación adsorbente-contaminante. La desviación
# estándar mide cuánto se separan las tres réplicas de su media: si es
# pequeña, las réplicas coinciden entre sí y la media es confiable.

celdas <- datos %>%
  group_by(adsorbente, contaminante) %>%
  summarise(
    n = n(),
    remocion_media = mean(remocion_porcentaje),
    desviacion = sd(remocion_porcentaje),
    minimo = min(remocion_porcentaje),
    maximo = max(remocion_porcentaje),
    .groups = "drop"
  )

print(celdas, n = 20)

# --------------------------------------------------------------------------
# 4. Remoción media por adsorbente y mejor adsorbente por contaminante
# --------------------------------------------------------------------------
# La remoción media de un adsorbente es el promedio de sus cinco
# celdas: resume qué tan bien funciona ese material en general. El
# mejor adsorbente para cada contaminante es el que tiene la remoción
# media más alta en esa fila: dice qué material conviene usar si el
# problema es un contaminante en particular.

por_adsorbente <- celdas %>%
  group_by(adsorbente) %>%
  summarise(
    remocion_media = mean(remocion_media),
    .groups = "drop"
  ) %>%
  arrange(desc(remocion_media))

print(por_adsorbente)

por_contaminante <- celdas %>%
  group_by(contaminante) %>%
  summarise(
    remocion_media = mean(remocion_media),
    .groups = "drop"
  ) %>%
  arrange(desc(remocion_media))

print(por_contaminante)

mejor_por_contaminante <- celdas %>%
  group_by(contaminante) %>%
  filter(remocion_media == max(remocion_media)) %>%
  select(contaminante, adsorbente, remocion_media)

print(mejor_por_contaminante)

# La celda con mayor y con menor remoción de toda la matriz, y la
# remoción media global de los 60 ensayos: se leen directo de los datos.
celda_max <- celdas %>% filter(remocion_media == max(remocion_media))
celda_min <- celdas %>% filter(remocion_media == min(remocion_media))
media_global <- mean(datos$remocion_porcentaje)

print(celda_max)
print(celda_min)
print(paste0("Remocion media global = ", round(media_global, 1), " %"))

# --------------------------------------------------------------------------
# 5. Ordenar filas y columnas por su remoción media (calculado de los datos)
# --------------------------------------------------------------------------
# Para que el patrón del mapa se vea con claridad, las filas
# (contaminantes) y las columnas (adsorbentes) se ordenan por su
# remoción media, de menor a mayor. El orden no se escribe a mano: se
# calcula de los datos con fct_reorder, así que si cambian las
# mediciones, el orden del mapa cambia con ellas.

# Etiquetas con acentos correctos en español y salto de línea simétrico para
# evitar rótulos inclinados en el eje X.
etiquetas_adsorbente <- c(
  "Carbon activado"                = "Carbón\nactivado",
  "Biochar de cascara de naranja"  = "Biochar de\ncáscara de naranja",
  "Zeolita natural"                = "Zeolita\nnatural",
  "Arcilla bentonitica"            = "Arcilla\nbentonítica"
)

celdas <- celdas %>%
  mutate(
    adsorbente_etiqueta = etiquetas_adsorbente[adsorbente],
    adsorbente_etiqueta = fct_reorder(adsorbente_etiqueta, remocion_media, .fun = mean),
    contaminante = fct_reorder(contaminante, remocion_media, .fun = mean)
  )

n_rep <- unique(celdas$n)

# --------------------------------------------------------------------------
# 6. Mapa de calor: remoción media por adsorbente y contaminante
# --------------------------------------------------------------------------
# Escala secuencial inspirada en Evangelion (lavanda claro → púrpura →
# magenta intenso → carmesí profundo), coherente con el estilo visual de
# publicación y con alta discriminación entre 45 % y 97 %.

grafica_mapa <- ggplot(
  celdas,
  aes(x = adsorbente_etiqueta, y = contaminante, fill = remocion_media)
) +
  geom_tile(color = "white", linewidth = 1.2) +
  geom_text(
    aes(
      label = sprintf("%.1f%%", remocion_media),
      color = remocion_media >= 72
    ),
    size = 4.2, fontface = "bold"
  ) +
  scale_fill_gradientn(
    colors = c("#F7F5FC", "#D8CEEE", "#8E7CC3", "#D81B7A", "#880E4F"),
    values = c(0.00, 0.45, 0.70, 0.88, 1.00),
    limits = c(0, 100),
    breaks = seq(0, 100, 25),
    name = "Remoción\nmedia (%)",
    guide = guide_colorbar(
      barwidth = unit(0.55, "cm"),
      barheight = unit(6.8, "cm"),
      frame.colour = "#1A1A1A",
      frame.linewidth = 0.7,
      ticks.colour = "#1A1A1A",
      ticks.linewidth = 0.6
    )
  ) +
  scale_color_manual(
    values = c("TRUE" = "white", "FALSE" = "#1A1A1A"),
    guide = "none"
  ) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  coord_fixed(ratio = 0.58) +
  labs(
    x = expression(bold("Adsorbente")),
    y = expression(bold("Contaminante")),
    title = "Remoción de contaminantes del agua según el adsorbente",
    subtitle = bquote(
      "Remoción media (%), " * italic("n") == .(n_rep) *
        " réplicas por celda (25 \u00b0C, pH 6.0)"
    )
  ) +
  tema_publicacion_mapa(base_size = 12)

print(grafica_mapa)
ggsave(
  "06_mapa_calor_remocion_contaminantes.png", grafica_mapa,
  width = 8.8, height = 5.4, dpi = 300, bg = "white"
)

# --------------------------------------------------------------------------
# Interpretación: mapa de calor (matriz adsorbente x contaminante)
# --------------------------------------------------------------------------
# - Eje X: adsorbente, una categoría por columna: carbón activado,
#   biochar de cáscara de naranja, zeolita natural y arcilla
#   bentonítica. No lleva unidades porque son nombres de materiales.
# - Eje Y: contaminante, una categoría por fila: azul de metileno,
#   fenol, plomo (Pb), cadmio (Cd) y cromo (Cr). No lleva unidades
#   porque son nombres de sustancias.
# - El color y el número de cada celda: remoción media en porcentaje
#   (%). El porcentaje es adimensional: es la concentración eliminada
#   dividida entre la concentración inicial, por cien.
# - Lo que se aprecia: el carbón activado es la columna más oscura:
#   remueve más del 87 % de cada contaminante, con una remoción media
#   de 91.8 %. Su mejor celda es el azul de metileno, con 96.8 % de
#   remoción media, y le siguen el plomo con 94.1 % y el cadmio con
#   91.5 %. La zeolita tiene un comportamiento desigual: con el plomo
#   llega a 92.9 % y con el cadmio a 88.5 %, casi como el carbón
#   activado, pero con el fenol cae a 45.9 %, la celda más clara de todo
#   el mapa. El biochar de cáscara de naranja es parejo: entre 68.5 %
#   (fenol) y 81.9 % (azul de metileno). La arcilla bentonítica es la
#   columna más clara en general, con una media de 69.1 %, aunque con
#   el plomo llega a 80.8 %. Por filas, el plomo es el contaminante que
#   más se remueve en promedio (86.8 %) y el fenol el que menos
#   (63.9 %). La remoción media global de los 60 ensayos es 77.0 %.
# - Qué significa: ningún adsorbente es igual de bueno para todo. El
#   carbón activado es la opción más segura cuando hay varios
#   contaminantes mezclados, porque remueve mucho de todos. La zeolita
#   es una buena opción de bajo costo cuando el problema son los
#   metales (plomo y cadmio), pero no sirve para el fenol. El fenol es
#   el contaminante más difícil de quitar en este ensayo: solo el
#   carbón activado supera el 85 % con él, mientras que los demás
#   materiales quedan entre 45.9 % y 68.5 %.

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - El mapa de calor muestra una matriz completa de un vistazo: aquí,
#   20 combinaciones adsorbente-contaminante. El color de cada celda
#   indica el valor y el número escrito dentro de la celda lo confirma,
#   así el mapa se lee también sin depender solo del color.
# - La remoción media de cada celda se calcula de las réplicas medidas:
#   es el promedio de los tres ensayos de esa combinación. La
#   desviación estándar de cada celda dice cuánto coinciden las
#   réplicas entre sí; en este ejercicio todas las celdas tienen una
#   desviación estándar menor de 2.1 puntos porcentuales, así que las
#   réplicas coinciden y las medias son confiables.
# - Ordenar las filas y las columnas por su remoción media hace visible
#   el patrón: los adsorbentes y los contaminantes quedan agrupados de
#   menor a mayor remoción, y se ve de inmediato qué materiales
#   funcionan mejor en general y para qué contaminante en particular.
# - Un mismo adsorbente no funciona igual para todo: el carbón activado
#   es el mejor para los cinco contaminantes, pero la zeolita casi lo
#   iguala con los metales (92.9 % con plomo y 88.5 % con cadmio),
#   mientras que con el fenol queda muy por debajo (45.9 %). Por eso,
#   para tratar un agua residual se elige el adsorbente según el
#   contaminante que se quiere quitar: el carbón activado cuando hay
#   una mezcla de contaminantes, y la zeolita cuando el problema son
#   sobre todo los metales.
