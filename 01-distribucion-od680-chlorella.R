# ==========================================================================
# Ejercicio 01. Distribución de OD680 en Chlorella vulgaris
# (histograma + densidad + violín)
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
# Serie "ggplot" — Ejercicio 01
#
# Descripción: Un ejercicio con gráficos de distribución (histograma,
#   densidad y violín) de la familia de gráficos de
#   https://r-graph-gallery.com/ (sección Distribution). Usamos mediciones
#   de densidad óptica (OD680) de Chlorella vulgaris cultivada con
#   luz azul, luz blanca (control) y luz roja. Todo se calcula de cero: los datos van primero
#   como mediciones (CSV) y cada valor se deriva de los datos.
#
# Nota sobre el diseño: este conjunto de datos solo tiene dos tratamientos
#   (luz azul y luz roja). No incluye un control con luz blanca, así que
#   la comparación es entre azul y roja, no contra un control. En un
#   experimento completo, el control con luz blanca sería necesario.
#
# Objetivos de aprendizaje:
#   - Hacer un histograma y una curva de densidad con ggplot2.
#   - Comparar dos tratamientos con un gráfico de violín + caja.
#   - Personalizar colores, títulos y tema para un gráfico claro.
#
# Requisitos: tidyverse.
#   Instálalo con: install.packages("tidyverse")
#
# Datos: datos_od680_chlorella.csv — OD680 de Chlorella vulgaris, días 0-10,
#   luz Azul, luz Blanca (control) y luz Roja, n = 3 réplicas por día y tratamiento.
# ==========================================================================

# --------------------------------------------------------------------------
# 1. Cargar paquetes y definir estilo visual (paleta Evangelion / publicación)
# --------------------------------------------------------------------------
suppressWarnings(try(Sys.setlocale("LC_ALL", "C.UTF-8"), silent = TRUE))

library(tidyverse)

# Paleta inspirada en Evangelion (Unidad 01) consistente con el estilo visual
# de publicación: verde neón (control), púrpura (azul), magenta (rojo) y
# bordes nítidos en negro (#1A1A1A).
pal_eva <- c(
  control = "#90EE90",
  purpura = "#8E7CC3",
  magenta = "#FF1493",
  violeta = "#5E4396",
  gris    = "#BDBDBD",
  tinta   = "#1A1A1A"
)

# Tema unificado de nivel publicación: simétrico, limpio y de alto contraste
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
      legend.title = element_text(face = "bold", size = base_size - 0.5, color = "#1A1A1A"),
      legend.text = element_text(size = base_size - 1, color = "#1A1A1A"),
      legend.background = element_rect(fill = "white", color = NA),
      legend.key = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(14, 18, 12, 14)
    )
}

# --------------------------------------------------------------------------
# 2. Leer los datos (mediciones, formato largo)
# --------------------------------------------------------------------------
datos <- read_csv("datos_od680_chlorella.csv", show_col_types = FALSE) %>%
  mutate(
    # Orden simétrico y lógico: Control (luz blanca) primero, luego Azul y Rojo
    tratamiento = factor(
      tratamiento,
      levels = c("Blanco", "Azul", "Rojo"),
      labels = c("Control\n(luz blanca)", "Luz azul", "Luz roja")
    )
  )

# Revisar los datos
glimpse(datos)
summary(datos$od680)

n_total <- nrow(datos)
mediana_global <- median(datos$od680)
n_por_grupo <- datos %>% count(tratamiento) %>% pull(n) %>% unique()

# --------------------------------------------------------------------------
# 3. Histograma + densidad de OD680 (todas las mediciones)
# --------------------------------------------------------------------------
# ¿Cómo se distribuyen las mediciones de OD680? Un histograma muestra la
# forma de la distribución; la curva de densidad la suaviza. Como los datos
# mezclan todos los días (0-10), la mayoría de los valores están cerca de
# cero (días iniciales) y hay una cola larga hacia valores altos (días
# finales). Eso es esperable en datos de crecimiento.

grafica_hist <- ggplot(datos, aes(x = od680)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 20, fill = pal_eva[["purpura"]], color = pal_eva[["tinta"]],
    linewidth = 0.45, alpha = 0.85
  ) +
  geom_density(color = pal_eva[["magenta"]], linewidth = 1.25) +
  geom_vline(
    xintercept = mediana_global,
    linetype = "dashed", color = pal_eva[["violeta"]], linewidth = 0.8
  ) +
  annotate(
    "text",
    x = mediana_global + 0.06, y = 2.45,
    label = sprintf("Mediana = %.2f", mediana_global),
    hjust = 0, size = 3.8, fontface = "bold", color = pal_eva[["violeta"]]
  ) +
  scale_x_continuous(
    breaks = seq(0, 2.5, 0.5),
    expand = expansion(mult = c(0.02, 0.03))
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    x = expression(bold("Densidad óptica (" * OD[680] * ")")),
    y = expression(bold("Densidad de probabilidad")),
    title = expression(
      bold("Distribución de ") * bold(OD[680]) *
        bold(" en ") * bolditalic("Chlorella vulgaris")
    ),
    subtitle = bquote(
      "Histograma y curva de densidad (" * italic("n") == .(n_total) *
        " mediciones, días 0-10)"
    )
  ) +
  tema_publicacion(base_size = 12)

print(grafica_hist)
ggsave(
  "01_histograma_od680.png", grafica_hist,
  width = 8, height = 5, dpi = 300, bg = "white"
)

# --------------------------------------------------------------------------
# Interpretación: histograma + densidad de OD680
# --------------------------------------------------------------------------
# - Eje X: densidad óptica (OD680), adimensional (no tiene unidades: es
#   una medida de cuánta luz absorbe el cultivo a 680 nm, y crece cuando
#   hay más células). Va de 0 (cultivo casi sin células) a poco más de 2
#   (cultivo denso).
# - Eje Y: densidad (de probabilidad), adimensional. No es un conteo: es
#   la altura de la distribución. La altura de cada barra dice qué tan
#   frecuentes son los valores en ese rango; la curva magenta (densidad)
#   suaviza el histograma.
# - Lo que se aprecia: la mayoría de las mediciones están cerca de cero
#   (la barra más alta, a la izquierda) y hay una cola larga hacia la
#   derecha (valores altos, hasta ~2.2). La distribución está sesgada a
#   la derecha: no es simétrica.
# - Qué significa: esto es esperable porque los datos mezclan todos los
#   días (0-10). Los días iniciales tienen OD680 casi cero y los días
#   finales tienen OD680 alto. El histograma junta todas las fases de
#   crecimiento en una sola distribución, por eso se ve ese pico a la
#   izquierda y la cola a la derecha.

# --------------------------------------------------------------------------
# 4. Violín + caja + puntos: OD680 por tratamiento de luz
# --------------------------------------------------------------------------
# El gráfico de violín muestra la forma de la distribución por tratamiento;
# la caja muestra mediana y cuartiles; los puntos son las mediciones.

grafica_violin <- ggplot(datos, aes(x = tratamiento, y = od680, fill = tratamiento)) +
  geom_violin(
    trim = TRUE, alpha = 0.72,
    color = pal_eva[["tinta"]], linewidth = 0.65, width = 0.8
  ) +
  geom_boxplot(
    width = 0.16, fill = "white", color = pal_eva[["tinta"]],
    linewidth = 0.65, outlier.shape = NA
  ) +
  geom_point(
    aes(fill = tratamiento),
    shape = 21, size = 1.9, stroke = 0.45, color = pal_eva[["tinta"]],
    alpha = 0.85,
    position = position_jitter(width = 0.08, height = 0, seed = 42)
  ) +
  scale_fill_manual(values = c(
    "Control\n(luz blanca)" = pal_eva[["control"]],
    "Luz azul"              = pal_eva[["purpura"]],
    "Luz roja"              = pal_eva[["magenta"]]
  )) +
  scale_y_continuous(
    breaks = seq(0, 2.5, 0.5),
    limits = c(0, 2.35),
    expand = expansion(mult = c(0.02, 0.03))
  ) +
  labs(
    x = expression(bold("Tratamiento de luz")),
    y = expression(bold("Densidad óptica (" * OD[680] * ")")),
    title = expression(
      bold(OD[680]) * bold(" de ") * bolditalic("Chlorella vulgaris") *
        bold(" por tratamiento de luz")
    ),
    subtitle = bquote(
      "Violín, diagrama de caja y mediciones individuales (" *
        italic("n") == .(n_por_grupo) * " por tratamiento)"
    )
  ) +
  tema_publicacion(base_size = 12) +
  theme(legend.position = "none")

print(grafica_violin)
ggsave(
  "01_violin_od680_por_luz.png", grafica_violin,
  width = 8, height = 5, dpi = 300, bg = "white"
)

# --------------------------------------------------------------------------
# Interpretación: violín + caja + puntos por tratamiento de luz
# --------------------------------------------------------------------------
# - Eje X: tratamiento de luz (Azul, Blanco o Rojo). No es una cantidad,
#   son tres grupos.
# - Eje Y: densidad óptica (OD680), adimensional, igual que arriba (0 =
#   casi sin células, 2 = cultivo denso).
# - Lo que se aprecia: cada violín muestra la forma de la distribución de
#   un tratamiento. La parte ancha del violín es donde se concentran más
#   mediciones. La caja blanca dentro muestra la mediana (línea del medio)
#   y el 50% central de los datos. Los puntos son las mediciones.
#   El violín azul es más alto y más ancho arriba; el blanco (control)
#   queda en medio y el rojo queda abajo: la azul tiene los valores
#   mayores, la blanca los intermedios y la roja los menores.
# - Qué significa: en conjunto, la luz azul da valores de OD680 más altos
#   (mayor crecimiento) que el control con luz blanca, y la luz roja da
#   valores más bajos que el control. La dispersión (el alto del violín
#   y de los puntos) refleja que los valores varían entre días, porque el
#   cultivo crece con el tiempo.

# --------------------------------------------------------------------------
# 5. Resumen numérico por tratamiento (calculado de los datos)
# --------------------------------------------------------------------------
resumen <- datos %>%
  group_by(tratamiento) %>%
  summarise(
    n = n(),
    media = mean(od680),
    mediana = median(od680),
    desviacion = sd(od680),
    minimo = min(od680),
    maximo = max(od680),
    .groups = "drop"
  )

print(resumen)

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - El histograma y la densidad muestran la forma de la distribución de OD680.
#   La OD680 es adimensional (no tiene unidades) y crece cuando hay más
#   células: 0 es casi sin células y 2 es un cultivo denso.
# - El violín compara la distribución entre los tres tratamientos: la luz
#   azul llega más alto (mayor crecimiento) que el control con luz blanca,
#   y la luz roja queda por debajo del control.
