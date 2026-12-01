# ==========================================================================
# Ejercicio 07. Gráfico de pastel: composición proximal de la harina de
# amaranto (parte de un todo: qué fracción de 100 g corresponde a cada
# componente)
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
# Serie "ggplot" — Ejercicio 07
#
# Descripción: Un ejercicio con un gráfico de pastel de la familia de
#   gráficos de https://r-graph-gallery.com/ (sección Part of a whole).
#   Usamos la composición proximal de la harina de amaranto (Amaranthus
#   cruentus), un pseudocereal con alto contenido de proteína. Todo se
#   calcula de cero: los datos van primero como mediciones (CSV) y
#   cada valor del gráfico (el porcentaje medio de cada componente, su
#   desviación estándar y la suma de los porcentajes) se deriva de los
#   datos.
#
# La composición proximal y el amaranto: la composición proximal es el
#   conjunto de análisis básicos que describen de qué está hecho un
#   alimento: humedad, cenizas (minerales), proteína, lípidos (grasa),
#   fibra y carbohidratos. Se expresa en gramos por cada 100 g de
#   muestra, así que cada componente es también un porcentaje del total.
#   El amaranto es un pseudocereal originario de Mesoamérica: su
#   semilla tiene más proteína que los cereales comunes y una proteína
#   de buena calidad, con lisina, un aminoácido que escasea en el maíz
#   y el trigo. Por eso su harina se usa en tortillas, panes y
#   productos enriquecidos. Un gráfico de pastel muestra la
#   composición de un vistazo: cada rebanada es un componente y su
#   tamaño es proporcional a su porcentaje, así se ve de inmediato qué
#   parte del alimento es carbohidrato, qué parte es proteína y qué
#   parte son los componentes menores.
#
# Datos: datos_composicion_amaranto.csv — masa medida de cada
#   componente en gramos por cada 100 g de harina, n = 3 muestras
#   independientes de harina de amaranto. La humedad se midió por
#   secado en estufa a 105 °C hasta peso constante; las cenizas por
#   incineración en mufla a 550 °C; la proteína por el método de
#   Kjeldahl (nitrógeno total x 6.25); los lípidos por extracción con
#   Soxhlet; y la fibra por digestión ácido-alcalina. Los
#   carbohidratos no se miden directo: se calculan por diferencia,
#   restando de 100 g la suma de los otros cinco componentes medidos,
#   que es el procedimiento estándar del análisis proximal.
#
# Objetivos de aprendizaje:
#   - Hacer un gráfico de pastel con ggplot2 usando geom_col y
#     coord_polar para mostrar cómo se reparte un total entre sus
#     partes.
#   - Calcular los carbohidratos por diferencia y el porcentaje medio
#     de cada componente a partir de las tres muestras medidas, y
#     comprobar que la suma de los porcentajes es 100 %.
#   - Escribir el nombre y el porcentaje de cada componente junto a su
#     rebanada: dentro de la rebanada cuando es grande, y fuera de ella
#     con una línea guía cuando es pequeña, para que las etiquetas no
#     se encimen.
#
# Requisitos: tidyverse.
#   Instálalo con: install.packages("tidyverse")
# ==========================================================================

# --------------------------------------------------------------------------
# 1. Cargar paquetes
# --------------------------------------------------------------------------
# Fijar codificación UTF-8 para que los acentos (á, í) se dibujen bien en
# el gráfico. Si el sistema no tiene esa locale, no pasa nada: se sigue con
# la locale que ya tenga.
suppressWarnings(try(Sys.setlocale("LC_ALL", "C.UTF-8"), silent = TRUE))

library(tidyverse)

# --------------------------------------------------------------------------
# 2. Leer los datos (mediciones, formato largo)
# --------------------------------------------------------------------------
datos <- read_csv("datos_composicion_amaranto.csv", show_col_types = FALSE)

# Revisar los datos
glimpse(datos)
summary(datos$masa_g_por_100g)

# --------------------------------------------------------------------------
# 3. Carbohidratos por diferencia (calculado de los datos)
# --------------------------------------------------------------------------
# Los carbohidratos se calculan por diferencia: en cada muestra, 100 g
# menos la suma de los cinco componentes medidos (humedad, cenizas,
# proteína, lípidos y fibra). Es el procedimiento estándar del análisis
# proximal, porque los carbohidratos son una mezcla de almidón, azúcares
# y otros compuestos que no se miden con un solo análisis. El resultado
# se agrega como una fila más por muestra, así la tabla queda completa
# con los seis componentes.

carbohidratos <- datos %>%
  group_by(muestra) %>%
  summarise(
    masa_g_por_100g = 100 - sum(masa_g_por_100g),
    .groups = "drop"
  ) %>%
  mutate(componente = "carbohidratos")

datos_completos <- bind_rows(datos, carbohidratos) %>%
  arrange(muestra, componente)

print(datos_completos, n = 18)

# Comprobar que cada muestra suma 100 g: si alguna muestra no sumara
# 100, habría un error en las mediciones o en el cálculo.
suma_por_muestra <- datos_completos %>%
  group_by(muestra) %>%
  summarise(suma_g = sum(masa_g_por_100g), .groups = "drop")

print(suma_por_muestra)

# --------------------------------------------------------------------------
# 4. Porcentaje medio y desviación estándar por componente
# --------------------------------------------------------------------------
# Como cada medición está en gramos por cada 100 g de harina, el valor
# medido ya es un porcentaje del total. El porcentaje medio de cada
# componente es el promedio de las tres muestras. La desviación estándar
# mide cuánto se separan las tres muestras de su media: si es pequeña,
# las muestras coinciden entre sí y la media es confiable.

composicion <- datos_completos %>%
  group_by(componente) %>%
  summarise(
    n = n(),
    porcentaje_medio = mean(masa_g_por_100g),
    desviacion = sd(masa_g_por_100g),
    minimo = min(masa_g_por_100g),
    maximo = max(masa_g_por_100g),
    .groups = "drop"
  ) %>%
  arrange(desc(porcentaje_medio))

print(composicion)

# La suma de los porcentajes medios tiene que ser 100 %: es la
# comprobación de que el pastel representa el total completo.
suma_porcentajes <- sum(composicion$porcentaje_medio)
print(paste0("Suma de los porcentajes medios = ",
             round(suma_porcentajes, 2), " %"))

# El componente mayor y el menor, leídos directo de los datos.
mayor <- composicion %>% filter(porcentaje_medio == max(porcentaje_medio))
menor <- composicion %>% filter(porcentaje_medio == min(porcentaje_medio))
print(mayor)
print(menor)

# --------------------------------------------------------------------------
# 5. Gráfico de pastel: composición proximal media
# --------------------------------------------------------------------------
# Cada rebanada es un componente y su tamaño es proporcional a su
# porcentaje medio. Las rebanadas se ordenan de mayor a menor
# porcentaje, empezando arriba y siguiendo el sentido de las manecillas
# del reloj. Se usa una paleta de colores distintos para que cada
# componente se distinga sin depender de la leyenda.
#
# Etiquetas: las rebanadas grandes (carbohidratos, proteína y humedad)
# llevan su etiqueta dentro, en el centro de la rebanada. Las
# rebanadas pequeñas (lípidos, fibra y cenizas) son demasiado angostas
# para llevar el texto dentro sin que se encime, así que su etiqueta va
# fuera del pastel, unida a su rebanada con una línea guía. La posición
# de cada etiqueta se calcula de los datos: el apilado del pastel pone
# la última categoría en y = 0 (arriba) y crece en sentido horario, así
# que el centro de cada rebanada es su punto medio en la escala
# acumulada recorrida en orden inverso (y_medio). El lado (derecha o
# izquierda del pastel) decide la alineación del texto exterior. La
# etiqueta lleva el nombre del componente y su porcentaje medio con un
# decimal, calculados de las tres muestras.

colores <- c(
  "carbohidratos" = "#2A9D8F",
  "proteina"      = "#E9C46A",
  "humedad"       = "#457B9D",
  "lipidos"       = "#E76F51",
  "fibra"         = "#8E7CC3",
  "cenizas"       = "#999999"
)

# Nombres con acento para las etiquetas del gráfico.
nombres <- c(
  "carbohidratos" = "Carbohidratos",
  "proteina"      = "Proteína",
  "humedad"       = "Humedad",
  "lipidos"       = "Lípidos",
  "fibra"         = "Fibra",
  "cenizas"       = "Cenizas"
)

composicion <- composicion %>%
  mutate(
    componente = fct_reorder(componente, porcentaje_medio, .desc = TRUE),
    etiqueta = paste0(nombres[as.character(componente)], "\n",
                      sprintf("%.1f", porcentaje_medio), " %"),
    # Punto medio de la rebanada en la escala acumulada (0 a 100),
    # recorrida en orden inverso: es la posición angular de su centro.
    y_medio = rev(cumsum(rev(porcentaje_medio)) - rev(porcentaje_medio) / 2),
    # Ángulo desde arriba, en sentido horario: el lado derecho del
    # pastel tiene seno positivo y el izquierdo, negativo.
    angulo = 2 * pi * y_medio / sum(porcentaje_medio),
    hjust_fuera = ifelse(sin(angulo) >= 0, 0, 1)
  )

# Rebanadas grandes (etiqueta dentro) y pequeñas (etiqueta fuera).
etiquetas_dentro <- composicion %>% filter(porcentaje_medio >= 9)
etiquetas_fuera <- composicion %>% filter(porcentaje_medio < 9)

grafica_pastel <- ggplot(composicion,
                         aes(x = 1, y = porcentaje_medio,
                             fill = componente)) +
  geom_col(width = 2, color = "white", linewidth = 1) +
  geom_text(data = etiquetas_dentro,
            aes(x = 1, y = y_medio, label = etiqueta),
            size = 4.5) +
  geom_segment(data = etiquetas_fuera,
               aes(x = 2.05, xend = 2.25, y = y_medio, yend = y_medio),
               color = "#666666", linewidth = 0.6) +
  geom_text(data = etiquetas_fuera,
            aes(x = 2.32, y = y_medio, label = etiqueta,
                hjust = hjust_fuera),
            size = 4.5) +
  coord_polar(theta = "y", start = 0, clip = "off") +
  scale_fill_manual(values = colores, guide = "none") +
  xlim(0, 3.2) +
  labs(
    title = "Composición proximal de la harina de amaranto",
    subtitle = "Porcentaje medio (%), n = 3 muestras"
  ) +
  theme_void(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5))

print(grafica_pastel)
ggsave("07_pastel_composicion_amaranto.png", grafica_pastel, width = 8, height = 6, dpi = 300, bg = "white")

# --------------------------------------------------------------------------
# Interpretación: gráfico de pastel (parte de un todo)
# --------------------------------------------------------------------------
# - Ejes: un gráfico de pastel no tiene ejes X ni Y. Lo que se lee es
#   el tamaño de cada rebanada: el ángulo de la rebanada es
#   proporcional al porcentaje de ese componente en la harina.
# - Cada rebanada: un componente de la harina (carbohidratos, proteína,
#   humedad, lípidos, fibra y cenizas). El número de la etiqueta es el
#   porcentaje medio en % (gramos del componente por cada 100 g de
#   harina). El porcentaje es adimensional: es la masa del componente
#   dividida entre la masa total de la muestra, por cien.
# - Lo que se aprecia: los carbohidratos son la rebanada más grande, con
#   60.6 % de la harina, más de la mitad del total. Le sigue la
#   proteína, con 13.8 %, y después la humedad con 9.5 %. Los tres
#   componentes menores son los lípidos con 6.8 %, la fibra con 6.6 % y
#   las cenizas con 2.8 %, que juntas apenas suman 16.1 %. La suma de
#   los seis porcentajes medios es 100.0 %, así que el pastel
#   representa la harina completa. Las desviaciones estándar son
#   pequeñas (menores de 0.8 puntos porcentuales en los seis
#   componentes), así que las tres muestras coinciden entre sí y las
#   medias son confiables.
# - Qué significa: la harina de amaranto es sobre todo carbohidrato,
#   como cualquier harina de cereal o pseudocereal, pero su proteína
#   (13.8 %) es más alta que la de la harina de trigo (alrededor de
#   10-11 %) y que la del maíz (alrededor de 9 %), y es una proteína de
#   buena calidad porque aporta lisina. Por eso se usa para enriquecer
#   tortillas y panes: una parte de la harina de maíz o de trigo se
#   sustituye por harina de amaranto y el producto final queda con más
#   proteína. La humedad cercana al 10 % es normal en una harina
#   almacenada y las cenizas (2.8 %) reflejan su contenido de
#   minerales, más alto que el de las harinas refinadas.

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - El gráfico de pastel muestra cómo se reparte un total entre sus
#   partes: aquí, 100 g de harina de amaranto repartidos entre sus seis
#   componentes. El tamaño de cada rebanada es proporcional a su
#   porcentaje, así que de un vistazo se ve qué componente domina y
#   cuáles son menores. Las rebanadas grandes llevan su etiqueta
#   dentro; las pequeñas la llevan fuera, con una línea guía, porque
#   dentro no cabría el texto sin que se encime con el de la vecina.
# - Los carbohidratos se calculan por diferencia: 100 g menos la suma de
#   los cinco componentes medidos. Es el procedimiento estándar del
#   análisis proximal y es un valor calculado de los datos, no medido
#   directo, porque los carbohidratos son una mezcla que no se mide con
#   un solo análisis.
# - La suma de los porcentajes medios tiene que ser 100 %: es la
#   comprobación de que el pastel representa el total completo. En este
#   ejercicio la suma es 100.0 %, así que no falta ni sobra ningún
#   componente.
# - El pastel funciona bien cuando hay pocas partes y una domina con
#   claridad: aquí se ve de inmediato que los carbohidratos son más de
#   la mitad de la harina. Con muchas partes parecidas entre sí, el
#   pastel se vuelve difícil de leer y conviene usar un gráfico de
#   barras, como el del Ejercicio 03.
# - La desviación estándar de cada componente dice cuánto coinciden las
#   tres muestras entre sí: en este ejercicio todas son menores de 0.8
#   puntos porcentuales, así que las medias son confiables y el pastel
#   representa bien a las tres muestras.
