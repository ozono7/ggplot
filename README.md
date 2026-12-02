# ggplot — Ejercicios con ggplot2

Ejercicios con `ggplot2`, uno por cada tipo de gráfico de
[r-graph-gallery.com](https://r-graph-gallery.com/), aplicados a química, bioquímica,
microalgas, biotecnología ambiental y estadística. Los temas varían:
no todo es microalgas ni luz azul y roja.

**Autor:** Dr. José Juan Torres Martínez  
**Docente de Ciencias Químicas, UASLP**

## Reglas y estándar visual

- Todo calculado **de cero**: los datos van primero como mediciones
  (CSV) y cada valor se deriva de los datos; nunca parámetros pre-cocinados.
- Todos los scripts exportan sus gráficos al final con `ggsave()` **activo**
  (nunca comentado), PNG, 300 dpi, fondo blanco.
- **Estilo de publicación unificado (paleta Evangelion · Unidad 01):**
  verde neón (`#90EE90`), púrpura (`#8E7CC3`), violeta (`#5E4396`), magenta (`#FF1493`),
  lavanda (`#C5B4E3`), ámbar (`#FF9F1C`) y bordes nítidos (`#1A1A1A`), con tipografía
  simétrica y cursivas científicas nativas (`expression()` / `bquote()`).

## Ejercicios

| # | Archivo | Tipo de gráfico |
|---|---|---|
| 01 | `01-distribucion-od680-chlorella.R` | Distribución: histograma + densidad + violín ($\text{OD}_{680}$ de *Chlorella vulgaris*) |
| 02 | `02-dispersion-correlacion-bradford.R` | Dispersión y correlación: curva de calibración de Bradford (BSA, $A_{595}$) |
| 03 | `03-barras-ranking-adsorcion-azul-metileno.R` | Barras y ranking: adsorción de azul de metileno por adsorbente (capacidad *q* en mg/g) |
| 04 | `04-lineas-evolucion-fermentacion-etanol.R` | Líneas y evolución: fermentación alcohólica con *Saccharomyces cerevisiae* (glucosa y etanol en el tiempo) |
| 05 | `05-caja-violin-actividad-amilasa-ph.R` | Caja y violín: actividad de la $\alpha$-amilasa según el pH (mediana, cuartiles y forma de la distribución por grupo) |
| 06 | `06-mapa-calor-remocion-contaminantes.R` | Mapa de calor: remoción de contaminantes del agua según el adsorbente (remoción media por celda, 4 adsorbentes × 5 contaminantes) |
| 07 | `07-pastel-composicion-amaranto.R` | Pastel (parte de un todo): composición proximal de la harina de amaranto (*Amaranthus cruentus*, porcentaje medio, *n* = 3 muestras) |
