# Visualización avanzada de la producción mundial de cacao con FAOSTAT

![R](https://img.shields.io/badge/R-4.x-276DC3?logo=r&logoColor=white)
![ggplot2](https://img.shields.io/badge/ggplot2-visualización-1A73E8)

Serie de gráficos sobre la producción, el rendimiento y el área cosechada de granos de cacao entre 2000 y 2021, a nivel de regiones y de países, con datos de la FAO.

## Gráficos

| Indicador | Gráfico de pendiente por región (2000-2021) | Mapa mundial 2021 | Barras por país |
|---|---|---|---|
| Producción (t) | ✓ | ✓ | ✓ |
| Rendimiento (hg/ha) | ✓ | ✓ | ✓ |
| Área cosechada (ha) | ✓ | ✓ | ✓ |

- **Gráficos de pendiente** (`CGPfunctions::newggslopegraph`) para comparar la evolución de África, América, Asia y Oceanía.
- **Mapas coropléticos** (`sf` + `rnaturalearth`) con la participación de cada país en el total mundial y etiquetas sin superposición (`ggrepel`).
- **Barras apiladas** para comparar a los principales países en los últimos años.

## Qué demuestra

- Limpieza y reestructuración de datos de FAOSTAT con `tidyverse`.
- Cartografía temática con datos espaciales.
- Elección del tipo de gráfico según la pregunta: evolución, distribución geográfica y comparación entre países.

## Ejecución

```r
install.packages(c("openxlsx", "xlsx", "tidyverse", "sf", "rnaturalearth", "countrycode",
                   "ggrepel", "CGPfunctions", "gridExtra", "viridis", "hrbrthemes"))
source("Graph_cr.R")
```

Ejecuta el script desde la raíz del repositorio para que encuentre los archivos de datos.

## Estructura

```
.
├── Graph_cr.R
├── FAOSTAT_data.xlsx       # datos por país
└── FAOSTAT_data_reg.xlsx   # datos por región
```

## Fuente de datos

FAO, FAOSTAT, Cultivos y productos de ganadería: https://www.fao.org/faostat/es/#data/QCL
