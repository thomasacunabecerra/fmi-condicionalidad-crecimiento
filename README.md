# Condicionalidad del FMI y crecimiento económico

¿La cantidad de condiciones vinculantes que impone el FMI se relaciona con el crecimiento de los países bajo programa? Panel de 197 países, 1980–2019.

**Resultado.** Diez condiciones más se asocian con 0,2 a 0,3 puntos más de crecimiento en el mismo año, pero la diferencia está entre tener o no tener condiciones, no en cuántas son. El año electoral resultó una restricción de exclusión débil, así que el Heckit no permite descartar sesgo de selección. Informe: [`informe/informe.pdf`](informe/informe.pdf). Diferencias con la versión de julio: [`CAMBIOS.md`](CAMBIOS.md). Tabla completa de robustez (once variantes): [`resultados/tablas/robustez.csv`](resultados/tablas/robustez.csv).

## Reproducir

En R, una sola vez:

```r
install.packages(c("dplyr","tidyr","readxl","lubridate","sandwich","lmtest","sampleSelection","ggplot2"))
```

Después, desde la carpeta del repositorio:

```
Rscript run_all.R
```

Si hay `pdflatex`, también recompila el informe. Probado con R 4.3.3.

| Script | Qué hace |
|---|---|
| `R/00_funciones.R` | Estimadores, bootstrap por país y exportación a LaTeX |
| `R/01_panel.R` | Construye el panel desde los archivos crudos |
| `R/01b_descargar_weo.R` | Opcional: baja una versión nueva del WEO (cambia los resultados) |
| `R/02_replica.R` | Reproduce la versión de julio y mide el efecto de cada corrección |
| `R/03_estimacion.R` | Estimaciones principales y robustez |
| `R/04_figuras.R` | Gráficos |

Las estimaciones del informe se exportan desde el código.

## Datos

| Archivo en `datos/crudos/` | Fuente | Licencia |
|---|---|---|
| `IMFMonitor_*` | [IMF Monitor](https://www.imfmonitor.org/conditionality), Kentikelenis y Stubbs (2023) | CC BY 4.0 |
| `DPI2023.xlsx` | [BID, DPI 2023](https://doi.org/10.60966/8tx1xs4i), Cruz et al. (2026) | CC BY 4.0 |
| `backbone_macro_weo.csv` | Source: International Monetary Fund, [World Economic Outlook](https://www.imf.org/external/datamapper/datasets/WEO). Descarga del 13/7/2026; cinco series reunidas en un solo archivo | [Términos de uso del FMI](https://www.imf.org/en/about/copyright-and-terms) |

`datos/entregado/` guarda el panel de la versión de julio, que se usa solo en la réplica.

## Autoría

Thomas J. Acuña Becerra (FCE-UNC). Revisa y amplía el trabajo final de Econometría II realizado con Mauricio Perlo y Gonzalo M. Diaz Mac William (julio de 2026). Con asistencia de IA (Claude, de Anthropic) en programación, auditoría y redacción.

## Licencia

El código (`R/` y `run_all.R`) se distribuye bajo licencia [MIT](LICENSE). El informe puede compartirse y citarse con atribución ([CC BY 4.0](https://creativecommons.org/licenses/by/4.0/deed.es)). Los datos conservan la licencia de cada fuente, indicada en la tabla de arriba. Los archivos de `datos/procesados/` y `datos/entregado/` son transformaciones propias de esos datos.
