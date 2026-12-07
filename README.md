# Cerebro: automated weekly public-safety reports (R)

> *Español:* flujo automatizado en R que produce cada semana los informes de seguridad y convivencia de Medellín: consulta las bases en AWS Athena, calcula indicadores y variaciones, genera mapas y tablas, y compila los PDF en LaTeX en paralelo.

**Cerebro** is the R pipeline I built to produce Medellín's weekly security and coexistence reports. One run queries the city's security data warehouse, computes indicators, builds maps and tables, and compiles more than 25 PDF reports (citywide, thematic and one per *comuna*) in parallel.

## In production

The reports are published every week by the Mayor's Office of Medellín on the [Security and Coexistence Information System (SISC) page](https://www.medellin.gov.co/es/secretaria-seguridad/sisc/), under **Dateos**: one citywide report and one per *comuna* and *corregimiento*, for 2025 and 2026. Two pages from the citywide report of 27 November 2026:

<table>
<tr>
<td width="50%"><img src="docs/dateo_resumen.png" alt="Summary: high-impact crime and enforcement, 2025 vs 2026"></td>
<td width="50%"><img src="docs/dateo_hurto_personas.png" alt="Theft from persons: trends, modality, weapon and variation map by neighborhood"></td>
</tr>
<tr>
<td><sub>Summary table: high-impact crime and enforcement, year to date vs. same period last year.</sub></td>
<td><sub>Theft from persons: monthly and yearly trends, modality, weapon, neighborhood variation map and breakdown by <i>comuna</i>.</sub></td>
</tr>
</table>

## What it does

1. **Cut-off date.** The reporting week ends on the last Friday before the run, computed automatically.
2. **Data extraction.** Functions `consultar_*()` query AWS Athena through ODBC (homicides, thefts, assaults, extortion, domestic violence, sexual crimes, 123 emergency calls, arrests, seizures, noise complaints and more). Connection settings live in environment variables (`.Renviron.example`); no credentials are stored in the repository.
3. **Cleaning and harmonization.** Functions `ajustar_*()` standardize neighborhood and *comuna* codes, coordinates and categories.
4. **Analytics.** Year-over-year variation, rolling weekly comparisons, breakdowns by modality, weapon, time of day, sex and age, and hot-spot maps.
5. **Geospatial layer.** `sf` with the city's official cartography (districts, *comunas*, neighborhoods, blocks, police quadrants) for heat maps and variation maps.
6. **Report rendering.** R Markdown + LaTeX templates, one per report, compiled in parallel by a task queue (`Paralelo.R`) so the 28 reports render concurrently.

## Reports produced

| Report | Content |
|---|---|
| Comunas (21 reports) | Accumulated year report per *comuna*: crime trends, variation, modality, enforcement |
| Hurtos | Theft by type (people, vehicles, motorcycles, businesses, homes, phones) |
| NIA | High-impact crime indicators |
| Convivencia | Fights, noise, drug use calls and police measures |
| Género | Gender-based violence, femicides, domestic violence |
| Violencias sexuales | Sexual crimes |
| Ruido | Noise complaints and concentration maps |
| Atlas operativo | Interventions and operations by district |
| Plan de visualización | Indicator dashboard inputs |

## Repository layout

| Path | Content |
|---|---|
| `Cerebro_2.0.R` | Weekly run: dates, data loading, harmonization, report queue |
| `Funciones.R` | ~5,000 lines of query, cleaning, analytics, mapping and export functions |
| `Paralelo.R` | Parallel task queue for report rendering |
| `Conexion.R` | Athena connection from environment variables |
| `Informes/<report>/` | Master script and R Markdown/LaTeX templates for each report |
| `Shapes/` | Public cartography of Medellín |

## Stack

R · tidyverse · sf · DBI/odbc · AWS Athena · arrow · gt · ggplot2 · R Markdown · LaTeX

## Notes

- The code cannot run without access to the institutional data warehouse; no data are included.
- Institutional logos and cover images were removed from the templates in this public version; the screenshots above come from the published reports.

Author: Juan David Trujillo
