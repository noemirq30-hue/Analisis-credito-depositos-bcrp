# Concentración e intermediación financiera regional en el Perú (BCRP 2015-2026)

Evaluación final, Módulo IV (R Studio). Análisis descriptivo con datos públicos del BCRP.

**Integrantes:** _Aranda Hurtado Avid Jose y Rodrigo Quinto Noemi Julia_

## Problema / oportunidad

El crédito del sistema financiero está muy concentrado en Lima. Fuera de Lima y Callao hay departamentos donde **el crédito local es menor que los depósitos locales** (ratio crédito/depósitos < 1): el ahorro de la región no se presta en la región. Ese es el segmento priorizado, y la oportunidad es expandir el crédito regional con ese ahorro disponible.

## Datos

Fuente: BCRPData, series mensuales por departamento, fin de periodo, millones de S/ (moneda nacional, moneda extranjera y total).

- Crédito directo del sistema financiero al sector privado por departamentos: https://estadisticas.bcrp.gob.pe/estadisticas/series/mensuales/credito-directo-del-sistema-financiero-al-sector-privado-por-departamentos
  - Ejemplo de serie (Huánuco, total): https://estadisticas.bcrp.gob.pe/estadisticas/series/mensuales/resultados/RD13589DM/html
- Depósitos en el sistema financiero por departamentos. Ejemplo de serie (Huánuco, total): https://estadisticas.bcrp.gob.pe/estadisticas/series/mensuales/resultados/RD13667DM/html
- Mapa de departamentos: GADM nivel 1, descargado con `geodata::gadm()`: https://gadm.org

## Estructura

```
PROYECTO_ANALISIS_ECONOMICO/
├── PROYECTO_ANALISIS_ECONOMICO.Rproj   <- abrir esto primero
├── proyecto_analisis.R                 <- script único, por secciones
├── data/
│   ├── raw/          CSV del BCRP + mapas/ (caché del mapa)
│   └── processed/    panel limpio y serie nacional
└── outputs/
    ├── graficos/     10 PNG (ggplot)
    └── tablas/       7 CSV + tablas_resultados.xlsx (todas en un Excel)
```

## Cómo ejecutar

1. Poner los dos CSV en `data/raw/` (ver `data/raw/LEEME.txt`).
2. Abrir `PROYECTO_ANALISIS_ECONOMICO.Rproj`.
3. Abrir `proyecto_analisis.R` y ejecutar todo con **Ctrl + Shift + Enter**. El índice de secciones sale con **Ctrl + Shift + O**.
4. La primera corrida instala paquetes y descarga el mapa (necesita internet). **Correrlo una vez antes de la exposición**, así el día de la exposición ya funciona sin descargar nada.

## Qué hace cada sección

| Sección | Qué hace | Salida |
|---|---|---|
| 0-1 | Limpia memoria, instala y carga paquetes, verifica carpeta | — |
| 2 | Importa los CSV del BCRP (Latin1, salta fila de códigos, "n.d." = NA) | `raw_credito`, `raw_depositos` |
| 3 | Pasa de formato ancho a panel departamento-mes; saca departamento y moneda del nombre de la serie con una expresión regular | `panel_completo` |
| 4 | Revisa faltantes y duplicados; se quedan los meses completos | `panel_limpio` |
| 5 | Asigna macrorregión y calcula ratio crédito/depósitos, dolarización, participación y variación anual; comprueba que la suma de departamentos = Total | `panel_departamental`, `serie_nacional` |
| 6 | Univariado: media, mediana, sd, varianza, CV, asimetría, curtosis, atípicos IQR + histograma | Tabla 1, Gráfico 1 |
| 7 | Ranking por departamento, resumen por macrorregión, evolución anual | Tablas 2-4 |
| 8 | Gráficos univariados y bivariados | Gráficos 2-7 |
| 9 | Priorización: departamentos con ratio < 1 resaltados | Gráfico 8, Tabla 7 |
| 10 | Mapa del ratio por departamento | Gráfico 9 |
| 11 | Análisis final: correlaciones Pearson/Spearman, Kruskal-Wallis, evolución por segmento | Tablas 5-6, Gráfico 10 |
| 12 | Exporta todo a `outputs/` | PNG y CSV |

## Paquetes

tidyverse, lubridate, janitor, scales, skimr, moments, ggrepel, stringi, sf, geodata, writexl (requiere ggplot2 3.4 o superior por `linewidth`).
