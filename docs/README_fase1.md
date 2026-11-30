# Fase 1: construcción de las bases desde los archivos originales

Proyecto: amputaciones mayores en personas con diabetes en la red pública chilena, 2019–2025 (Rev Chil Endocrinol Diabetes).

`01_construir_bases.R` reúne en un solo archivo la lógica de los scripts originales de la Fase 1 del 24-11-2026: `01a_grd_extraer.R`, `01b_denominador.R`, `01e_rem_bs.R` y las secciones de base de episodios y de diagrama de flujo de `01f_bases_analiticas.R`. No cambia ninguna definición. Deja fuera la serie P del REM (P4, intensidad, panel), que solo usaba el objetivo 3, eliminado en la Fase 5-B2. `01_ejecutar.sh` lo llama paso a paso, un año a la vez, porque cada GRD pesa unos 600 MB descomprimido.

## Cómo correrlo

```
bash 00_instalar.sh                      # R y paquetes (data.table, readxl)
bash 01_ejecutar.sh <originales> <trabajo>
```

`<originales>` contiene los comprimidos tal como se descargan (se aceptan sufijos como `_` o `__1_` en el nombre) y el Excel de proyecciones INE. El script usa además `unzip`, `unar`, `iconv`, `awk` y `file`. En un computador de 2 núcleos y 7 GB de RAM tarda unos 25 minutos.

## Qué lee cada paso y qué produce

| Paso | Archivo original que lee | Qué hace | Produce |
| --- | --- | --- | --- |
| `grd <año>` (×7) | `GRD_PUBLICO_<año>.zip` (2020: `.rar`), el .txt separado por `\|` | Lleva el texto a UTF-8 (UTF-16 en 2022–2023, Latin-1 en 2024). Recorta la fila de 2022 que trae un separador de más. Lee las fechas según la forma de cada valor (aaaa-mm-dd o dd-mm-aaaa; en 2023 vienen mezcladas, y «DESCONOCIDO» queda vacío). Marca diabetes (E10–E14), COVID-19, amputación mayor (84.13–84.19), menor (84.11–84.12) y sin especificar (84.10), revascularización y estudio vascular. Calcula la edad a la fecha de ingreso (a la de alta si el ingreso es «DESCONOCIDO», 2024); en 2025 usa TRAMO_EDAD. Severidad como entero. | `grd_ep_<año>.rds` (episodios con amputación 84.10–84.19, todas las causas); `grd_agr_<año>.rds` (egresos por hospital × Servicio de residencia × semestre de alta: total, con diabetes, con COVID-19, amputaciones mayores); `grd_com_<año>.rds` (comuna–Servicio, 2019–2024) |
| `ine` | `estimaciones-y-proyecciones-2002-2035-comuna-y-área-urbana-y-rural.xlsx` (INE, base 2017) | Asigna cada comuna al Servicio de Salud que concentra sus egresos en GRD 2019–2020. Calcula la población ≥ 15 años por Servicio y año, y los diabéticos estimados con las prevalencias de la ENS 2016–17. | `comuna_servicio.rds`; `denominador_servicio_anio.rds`. El objetivo 1 ya no usa este denominador; los sigue leyendo `06c_fonasa_denominador.R`, para comparar con la tasa anterior y para unir comunas FONASA con su Servicio. |
| `rembs <año>` (×7) | `SERIE_REM_<año>.zip`: `SerieBS_<año>.txt` (2025: `SerieBS2025.csv`) y el diccionario SBS (.xlsm) | Suma anual de Col01 por establecimiento de los códigos de amputación de la serie BS (muslo 01012365, pierna 01012387 y otros). Muestra la descripción de cada código en la hoja B del diccionario. | `rem_bs_<año>.rds` (cobertura GRD frente a REM BS) |
| `final` | Las bases anteriores | Fija los 65 hospitales presentes los siete años y los 29 Servicios de residencia válidos. Marca los episodios incluidos (amputación mayor y diabetes, en los 65 hospitales, con Servicio válido), el tramo de 5 años, los 4 grupos de edad, el semestre, la mortalidad, la urgencia y la categoría vascular. Arma el diagrama de flujo. | `episodios_amputacion_2019_2025.rds` (66.405 episodios, 42 columnas; 18.403 incluidos); `flujo_seleccion.csv` |

## Qué usan los scripts siguientes

- **06 (B1):** `episodios_amputacion_2019_2025.rds`, `grd_agr_<año>.rds`, `rem_bs_<año>.rds`, `comuna_servicio.rds` y `denominador_servicio_anio.rds`.
- **07 (B2 y B2b):** `episodios_amputacion_2019_2025.rds`. Además leen bases que se construyen directamente desde los originales y no dependen de la Fase 1:
  - de la B1: `cap_hosp_<año>.rds` (06a, GRD) y `fonasa_agr_<año>.csv` (06b y 06d, FONASA);
  - de la B2 y la B2b: `vasc_<año>.rds` y `vascb_<año>.rds` (07a y 07g1, GRD).

## Verificación

`verificar_fase1.R`, `verificar_06_07.sh` y `comparar_cifras.R` comparan la reconstrucción con la Fase 1 original y vuelven a correr la B1, la B2 y la B2b sobre las bases reconstruidas. El resultado está en `Informe_verificacion_fase1.md`.
