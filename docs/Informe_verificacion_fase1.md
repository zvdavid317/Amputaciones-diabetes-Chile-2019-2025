# Verificación de la Fase 1 reconstruida

**Resultado: todo coincide.** Las bases que genera `01_construir_bases.R` desde los archivos originales son idénticas a las de la Fase 1 del 24-11-2026, y la B1, la B2 y la B2b, corridas de nuevo sobre ellas, dan exactamente las mismas cifras. No hubo que forzar nada.

Cómo se hizo: se corrió `01_ejecutar.sh` desde cero sobre los comprimidos originales (GRD 2019–2025, REM 2019–2025 y proyecciones INE) en una carpeta nueva, y se comparó cada salida con la de la Fase 1 original (`verificar_fase1.R`). Luego se corrieron 06, 06c, 07b, 07c, 07d, 07f, 07e y 07g2 sobre las bases reconstruidas, en carpetas nuevas (`verificar_06_07.sh`), y se compararon sus cifras con las entregadas (`comparar_cifras.R`). El modelo mixto de 07c se ajustó de nuevo desde cero, sin usar la caché.

Observaciones (no cambian ninguna cifra y son iguales en el original):
- GRD 2019 tiene 18 egresos sin fecha de alta legible. Quedan sin semestre en `grd_agr_2019.rds`, pero ninguno es una amputación: la base de episodios no tiene fechas de alta vacías.
- El REM BS 2025 (`SerieBS2025.csv`) solo trae las filas con valor distinto de cero (363 filas), mientras que los años anteriores traen todos los establecimientos, incluidos los ceros (unas 2.400–2.800 filas). Los totales son comparables y la cobertura no cambia por esto.

Fecha: 30-11-2026 13:34

## 1. Universo

Total incluido: 18.403 (esperado 18.403) — coincide

| Año | Reconstruido | Esperado |
| --- | --- | --- |
| 2019 | 2.130 | 2.130 |
| 2020 | 2.106 | 2.106 |
| 2021 | 2.249 | 2.249 |
| 2022 | 2.690 | 2.690 |
| 2023 | 2.804 | 2.804 |
| 2024 | 3.128 | 3.128 |
| 2025 | 3.296 | 3.296 |

## 2. Conjunto de episodios

Clave de unión: año, hospital, identificador, fecha de ingreso, fecha de alta y lista de procedimientos.

- Universo analizado (incluido): 18.403 episodios reconstruidos, 18.403 originales; coinciden 18.403; solo en la reconstrucción 0; solo en el original 0.
- Base completa (toda amputación 84.10–84.19, todas las causas y hospitales): 66.405 episodios reconstruidos, 66.405 originales; coinciden 66.405; solo en la reconstrucción 0; solo en el original 0.

Comparación celda a celda de la base completa (mismas filas en el mismo orden, todos los valores): coincide.

## 3. Columnas y tipos

42 columnas, mismos nombres, mismo orden y mismas clases: coincide.

## 4. Diagrama de flujo

| Paso | Reconstruido | Esperado |
| --- | --- | --- |
| Egresos GRD 2019–2025 | 6.944.613 | 6.944.613 |
| En hospitales excluidos (no presentes los 7 años) | 112.070 | 112.070 |
| En los 65 hospitales | 6.832.543 | 6.832.543 |
| Con diabetes (E10–E14) | 1.128.413 | 1.128.413 |
| Con amputación mayor (84.13–84.19) | 18.406 | 18.406 |
| Excluidos por Servicio de residencia no válido | 3 | 3 |
| Incluidos | 18.403 | 18.403 |
| Diabéticos con solo 84.10 (informativo) | 103 | 103 |

flujo_seleccion.csv, año a año y columna a columna, frente al original: coincide.

## Otras bases que leen los scripts 06 y 07

| Archivo | Filas reconstruido | Filas original | Contenido |
| --- | --- | --- | --- |
| grd_agr_2019.rds | 2.352 | 2.352 | coincide |
| grd_agr_2020.rds | 1.938 | 1.938 | coincide |
| grd_agr_2021.rds | 1.688 | 1.688 | coincide |
| grd_agr_2022.rds | 1.757 | 1.757 | coincide |
| grd_agr_2023.rds | 1.870 | 1.870 | coincide |
| grd_agr_2024.rds | 1.909 | 1.909 | coincide |
| grd_agr_2025.rds | 1.978 | 1.978 | coincide |
| rem_bs_2019.rds | 2.373 | 2.373 | coincide |
| rem_bs_2020.rds | 2.415 | 2.415 | coincide |
| rem_bs_2021.rds | 2.502 | 2.502 | coincide |
| rem_bs_2022.rds | 2.622 | 2.622 | coincide |
| rem_bs_2023.rds | 2.675 | 2.675 | coincide |
| rem_bs_2024.rds | 2.770 | 2.770 | coincide |
| rem_bs_2025.rds | 363 | 363 | coincide |
| comuna_servicio.rds | 346 | 346 | coincide |
| denominador_servicio_anio.rds | 203 | 203 | coincide |

**Resultado de los puntos 1–4: todo coincide.**

## 5. Scripts 06 y 07 sobre las bases reconstruidas

- cifras_texto_B2.csv vigente (B2 + B2b): 110 cifras en la entrega, 110 en la nueva corrida; texto, celdas y valores exactos distintos en 0.
- cifras_texto_B2.csv de la B2 (antes de la corrección B2b): 87 cifras en la entrega, 87 en la nueva corrida; texto, celdas y valores exactos distintos en 0.
- Resumen_B1.md (sin las líneas con fecha): idéntico.
- cifras_resumen_B1.csv: idéntico.
- resultados_B2.rds, elemento «objetivo1»: idéntico a precisión completa.
- resultados_B2.rds, elemento «objetivo2»: idéntico a precisión completa.
- resultados_B2.rds, elemento «perfil»: idéntico a precisión completa.
- resultados_B2.rds, elemento «b2b»: idéntico a precisión completa.
