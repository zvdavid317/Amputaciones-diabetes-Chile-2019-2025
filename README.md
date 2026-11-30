# Amputaciones mayores en personas con diabetes en la red pública de Chile, 2019–2025

Código y datos agregados del artículo «Aumento de las amputaciones mayores en personas con diabetes y revascularización según la capacidad vascular de los hospitales públicos de Chile, 2019–2025» (en revisión en la *Revista Chilena de Endocrinología y Diabetes*).

**Autores:**
- David Zúñiga Valenzuela: Facultad de Ciencias de la Salud, Universidad Autónoma de Chile.
- Paula Barría Paiva: Facultad de Medicina, Universidad Católica de la Santísima Concepción.
- Oriana Paiva Maulén: Hospital Clínico Regional Dr. Guillermo Grant Benavente, Concepción.

## Qué hace el estudio

Usa los egresos hospitalarios GRD de FONASA de 2019 a 2025, en los 65 hospitales públicos presentes los siete años, y tiene dos objetivos.

1. **Tasa de amputación mayor en personas con diabetes.** Se calcula por 100.000 beneficiarios de FONASA de 15 años o más, nacional y por Servicio de Salud de residencia, estandarizada por edad y sexo. Su evolución se estima con una regresión binomial negativa.
2. **Revascularización y estudio vascular en las personas amputadas.** Se buscan en el episodio de la amputación y en los 12 meses previos. Una regresión logística mixta estima cuánto de la variación entre hospitales se explica por su capacidad vascular, medida con la razón de odds mediana (MOR).

Las definiciones y los códigos CIE-10 y CIE-9-MC están en el encabezado de cada script y en [docs/README_fase1.md](docs/README_fase1.md).

## Fuentes (públicas)

| Archivo | Fuente | Dónde |
| --- | --- | --- |
| `GRD_PUBLICO_<año>.zip` (2020: `.rar`), 2019–2025 | FONASA, bases GRD de egresos | https://datosabiertos.fonasa.cl/ |
| `Base_Beneficiarios_<año>.zip`, 2019–2024 | FONASA, beneficiarios por comuna, sexo y edad | https://datosabiertos.fonasa.cl/ |
| Beneficiarios 2025 (nacional, por sexo y tramo de edad) | Tablero público de FONASA, diciembre de 2025 | Transcrito en `scripts/fonasa_tablero_2025_transcrito.csv` |
| `SERIE_REM_<año>.zip`, 2019–2025 (serie BS) | DEIS, Resúmenes Estadísticos Mensuales | https://deis.minsal.cl/ |
| `estimaciones-y-proyecciones-2002-2035-comuna-y-área-urbana-y-rural.xlsx` | INE, proyecciones de población base 2017 | https://www.ine.gob.cl/ |

Los archivos originales no se incluyen. Se descargan con su nombre original, que admite sufijos como `_` o `__1_`, y se ponen todos en una misma carpeta.

## Cómo reproducirlo

**Requisitos:**
- Ubuntu o Debian con R 4.3 o superior (el estudio usó R 4.3.3).
- Paquetes de R: data.table, readxl, openxlsx, MASS, lme4, ggplot2, officer y flextable; los instala `scripts/00_instalar.sh` con apt.
- Python 3 con openpyxl y python-docx (para las notas finales de la Tabla 3).
- Herramientas de sistema: `unzip`, `unar`, `iconv`, `awk` y `file`.
- 7 GB de RAM.

```
bash scripts/00_instalar.sh
bash scripts/ejecutar_todo.sh <carpeta_originales> <carpeta_trabajo>
```

`ejecutar_todo.sh` encadena las cuatro etapas del estudio, en el mismo orden en que se corrieron. Cada etapa también se puede correr sola con su propio script:

| Etapa | Script | Qué produce |
| --- | --- | --- |
| Fase 1: bases | `01_ejecutar.sh` → `01_construir_bases.R` | Base de episodios con amputación, egresos agregados por hospital, REM BS por establecimiento y flujo de selección |
| B1: diagnóstico y denominador | `06_ejecutar_B1.sh` → `06a`, `06b`, `06d`, `06_diagnostico_revision.R`, `06c` | Capacidad vascular por hospital, denominador FONASA por Servicio, sexo y quinquenio, y diagnóstico de los registros |
| B2: análisis | `07_ejecutar_B2.sh` → `07a` a `07f` | Objetivo 1 (`07b`), objetivo 2 (`07c`), Tablas 2–3 y Figuras 1–3 (`07d`), Tabla 1 (`07f`), respaldo y cifras (`07e`) |
| B2b: estudio vascular | `07g_ejecutar_grd.sh` → `07g1`, `07g2`; `07h_tabla1_breve.R`; `07i_nota_tabla3.py`, `07j_ajustes_tabla3.py` | Estudio vascular con la definición final (88.40, 88.42, 88.48, 88.77); Tabla 3, Figuras 2–3 y respaldo finales; Tabla 1 final abreviada (`07h`); notas y n por año de la Tabla 3 (`07i`, `07j`) |

Las salidas finales quedan en `<carpeta_trabajo>/resultados`:
- `Tabla1.docx`, `Tabla2.docx` y `Tabla3.docx`;
- `Figura1.tif`, `Figura2.tif` y `Figura3.tif`;
- `Respaldo_B2.xlsx`, con la salida completa de los modelos;
- `cifras_texto_B2.csv`, con cada cifra, la celda de la que sale y su valor exacto.

## Verificación

La Fase 1 se reconstruyó en un solo script y se comparó con las bases originales del estudio. Los resultados están en [docs/Informe_verificacion_fase1.md](docs/Informe_verificacion_fase1.md):
- **Episodios:** los mismos 18.403 incluidos y las mismas 66.405 amputaciones, idénticos celda a celda.
- **Flujo de selección:** el mismo.
- **Análisis:** al correr de nuevo las etapas B1, B2 y B2b, las 110 cifras de resultados no cambian.

Los scripts de esa comparación están en `scripts/verificacion/`.

## Datos agregados (`datos/`)

Todos los archivos usan separador `;`, coma decimal y codificación UTF-8. No hay datos por persona ni por episodio. Los hospitales se identifican con su código de establecimiento del DEIS.

| Archivo | Contenido |
| --- | --- |
| `denominador_fonasa_servicio_anio_sexo_edad.csv` | Beneficiarios FONASA ≥ 15 años por Servicio de Salud, año, sexo y quinquenio (2025 estimado por Servicio) |
| `panel_servicio_anio.csv` | Panel del modelo del objetivo 1: casos, beneficiarios, casos esperados, ajustados y residuos por Servicio y año (203 filas) |
| `tasas_nacionales_anuales.csv` / `tasas_nacionales_semestrales.csv` | Tasas crudas y estandarizadas por 100.000 beneficiarios, con IC 95% |
| `tasas_servicio_2019_2025.csv` | Tasa estandarizada por Servicio de Salud en 2019 y 2025, con IC 95% de Fay-Feuer |
| `capacidad_vascular_hospital.csv` | Revascularizaciones con enfermedad arterial de extremidad inferior por hospital, 2019–2025, y grupo de capacidad (< 10 o ≥ 10) |
| `revascularizacion_por_hospital.csv` | Amputaciones, revascularizaciones y porcentaje con IC 95% de Clopper-Pearson por hospital (61) |
| `cifras_resultados.csv` | Las 110 cifras de resultados, como se escriben y con su valor exacto |
| `fonasa_tablero_2025_transcrito.csv` | Beneficiarios FONASA 2025 por sexo y tramo de edad, transcritos del tablero público |

## Licencias

- **Código:** MIT ([LICENSE](LICENSE)).
- **Datos agregados de `datos/`:** CC BY 4.0 ([LICENSE-datos.md](LICENSE-datos.md)).

Las bases originales pertenecen a FONASA, al DEIS y al INE, y se rigen por sus propias condiciones de uso.

## Cómo citar

Zúñiga D, Barría P, Paiva O. Aumento de las amputaciones mayores en personas con diabetes y revascularización según la capacidad vascular de los hospitales públicos de Chile, 2019–2025. Rev Chil Endocrinol Diabetes (en revisión).
