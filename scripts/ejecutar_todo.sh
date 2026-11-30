#!/usr/bin/env bash
# =============================================================================
# ejecutar_todo.sh — Corre el análisis completo desde los archivos originales.
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena 2019–2025.
#
# Uso:  bash scripts/ejecutar_todo.sh <carpeta_originales> <carpeta_trabajo>
#   carpeta_originales: GRD_PUBLICO_<año>.zip (2020: .rar), SERIE_REM_<año>.zip,
#                       Base_Beneficiarios_<año>.zip (2019–2024) y el Excel de
#                       proyecciones INE por comuna (ver README).
#   carpeta_trabajo:    se crea; al final, <trabajo>/resultados tiene las Tablas 1–3,
#                       las Figuras 1–3, Respaldo_B2.xlsx y cifras_texto_B2.csv
#                       (la Tabla 2 y la Figura 1 se copian desde <trabajo>/b2/entrega).
#
# Encadena, en el mismo orden y con los mismos scripts, las etapas que se
# corrieron por separado durante el estudio:
#   1. Fase 1  (01): bases desde GRD, REM BS e INE; episodios y flujo de selección.
#   2. B1      (06): capacidad por hospital, denominador FONASA, diagnóstico.
#   3. B2      (07a–07f): objetivos 1 y 2, tablas, figuras y respaldo.
#   4. B2b     (07g1–07g2): estudio vascular con la definición final; Tabla 1 final (07h);
#              notas finales de la Tabla 3 (07i, 07j; Python con openpyxl y python-docx).
# Los scripts buscan sus insumos en subcarpetas, por lo que basta con pasar la
# carpeta de cada etapa. Los GRD se descomprimen de a uno (unos 600 MB cada uno);
# basta un computador con 7 GB de RAM. La Fase 1 tarda unos 25 minutos y el
# modelo mixto (07c), unos 12; las relecturas de los GRD (06a, 07a, 07g1), algo más.
# =============================================================================
set -euo pipefail
ORIG="$(cd "$1" && pwd)"; mkdir -p "$2"; TRAB="$(cd "$2" && pwd)"
SCR="$(cd "$(dirname "$0")" && pwd)"
export LC_ALL=C.UTF-8

echo ">> 1/4 Fase 1: bases desde los archivos originales"
bash "$SCR/01_ejecutar.sh" "$ORIG" "$TRAB/fase1"

echo ">> 2/4 B1: capacidad por hospital y denominador FONASA"
bash "$SCR/06_ejecutar_B1.sh" "$ORIG" "$TRAB/fase1" "$TRAB/b1"

echo ">> 3/4 B2: objetivos 1 y 2, tablas, figuras y respaldo"
bash "$SCR/07_ejecutar_B2.sh" "$ORIG" "$TRAB/fase1" "$TRAB/b1" "$TRAB/b2"

echo ">> 4/4 B2b: estudio vascular con la definición final"
bash "$SCR/07g_ejecutar_grd.sh" "$ORIG" "$TRAB/b2"
Rscript "$SCR/07g2_correccion_estudio_vascular.R" "$TRAB/fase1" "$TRAB/b2/bases" "$TRAB/b2/res" "$TRAB/b2/entrega" "$TRAB/resultados"
Rscript "$SCR/07h_tabla1_breve.R" "$TRAB/resultados"   # Tabla 1 final, abreviada
python3 -I "$SCR/07i_nota_tabla3.py" "$TRAB/resultados/Respaldo_B2.xlsx" "$TRAB/resultados/Tabla3.docx" "$TRAB/resultados/Tabla3.docx"   # nota ᵇ: amputaciones fuera de la ventana
python3 -I "$SCR/07j_ajustes_tabla3.py" "$TRAB/resultados/Respaldo_B2.xlsx" "$TRAB/resultados/Tabla3.docx" "$TRAB/resultados/Tabla3.docx"   # n por año, notas y abreviaturas finales

for f in Tabla2.docx Figura1.tif; do [ -e "$TRAB/resultados/$f" ] || cp "$TRAB/b2/entrega/$f" "$TRAB/resultados/"; done
echo ">> Listo: $TRAB/resultados"
