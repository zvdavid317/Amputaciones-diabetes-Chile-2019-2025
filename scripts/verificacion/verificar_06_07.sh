#!/usr/bin/env bash
# =============================================================================
# verificar_06_07.sh — Punto 5: corre de nuevo la B1 (06, 06c) y la B2/B2b
# (07b–07g2) sobre las bases de la Fase 1 reconstruida, en carpetas nuevas, y
# compara las cifras con las entregadas.
# Uso: bash verificar_06_07.sh <raiz_proyecto> <trabajo_reconstruido> <carpeta_verificacion>
#   raiz_proyecto: contiene scripts/ (06*, 07*), b1/fonasa y b1/bases (insumos de
#   FONASA y de capacidad por hospital, que salen de los originales y no de la
#   Fase 1), b2/bases (egresos vasculares de 07a y 07g1), y las entregas b1/salidas,
#   b2/entrega y b2b/entrega para comparar.
# =============================================================================
set -euo pipefail
R="$1"; F1="$2"; V="$3"; S="$R/scripts"
export LC_ALL=C.UTF-8
rm -rf "$V"; mkdir -p "$V/b1bases" "$V/b1sal" "$V/res" "$V/entrega" "$V/entrega_b2b"
cp "$R"/b1/bases/cap_hosp_*.rds "$R"/b1/bases/subcod_*.rds "$R"/b1/bases/columnas_*.txt "$V/b1bases/"
# B1 (mismo orden que 06_ejecutar_B1.sh: 06, 06c, 06)
Rscript "$S/06_diagnostico_revision.R" "$F1" "$V/b1bases" "$V/b1sal"  > "$V/log_06a.txt" 2>&1
Rscript "$S/06c_fonasa_denominador.R" "$R/b1/fonasa" "$F1" "$V/b1sal" "$V/b1bases" > "$V/log_06c.txt" 2>&1
Rscript "$S/06_diagnostico_revision.R" "$F1" "$V/b1bases" "$V/b1sal"  > "$V/log_06b.txt" 2>&1
# B2 y B2b (07c se ajusta de nuevo: la carpeta nueva no tiene caché)
Rscript "$S/07b_objetivo1.R" "$F1" "$V" "$V/res" > "$V/log_07b.txt" 2>&1
Rscript "$S/07c_objetivo2.R" "$F1" "$V/b1bases" "$R/b2/bases" "$V/res" > "$V/log_07c.txt" 2>&1
Rscript "$S/07d_tablas_figuras.R" "$F1" "$V/b1sal" "$V/res" "$V/entrega" > "$V/log_07d.txt" 2>&1
Rscript "$S/07f_tabla1.R" "$V/entrega" > "$V/log_07f.txt" 2>&1
Rscript "$S/07e_respaldo.R" "$V/res" "$V/b1sal" "$V/entrega" > "$V/log_07e.txt" 2>&1
Rscript "$S/07g2_correccion_estudio_vascular.R" "$F1" "$R/b2/bases" "$V/res" "$V/entrega" "$V/entrega_b2b" > "$V/log_07g2.txt" 2>&1
echo ">> 06 y 07 terminados"
