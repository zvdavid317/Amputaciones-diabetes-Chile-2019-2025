#!/usr/bin/env bash
# =============================================================================
# 07_ejecutar_B2.sh — Fase 5-B2 completa (reanálisis tras la revisión por pares)
# Uso: bash 07_ejecutar_B2.sh <carpeta_originales> <carpeta_fase1> <carpeta_b1> <carpeta_trabajo>
#   carpeta_originales: GRD_PUBLICO_<año>.* (2019–2025)
#   carpeta_fase1:      Fase1_amputaciones descomprimido (episodios_amputacion_2019_2025.rds)
#   carpeta_b1:         Fase5B1_diagnostico descomprimido (denominador FONASA, bases_intermedias
#                       con cap_hosp_<año>.rds y fonasa_agr_<año>.csv, Diagnostico_revision_B1.xlsx)
#                       y fonasa_resultados.rds regenerado con 06c (incluye los totales
#                       nacionales por sexo × quinquenio que usa 07b)
# Orden: 07a (relee GRD) → 07b (objetivo 1) → 07c (objetivo 2; ~12 min por los perfiles)
#        → 07d (perfil, Tablas 2–3, Figuras) → 07f (Tabla 1) → 07e (respaldo y cifras)
# =============================================================================
set -euo pipefail
ORIG="$1"; F1="$2"; B1="$3"; TRAB="$4"; SCR="$(cd "$(dirname "$0")" && pwd)"
mkdir -p "$TRAB/bases" "$TRAB/res" "$TRAB/entrega"
bash "$SCR/07_ejecutar_grd.sh" "$ORIG" "$TRAB"
Rscript "$SCR/07b_objetivo1.R" "$F1" "$B1" "$TRAB/res"
Rscript "$SCR/07c_objetivo2.R" "$F1" "$B1" "$TRAB/bases" "$TRAB/res"
Rscript "$SCR/07d_tablas_figuras.R" "$F1" "$B1" "$TRAB/res" "$TRAB/entrega"
Rscript "$SCR/07f_tabla1.R" "$TRAB/entrega"
Rscript "$SCR/07e_respaldo.R" "$TRAB/res" "$B1" "$TRAB/entrega"
