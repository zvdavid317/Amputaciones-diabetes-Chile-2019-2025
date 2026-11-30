#!/usr/bin/env bash
# =============================================================================
# 06_ejecutar_B1.sh — Fase 5-B1 completa (diagnóstico para la revisión por pares)
# Uso: bash 06_ejecutar_B1.sh <carpeta_originales> <carpeta_fase1> <carpeta_trabajo>
#   carpeta_originales: GRD_PUBLICO_<año>.*, Base_Beneficiarios_<año>.zip
#   carpeta_fase1:      Fase1_amputaciones descomprimido (o carpeta de trabajo de la Fase 1)
# Orden: 06a (GRD completos, punto 6) → 06b (agrega FONASA) → 06 (puntos 2–7,
# episodios marcados) → 06c (punto 1) → 06 otra vez (incorpora el punto 1).
# =============================================================================
set -euo pipefail
ORIG="$1"; F1="$2"; TRAB="$3"; SCR="$(cd "$(dirname "$0")" && pwd)"
mkdir -p "$TRAB/bases" "$TRAB/fonasa" "$TRAB/salidas"
bash "$SCR/06_ejecutar_capacidad.sh" "$ORIG" "$TRAB"
# FONASA 2025: no hay base descargable; se usa la transcripción del tablero público (06d)
cp "$SCR/fonasa_tablero_2025_transcrito.csv" "$TRAB/fonasa/" && Rscript "$SCR/06d_fonasa_tablero_2025.R" "$TRAB/fonasa"
for z in "$ORIG"/Base_Beneficiarios_*.zip; do
  y="$(basename "$z" | grep -o '20[0-9][0-9]')"; bash "$SCR/06b_fonasa_agregar.sh" "$z" "$y" "$TRAB/fonasa"
done
Rscript "$SCR/06_diagnostico_revision.R" "$F1" "$TRAB/bases" "$TRAB/salidas"
Rscript "$SCR/06c_fonasa_denominador.R" "$TRAB/fonasa" "$F1" "$TRAB/salidas" "$TRAB/bases"
Rscript "$SCR/06_diagnostico_revision.R" "$F1" "$TRAB/bases" "$TRAB/salidas"
