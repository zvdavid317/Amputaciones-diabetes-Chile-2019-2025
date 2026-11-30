#!/usr/bin/env bash
# =============================================================================
# 07_ejecutar_grd.sh — Fase 5-B2: descomprime cada GRD 2019–2025, lo lleva a
# UTF-8 y corre 07a_grd_releer.R (capacidad sin amputación y egresos vasculares).
# Uso: bash 07_ejecutar_grd.sh <carpeta_originales> <carpeta_trabajo> ["años"]  (por defecto 2019–2025)
# =============================================================================
set -euo pipefail
ORIG="$1"; TRAB="$2"; ANIOS="${3:-2019 2020 2021 2022 2023 2024 2025}"; SCR="$(cd "$(dirname "$0")" && pwd)"
mkdir -p "$TRAB/bases" "$TRAB/tmp"
for y in $ANIOS; do
  a="$(ls "$ORIG"/GRD_PUBLICO_${y}* | head -1)"; d="$TRAB/tmp/grd$y"; rm -rf "$d"; mkdir -p "$d"
  case "$a" in *.rar) unar -q -o "$d" "$a" >/dev/null;; *) unzip -o -q "$a" -d "$d";; esac
  f="$(find "$d" -type f -iname '*.txt' | head -1)"
  case "$(file -b "$f")" in
    *UTF-16*)   iconv -f UTF-16LE -t UTF-8 "$f" | sed '1s/^\xEF\xBB\xBF//' > "$f.u8"; mv "$f.u8" "$f";;
    *ISO-8859*) iconv -f ISO-8859-1 -t UTF-8 "$f" > "$f.u8"; mv "$f.u8" "$f";;
  esac
  Rscript "$SCR/07a_grd_releer.R" "$y" "$f" "$TRAB/bases"
  rm -rf "$d"
done
