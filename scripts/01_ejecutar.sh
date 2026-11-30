#!/usr/bin/env bash
# =============================================================================
# 01_ejecutar.sh — Fase 1 para el repositorio: construye las bases desde los
# archivos originales, un año a la vez, con 01_construir_bases.R.
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena.
#
# Uso:  bash 01_ejecutar.sh <carpeta_archivos_originales> <carpeta_trabajo>
# La carpeta de originales contiene los comprimidos tal como se descargan
# (GRD_PUBLICO_<año>.zip/.rar, SERIE_REM_<año>.zip; se aceptan sufijos como _ o
# __1_) y el Excel de proyecciones INE por comuna
# (estimaciones-y-proyecciones-2002-2035-comuna*.xlsx).
# Cada comprimido se descomprime en una carpeta propia, el texto se lleva a
# UTF-8 (UTF-16 en GRD 2022–2023; Latin-1 en GRD 2024), se reduce y se borra
# antes del siguiente año (cada GRD pesa unos 600 MB descomprimido).
# Salidas: <trabajo>/bases (grd_ep, grd_agr, grd_com, rem_bs, comuna_servicio,
# denominador_servicio_anio) y <trabajo>/salidas (episodios_amputacion_2019_2025.rds,
# flujo_seleccion.csv).
# Requiere: R con data.table y readxl (00_instalar.sh), unzip, unar, iconv, awk, file.
# =============================================================================
set -euo pipefail
ORIG="$1"; TRAB="$2"
SCR="$(cd "$(dirname "$0")" && pwd)"
BASES="$TRAB/bases"; TMP="$TRAB/datos_crudos"
mkdir -p "$BASES" "$TMP"
export LC_ALL=C.UTF-8

busca() { ls "$ORIG"/$1 2>/dev/null | head -1; }
a_utf8() {   # lleva un archivo de texto a UTF-8 según su codificación detectada
  local f="$1" tipo; tipo="$(file -b "$f")"
  case "$tipo" in
    *UTF-16*)   iconv -f UTF-16LE -t UTF-8 "$f" | sed '1s/^\xEF\xBB\xBF//' > "$f.u8"; mv "$f.u8" "$f";;
    *ISO-8859*) iconv -f ISO-8859-1 -t UTF-8 "$f" > "$f.u8"; mv "$f.u8" "$f";;
  esac
}
descomprime() {   # descomprime <archivo> <carpeta> [patrones...]
  local a="$1" d="$2"; shift 2; rm -rf "$d"; mkdir -p "$d"
  case "$a" in
    *.rar) unar -q -o "$d" "$a" >/dev/null;;
    *)     unzip -o -q "$a" "$@" -d "$d";;
  esac
}

# ---- 1. GRD 2019–2025 ----------------------------------------------------------
for y in 2019 2020 2021 2022 2023 2024 2025; do
  a="$(busca "GRD_PUBLICO_${y}*")"; [ -n "$a" ] || { echo "Falta GRD $y"; exit 1; }
  d="$TMP/grd$y"; descomprime "$a" "$d"
  f="$(find "$d" -type f -iname '*.txt' | head -1)"; a_utf8 "$f"
  echo ">> GRD $y ($(basename "$a"))"
  Rscript "$SCR/01_construir_bases.R" grd "$y" "$f" "$BASES"
  rm -rf "$d"
done

# ---- 2. Relación comuna–Servicio y denominador INE × ENS (lo usa 06c) ------------
INE="$(ls "$ORIG"/*proyecciones*comuna*.xlsx 2>/dev/null | head -1)"
[ -n "$INE" ] || { echo "Falta el Excel de proyecciones INE"; exit 1; }
echo ">> INE"
Rscript "$SCR/01_construir_bases.R" ine "$INE" "$BASES"

# ---- 3. REM serie BS 2019–2025 (validación de cobertura) ---------------------------
for y in 2019 2020 2021 2022 2023 2024 2025; do
  a="$(busca "SERIE_REM_${y}*")"; [ -n "$a" ] || { echo "Falta REM $y"; exit 1; }
  d="$TMP/rem$y"; descomprime "$a" "$d" '*SerieBS*' '*SBS*'
  fb="$(find "$d" -type f -iname 'serieBS*' | head -1)"
  db="$(find "$d" -type f -iname '*SBS*' | head -1)"
  a_utf8 "$fb"
  echo ">> REM BS $y"
  Rscript "$SCR/01_construir_bases.R" rembs "$y" "$fb" "$db" "$BASES"
  rm -rf "$d"
done

# ---- 4. Base de episodios y flujo -------------------------------------------------
Rscript "$SCR/01_construir_bases.R" final "$BASES" "$TRAB/salidas"
echo ">> Fase 1 terminada"
