#!/usr/bin/env bash
# =============================================================================
# 06b_fonasa_agregar.sh
# Fase 5-B1 — Agrega una base de beneficiarios FONASA (un registro por
# beneficiario) a conteos por mes × comuna × Servicio × sexo × tramo de edad,
# leyendo directo desde el zip (sin descomprimir a disco).
# El formato cambia entre años:
#   2019–2020: separador |, columnas SEXO_COR, EDAD_TRAMO, COD_COMUNA_PERNAT,
#              DESC_COMUNA_PERNAT, SERVICIO_SALUD.
#   2021+:     separador , con comillas, columnas SEXO, EDAD_TRAMO,
#              COMUNA_BENEFICIARIO (solo nombre, sin código ni Servicio).
# Las columnas se ubican por nombre (con alternativas) y el separador se detecta.
# Uso: bash 06b_fonasa_agregar.sh <zip> <año> <carpeta_salida>
# Salida: fonasa_agr_<año>.csv (UTF-8, separador |) y fonasa_cab_<año>.txt
# =============================================================================
set -euo pipefail
ZIP="$1"; Y="$2"; OUT="$3"; mkdir -p "$OUT"
CSV="$(unzip -Z1 "$ZIP" | grep -i '\.csv$\|\.txt$' | head -1)"
{ unzip -p "$ZIP" "$CSV" | head -1 | tr -d '\r"' | iconv -f ISO-8859-1 -t UTF-8 > "$OUT/fonasa_cab_$Y.txt"; } || true   # head corta el flujo (SIGPIPE)
if grep -q '|' "$OUT/fonasa_cab_$Y.txt"; then SEP='|'; else SEP=','; fi
# Lector: con | basta awk; con comas se usa gawk con FPAT, que respeta los campos entre comillas
if [ "$SEP" = "|" ]; then AWK=(awk -F'|'); else AWK=(gawk -v 'FPAT=([^,]*)|("[^"]*")'); fi
unzip -p "$ZIP" "$CSV" | tr -d '\r' | "${AWK[@]}" -v OFS='|' '
  function col(a, b, c) { return (a in h) ? h[a] : ((b in h) ? h[b] : ((c in h) ? h[c] : 0)) }
  NR == 1 { for (i = 1; i <= NF; i++) { gsub(/"/, "", $i); h[toupper($i)] = i }
            mes = col("MES_INFORMACION"); sx = col("SEXO_COR", "SEXO"); ed = col("EDAD_TRAMO")
            cc = col("COD_COMUNA_PERNAT", "COD_COMUNA_BENEFICIARIO", "COD_COMUNA")
            dc = col("DESC_COMUNA_PERNAT", "COMUNA_BENEFICIARIO", "COMUNA"); ss = col("SERVICIO_SALUD")
            if (!mes || !sx || !ed || !dc) { print "FALTAN COLUMNAS" > "/dev/stderr"; exit 1 }
            next }
  { gsub(/"/, "")
    k = $mes OFS (cc ? $cc : "") OFS $dc OFS (ss ? $ss : "") OFS toupper($sx) OFS $ed; n[k]++ }
  END { print "mes", "cod_comuna", "comuna", "servicio_salud", "sexo", "edad_tramo", "n"
        for (k in n) print k, n[k] }' | iconv -f ISO-8859-1 -t UTF-8 > "$OUT/fonasa_agr_$Y.csv.tmp"
mv "$OUT/fonasa_agr_$Y.csv.tmp" "$OUT/fonasa_agr_$Y.csv"   # solo aparece completo
echo "FONASA $Y: $(($(wc -l < "$OUT/fonasa_agr_$Y.csv") - 1)) celdas agregadas (separador $SEP)"
