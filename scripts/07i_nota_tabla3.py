#!/usr/bin/env python3
# =============================================================================
# 07i_nota_tabla3.py — Fase 5-D (30-11-2026). Agrega a la nota ᵇ de la Tabla 3
# cuántas amputaciones 2022–2025 quedan fuera de la ventana de 12 meses y por qué,
# sin volver a correr 07g2 (que ya incluye esta nota en el repositorio).
# La cifra se calcula desde Respaldo_B2.xlsx (hoja 6. Resultados):
#   amputaciones con alta en 2022 (fila «2022» de la serie revasc2, columna n)
#   − amputaciones de 2022 en la ventana (fila «2022» de v_ninguno, columna n).
# Comprueba además que 2023, 2024 y 2025 no pierden ninguna (la diferencia es
# solo de altas de 2022 con ingreso en 2021) y que el total da 11.762.
# Uso: python3 -I 07i_nota_tabla3.py <Respaldo_B2.xlsx> <Tabla3.docx entrada> <Tabla3.docx salida>
# =============================================================================
import sys, zipfile, shutil, os
from openpyxl import load_workbook

f_resp, f_in, f_out = sys.argv[1:4]
ws = load_workbook(f_resp, data_only=True, read_only=True)["6. Resultados"]
filas = [list(r) for r in ws.iter_rows(min_row=1, max_row=3000, min_col=1, max_col=7, values_only=True)]
def n(periodo, variable):
    v = [r[1] for r in filas if str(r[0]) == periodo and r[6] == variable]
    if not v or len(set(v)) != 1: raise SystemExit(f"No encuentro un único n para {periodo}/{variable}: {v}")
    return int(v[0])   # la serie revasc2 aparece en 2a y en B2b con el mismo n
dif = {y: n(y, "revasc2") - n(y, "v_ninguno") for y in ("2022", "2023", "2024", "2025")}
tot_tabla2 = sum(n(y, "revasc2") for y in dif); tot_vent = n("2022–2025", "v_ninguno")
assert all(dif[y] == 0 for y in ("2023", "2024", "2025")), dif
assert tot_tabla2 - tot_vent == dif["2022"] and tot_vent == 11762, (tot_tabla2, tot_vent)
fuera = f"{dif['2022']:,}".replace(",", ".")

viejo = "unidos por el identificador 2021–2025 (ingresos desde el 1-1-2022). ᶜ"
nuevo = (f"unidos por el identificador 2021–2025 (ingresos desde el 1-1-2022; se excluyen {fuera} altas de 2022 "
         "con ingreso en 2021, cuyo año previo cae en 2020). ᶜ")
tmp = f_out + ".tmp"
with zipfile.ZipFile(f_in) as zi, zipfile.ZipFile(tmp, "w", zipfile.ZIP_DEFLATED) as zo:
    for it in zi.infolist():
        data = zi.read(it.filename)
        if it.filename == "word/document.xml":
            x = data.decode("utf-8")
            if x.count(viejo) != 1: raise SystemExit("La nota ᵇ no tiene el texto esperado")
            data = x.replace(viejo, nuevo).encode("utf-8")
        zo.writestr(it, data)
shutil.move(tmp, f_out)
print(f"Tabla 3: nota ᵇ con {fuera} excluidas (Tabla 2 2022–2025: {tot_tabla2:,}; ventana: {tot_vent:,})".replace(",", "."))
