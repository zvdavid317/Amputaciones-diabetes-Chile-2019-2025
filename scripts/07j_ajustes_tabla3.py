#!/usr/bin/env python3
# =============================================================================
# 07j_ajustes_tabla3.py — Fase 5-D (30-11-2026), revisión final de la Tabla 3.
# Se aplica después de 07i_nota_tabla3.py. No cambia ningún resultado:
#   1. Completa la columna n de las filas «Por año» (antes remitía a la Tabla 2).
#   2. «Varianza explicada por la capacidad» pasa a «Reducción de la varianza entre
#      hospitales, %», y la nota ᵈ explica por qué es orientativa.
#   3. Nota ᶜ: la OR de la capacidad es imprecisa por casi separación; la medida
#      principal es la MOR (eventos y n del grupo < 10, de 7. Diagnóstico).
#   4. Abreviaturas unificadas con el texto: MOR = razón de odds mediana; OR = razón de odds.
#   5. La nota general remite a la Tabla 1 para las definiciones (antes las repetía).
#   6. Columna n más ancha (cabe «18.403» en una línea), a costa de la primera columna.
# Cifras leídas de Respaldo_B2.xlsx (hojas 6 y 7).
# Uso: python3 -I 07j_ajustes_tabla3.py <Respaldo_B2.xlsx> <Tabla3.docx entrada> <Tabla3.docx salida>
# =============================================================================
import sys
import docx
from openpyxl import load_workbook

f_resp, f_in, f_out = sys.argv[1:4]
wb = load_workbook(f_resp, data_only=True, read_only=True)
h6 = [list(r) for r in wb["6. Resultados"].iter_rows(min_row=1, max_row=3000, min_col=1, max_col=7, values_only=True)]
h7 = [list(r) for r in wb["7. Diagnóstico"].iter_rows(min_row=1, max_row=300, min_col=1, max_col=6, values_only=True)]
fmt = lambda x: f"{int(x):,}".replace(",", ".")

def n_periodo(p):
    v = {r[1] for r in h6 if str(r[0]) == p and r[6] == "revasc2"}
    if len(v) != 1: raise SystemExit(f"n de {p}: {v}")
    return int(v.pop())
sep = [r for r in h7 if r[0] == "< 10" and r[4] == "capacidad"]
if len(sep) != 1: raise SystemExit("No encuentro la fila de separación del grupo < 10")
n10, ev10 = int(sep[0][1]), int(sep[0][2])

d = docx.Document(f_in); t = d.tables[0]
def pone(celda, texto):
    p = celda.paragraphs[0]
    if p.runs:
        p.runs[0].text = texto
        for r in p.runs[1:]: r.text = ""
    else: p.add_run(texto)

# 1. n por año
periodos = ["2019", "2020", "2021", "2022", "2023", "2024", "2025", "2019–2025"]
hechas = 0
for fila in t.rows:
    c0 = fila.cells[0].text.strip()
    if c0 in periodos and fila.cells[1].text.strip() == "":
        pone(fila.cells[1], fmt(n_periodo(c0))); hechas += 1
assert hechas == 8, hechas
assert sum(n_periodo(p) for p in periodos[:-1]) == n_periodo("2019–2025")

# 2. etiqueta de la varianza
for fila in t.rows:
    if fila.cells[0].text.strip() == "Varianza explicada por la capacidad, %ᵈ":
        pone(fila.cells[0], "Reducción de la varianza, %ᵈ"); break
else: raise SystemExit("No encuentro la fila de la varianza")

# 3 y 4. notas
cambios = {
    "Categorías excluyentes; IC 95% de Clopper-Pearson; n por año, en la Tabla 2. Definiciones en la Tabla 1: revascularización sin los 50 episodios con marcador de diálisis y sin EAEI; estudio vascular: arteriografía 88.40, 88.42 u 88.48 o eco-Doppler 88.77.":
        "Categorías excluyentes; IC 95% de Clopper-Pearson; definiciones en la Tabla 1.",
    "(61 hospitales; n = 18.400, sin 3 con sexo desconocido); IC 95% de Wald; severidad del GRD. ":
        f"(61 hospitales; n = 18.400); IC 95% de Wald; OR de la capacidad imprecisa por casi separación ({ev10} revascularizaciones en {fmt(n10)} amputaciones con capacidad < 10): la medida principal es la MOR. ",
    "varianza explicada: reducción de la varianza entre hospitales.":
        "reducción proporcional de la varianza entre hospitales al agregar la capacidad, solo orientativa en modelos logísticos.",
    "MOR: mediana de las odds ratio entre hospitales; OR: odds ratio;":
        "MOR: razón de odds mediana; OR: razón de odds;",
}
hechos = set()
for p in d.paragraphs:
    for r in p.runs:
        for a, b in cambios.items():
            if a in r.text: r.text = r.text.replace(a, b); hechos.add(a)
faltan = set(cambios) - hechos
if faltan: raise SystemExit(f"Notas sin cambiar: {faltan}")
# 5. anchos de columna (twips): primera 3.312 → 3.096; n 648 → 864; el total no cambia
from docx.oxml.ns import qn
anchos = {0: 3096, 1: 864}
grid = t._tbl.find(qn("w:tblGrid")).findall(qn("w:gridCol"))
assert int(grid[0].get(qn("w:w"))) + int(grid[1].get(qn("w:w"))) == sum(anchos.values())
for j, w in anchos.items(): grid[j].set(qn("w:w"), str(w))
for fila in t.rows:
    tcs = fila._tr.findall(qn("w:tc"))
    col = 0
    for tc in tcs:
        pr = tc.find(qn("w:tcPr")); span = pr.find(qn("w:gridSpan")) if pr is not None else None
        k = int(span.get(qn("w:val"))) if span is not None else 1
        if k == 1 and col in anchos and pr is not None and pr.find(qn("w:tcW")) is not None:
            pr.find(qn("w:tcW")).set(qn("w:w"), str(anchos[col])); pr.find(qn("w:tcW")).set(qn("w:type"), "dxa")
        col += k
d.save(f_out)
print(f"Tabla 3 ajustada: n por año completo ({fmt(n_periodo('2019–2025'))}); OR con casi separación ({ev10}/{fmt(n10)}); MOR y OR unificadas")
