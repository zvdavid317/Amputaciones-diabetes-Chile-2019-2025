# =============================================================================
# 07g2_correccion_estudio_vascular.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
#           2019–2025 (Rev Chil Endocrinol Diabetes)
# Fase 5-B2b — Corrección breve (decisiones del autor, 30-11-2026). Sin modelos
# nuevos y sin cambiar la revascularización.
#
# 1. Estudio vascular, nueva definición (en el episodio y en la ventana de 12
#    meses): arteriografía 88.40 (no especificada), 88.42 (aortografía) u 88.48
#    (extremidad inferior), o eco-Doppler periférico 88.77. Se quitan 88.41,
#    88.43, 88.44, 88.47 y 88.49.
# 2. Tabla 3 con encabezados nuevos y el bloque «En el episodio o en los 12 meses
#    previos (amputaciones 2022–2025)».
# 3. Tabla 1 con la fila de estudio vascular y la ventana de 12 meses.
# 4. Figuras 2 y 3 corregidas y Leyendas_figuras_B2.txt.
# 5. Respaldo_B2.xlsx (hojas 1b, 6 y 7), cifras_texto_B2.csv, resultados_B2.rds
#    y Resumen_B2b.md (antes → después).
#
# Uso:  Rscript 07g2_correccion_estudio_vascular.R <carpeta_fase1> <carpeta_b2_bases> <carpeta_b2_res> <carpeta_entrega_b2> <carpeta_salida>
#   carpeta_fase1:      episodios_amputacion_2019_2025.rds
#   carpeta_b2_bases:   vascb_<año>.rds 2021–2025 (de 07g1)
#   carpeta_b2_res:     obj1.rds y obj2.rds (de 07b y 07c)
#   carpeta_entrega_b2: Respaldo_B2.xlsx, cifras_texto_B2.csv y resultados_B2.rds de la B2
#   carpeta_salida:     entrega de la B2b (se escriben aquí los archivos actualizados)
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(openxlsx); library(flextable); library(officer); library(ggplot2) })
args <- commandArgs(trailingOnly = TRUE)
f1 <- args[1]; b2b <- args[2]; res <- args[3]; ent_b2 <- args[4]; sal <- args[5]
dir.create(sal, showWarnings = FALSE, recursive = TRUE)
busca <- function(dir, nombre) {
  r <- list.files(dir, paste0("^", gsub(".", "\\.", nombre, fixed = TRUE), "$"), recursive = TRUE, full.names = TRUE)
  if (!length(r)) stop("No se encontró ", nombre, " en ", dir); r[1]
}
anios <- 2019:2025
o1 <- readRDS(file.path(res, "obj1.rds")); o2 <- readRDS(file.path(res, "obj2.rds"))
f_n  <- function(x) formatC(round(x), format = "d", big.mark = ".", decimal.mark = ",")
f_d  <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
f_ci <- function(x, li, ls, d = 1) sprintf("%s (%s–%s)", f_d(x, d), f_d(li, d), f_d(ls, d))
cp <- function(x, n) { if (n == 0) return(c(NA, NA, NA)); ci <- binom.test(x, n)$conf.int; 100 * c(x / n, ci) }
prop <- function(dt, var, by) {
  r <- dt[, .(n = .N, x = sum(get(var))), keyby = by]
  r[, c("pct", "li", "ls") := as.list(cp(x, n)), by = seq_len(nrow(r))]
  r[, variable := var][]
}

# ---- 0. Universo, revascularización (sin cambios) y estudio vascular nuevo ----------
m <- readRDS(busca(f1, "episodios_amputacion_2019_2025.rds"))[incluido == TRUE]
if (nrow(m) != 18403) stop("El universo no es 18.403")
limpia_dx <- function(x) gsub("[^A-Z0-9]", "", toupper(x))
tiene_pref <- function(codigos, pref) vapply(codigos, function(cs)
  any(vapply(pref, function(p) any(startsWith(cs, p)), logical(1))), logical(1))
dx <- lapply(strsplit(m$dx_todos, ";", fixed = TRUE), limpia_dx)
px <- strsplit(m$px_todos, ";", fixed = TRUE)
m[, `:=`(eaei = tiene_pref(dx, c("I702", "I739", "I743", "I744", "I745", "E105", "E115", "E125", "E135", "E145")),
         infeccion = tiene_pref(dx, c("A40", "A41", "L02", "L03", "M86", "M726", "A480")),
         dialisis = tiene_pref(dx, c("N180", "N185", "N186", "Z992", "Z49", "T824", "T825")) |
           vapply(px, function(p) any(p %chin% c("39.27", "39.42", "39.43", "39.49", "39.95")), logical(1)))]
m[, revasc2 := revasc & !(dialisis & !eaei)]
cod_art_nueva <- c("88.40", "88.42", "88.48")
m[, art_nueva := vapply(px, function(p) any(p %chin% cod_art_nueva), logical(1))]
m[, doppler2 := vapply(px, function(p) "88.77" %chin% p, logical(1))]
m[, estudio_nuevo := art_nueva | doppler2]
# Categorías excluyentes: antes (B2, estudio vascular de la Tabla 1 anterior) y después (B2b)
m[, cat_b2  := factor(fcase(revasc2, "Revascularización", estudio_vasc, "Estudio vascular sin revascularización", default = "Ninguno de los dos"),
                      levels = c("Revascularización", "Estudio vascular sin revascularización", "Ninguno de los dos"))]
m[, cat_b2b := factor(fcase(revasc2, "Revascularización", estudio_nuevo, "Estudio vascular sin revascularización", default = "Ninguno de los dos"),
                      levels = levels(cat_b2))]
m[, `:=`(estudio_sin_revasc_b2 = cat_b2 == "Estudio vascular sin revascularización", ninguno_b2 = cat_b2 == "Ninguno de los dos",
         estudio_sin_revasc = cat_b2b == "Estudio vascular sin revascularización", ninguno = cat_b2b == "Ninguno de los dos")]
ctrl <- c(revasc2 = sum(m$revasc2), estudio_b2 = sum(m$estudio_sin_revasc_b2), ninguno_b2 = sum(m$ninguno_b2))
if (!all(ctrl == c(1178, 3609, 13616))) stop("Las categorías de la B2 no se reproducen: ", paste(ctrl, collapse = ", "))
m <- merge(m, o2$capacidad_hospital[, .(cod_hospital, capacidad)], by = "cod_hospital", all.x = TRUE)
if (anyNA(m$capacidad)) stop("Hospital sin capacidad")
m[, estrato := factor(paste0(fifelse(eaei, "EAEI sí", "EAEI no"), " / ", fifelse(infeccion, "infección sí", "infección no")),
                      levels = c("EAEI sí / infección sí", "EAEI sí / infección no", "EAEI no / infección sí", "EAEI no / infección no"))]
cambio_cat <- dcast(m[, .N, by = .(cat_b2, cat_b2b)], cat_b2 ~ cat_b2b, value.var = "N", fill = 0)
n_cambian <- m[cat_b2 != cat_b2b, .N]
art_quitadas <- data.table(medida = c("Episodios con alguna arteriografía de la definición anterior (88.40–88.44, 88.47–88.49)",
                                      "Episodios con arteriografía de la definición nueva (88.40, 88.42, 88.48)",
                                      "Episodios con eco-Doppler 88.77", "Episodios con estudio vascular, definición anterior",
                                      "Episodios con estudio vascular, definición nueva",
                                      "Episodios que cambian de categoría (todos: de estudio vascular a ninguno)"),
                           n = c(sum(m$arteriografia), sum(m$art_nueva), sum(m$doppler2), sum(m$estudio_vasc), sum(m$estudio_nuevo), n_cambian))

# ---- 1. Por año, por estrato y por capacidad --------------------------------------------
m[, periodo := as.character(anio)]
mt <- rbind(m, copy(m)[, periodo := "2019–2025"])
vars <- c("revasc2", "estudio_sin_revasc", "ninguno")
a2n <- rbindlist(lapply(vars, function(v) prop(mt, v, "periodo")))
b2n <- rbindlist(lapply(vars, function(v) prop(m, v, "estrato")))
c2n <- rbindlist(lapply(vars, function(v) prop(m, v, "capacidad")))
c2_antes <- rbindlist(lapply(c("estudio_sin_revasc_b2", "ninguno_b2"), function(v) prop(m, v, "capacidad")))

# ---- 2. Ventana de 12 meses previos (misma búsqueda que 07c) ------------------------------
vasc <- rbindlist(lapply(2021:2025, function(y) readRDS(busca(b2b, sprintf("vascb_%d.rds", y)))))
vasc <- vasc[!is.na(id) & trimws(id) != "" & !is.na(fecha_alta)]
ix <- m[fecha_ingreso >= as.IDate("2022-01-01") | (is.na(fecha_ingreso) & fecha_alta >= as.IDate("2022-01-01"))]
ix[, ref := fifelse(is.na(fecha_ingreso), fecha_alta, fecha_ingreso)]
ix[, fila := .I]
cand <- merge(ix[!is.na(id_paciente) & trimws(id_paciente) != "", .(fila, id = id_paciente, cod_hospital, ref, fi = fecha_ingreso, fa = fecha_alta)],
              vasc[, .(id, h_prev = cod_hospital, fi_prev = fecha_ingreso, fa_prev = fecha_alta, revasc_valida, art_b2, art_nueva, doppler)],
              by = "id", allow.cartesian = TRUE)
cand <- cand[fa_prev <= ref & fa_prev >= ref - 365L]
cand <- cand[!(h_prev == cod_hospital & fa_prev == fa & (fi_prev == fi | (is.na(fi_prev) & is.na(fi))))]
prev <- cand[, .(prev_revasc = any(revasc_valida), prev_art_b2 = any(art_b2), prev_art_nueva = any(art_nueva), prev_doppler = any(doppler)), by = fila]
ix <- merge(ix, prev, by = "fila", all.x = TRUE)
for (v in c("prev_revasc", "prev_art_b2", "prev_art_nueva", "prev_doppler")) ix[is.na(get(v)), (v) := FALSE]
ix[, algun_b2 := prev_revasc | prev_art_b2 | prev_doppler | revasc2 | estudio_vasc]           # definición B2
ix[, v_revasc := prev_revasc | revasc2]
ix[, v_estudio := !v_revasc & (prev_art_nueva | prev_doppler | estudio_nuevo)]
ix[, v_ninguno := !v_revasc & !v_estudio]
ix[, algun_vascular := v_revasc | v_estudio]
ctrl_v <- c(n = nrow(ix), prev_revasc = sum(ix$prev_revasc), algun_b2 = sum(ix$algun_b2))
if (!all(ctrl_v == c(11762, 1367, 5256))) stop("La ventana no reproduce la B2: ", paste(ctrl_v, collapse = ", "))
ix[, periodo := as.character(anio)]
ixt <- rbind(ix, copy(ix)[, periodo := "2022–2025"])
vv <- c("v_revasc", "v_estudio", "v_ninguno", "algun_vascular")
d2n_anio <- rbindlist(lapply(vv, function(v) prop(ixt, v, "periodo")))
d2n_cap  <- rbindlist(lapply(vv, function(v) prop(ix, v, "capacidad")))
d2_cambio <- data.table(medida = c("Amputaciones 2022–2025", "Con algún procedimiento vascular previo o en el episodio, definición B2",
                                   "Con algún procedimiento vascular previo o en el episodio, definición B2b",
                                   "Pasan de «algún procedimiento vascular» a «ninguno»"),
                        n = c(nrow(ix), sum(ix$algun_b2), sum(ix$algun_vascular), ix[algun_b2 & !algun_vascular, .N]))

# ---- 3. Tabla 3 ---------------------------------------------------------------------------
fuente <- "Times New Roman"; borde <- fp_border(color = "black", width = 0.75)
estilo <- function(ft, ancho) {
  ft <- font(ft, fontname = fuente, part = "all"); ft <- fontsize(ft, size = 9, part = "all")
  ft <- border_remove(ft)
  ft <- hline_top(ft, border = borde, part = "header"); ft <- hline_bottom(ft, border = borde, part = "header")
  ft <- hline_bottom(ft, border = borde, part = "body")
  ft <- align(ft, j = 1, align = "left", part = "all"); ft <- align(ft, j = -1, align = "center", part = "all")
  ft <- valign(ft, valign = "center", part = "all")
  ft <- padding(ft, padding.top = 0, padding.bottom = 0, padding.left = 2, padding.right = 2, part = "all")
  ft <- line_spacing(ft, space = 1, part = "all"); ft <- width(ft, width = ancho)
  ft <- height_all(ft, height = 0.05, part = "all"); hrule(ft, rule = "atleast", part = "all")
}
par_txt <- function(txt, size = 9, bold = FALSE)
  fpar(ftext(txt, fp_text(font.family = fuente, font.size = size, bold = bold)), fp_p = fp_par(line_spacing = 1, padding.bottom = 2))
guarda_tabla <- function(ft, titulo, notas, archivo) {
  doc <- read_docx()
  doc <- body_add_fpar(doc, par_txt(titulo, size = 10, bold = TRUE))
  doc <- body_add_flextable(doc, ft, align = "left")
  for (nt in notas) doc <- body_add_fpar(doc, par_txt(nt, size = 8))
  doc <- body_set_default_section(doc, prop_section(page_size = page_size(width = 8.5, height = 11, orient = "portrait"), type = "continuous",
           page_margins = page_mar(top = 3 / 2.54, bottom = 3 / 2.54, left = 3 / 2.54, right = 3 / 2.54, header = 0.4, footer = 0.4, gutter = 0)))
  print(doc, target = file.path(sal, archivo))
}
etiquetas_periodo <- c(as.character(anios), "2019–2025")
g3 <- function(d, keycol, key, v) { r <- d[get(keycol) == key & variable == v]; f_ci(r$pct, r$li, r$ls) }
fila3 <- function(etq, n, d, keycol, key, vs = vars) data.table(c1 = etq, n = n, rv = g3(d, keycol, key, vs[1]), es = g3(d, keycol, key, vs[2]), ni = g3(d, keycol, key, vs[3]))
titulo <- function(txt) data.table(c1 = txt, n = "", rv = "", es = "", ni = "")
oc <- o2$or_con_capacidad; mt3 <- o2$mor
fila_or <- function(etq, term) { r <- oc[termino == term]; data.table(c1 = etq, n = "", rv = f_ci(r$or, r$or_li, r$or_ls, 2), es = "", ni = "") }
fila_mor <- function(etq, mod) { r <- mt3[modelo == mod]; data.table(c1 = etq, n = "", rv = f_ci(r$mor, r$mor_li, r$mor_ls, 2), es = "", ni = "") }
nh <- o2$capacidad_grupo
vw <- c("v_revasc", "v_estudio", "v_ninguno")
t3 <- rbind(
  titulo("Por año"),
  rbindlist(lapply(etiquetas_periodo, function(p) fila3(p, "", a2n, "periodo", p))),
  titulo("Por estrato de EAEI e infección (2019–2025)"),
  rbindlist(lapply(levels(m$estrato), function(s) fila3(s, f_n(b2n[estrato == s & variable == "revasc2", n]), b2n, "estrato", s))),
  titulo("Por capacidad vascular del hospitalᵃ"),
  rbindlist(lapply(c("< 10", "≥ 10"), function(k) fila3(sprintf("%s revascularizaciones (%s hospitales)", k, nh[capacidad == k, hospitales_con_amputaciones]),
                                                        f_n(c2n[capacidad == k & variable == "revasc2", n]), c2n, "capacidad", k))),
  titulo("En el episodio o en los 12 meses previos (amputaciones 2022–2025)ᵇ"),
  fila3("Total", f_n(nrow(ix)), d2n_anio, "periodo", "2022–2025", vw),
  rbindlist(lapply(c("< 10", "≥ 10"), function(k) fila3(sprintf("Capacidad %s", k), f_n(ix[capacidad == k, .N]), d2n_cap, "capacidad", k, vw))),
  titulo("Modelo de revascularización en el episodio, OR (IC 95%)ᶜ"),
  fila_or("Edad 45–64 años (ref.: < 45)", "edad445-64"), fila_or("Edad 65–74 años (ref.: < 45)", "edad465-74"),
  fila_or("Edad ≥ 75 años (ref.: < 45)", "edad475+"), fila_or("Mujer (ref.: hombre)", "sexo_fMUJER"),
  fila_or("Severidad 2 (ref.: 0–1)", "sev2"), fila_or("Severidad 3 (ref.: 0–1)", "sev3"),
  rbindlist(lapply(2020:2025, function(y) fila_or(sprintf("Año %d (ref.: 2019)", y), sprintf("anio_f%d", y)))),
  fila_or("Capacidad ≥ 10 (ref.: < 10)", "capacidad≥ 10"),
  fila_mor("MOR con capacidad (IC 95%)ᵈ", "Con capacidad"),
  fila_mor("MOR sin capacidad (IC 95%)ᵈ", "Sin capacidad"),
  data.table(c1 = "Varianza explicada por la capacidad, %ᵈ", n = "", rv = f_d(o2$varianza_explicada_pct), es = "", ni = ""),
  use.names = FALSE)
if (any(is.na(t3$rv))) stop("Falta algún valor en la Tabla 3")
filas_tit <- which(t3$n == "" & t3$rv == "" & t3$es == "")
for (cc in names(t3)) set(t3, which(t3[[cc]] == ""), cc, " ")
setnames(t3, c(" ", "n", "Revascularización, % (IC 95%)", "Estudio vascular sin revascularización, % (IC 95%)", "Ninguno de los dos, % (IC 95%)"))
ft3 <- estilo(flextable(t3), c(2.3, 0.45, 1.15, 1.3, 0.95))
for (r in filas_tit) ft3 <- merge_at(ft3, i = r, j = 1:5)   # títulos de bloque a lo ancho de la tabla
ft3 <- bold(ft3, part = "header"); ft3 <- bold(ft3, i = filas_tit, j = 1); ft3 <- italic(ft3, i = filas_tit, j = 1)
ft3 <- padding(ft3, i = setdiff(seq_len(nrow(t3)), filas_tit), j = 1, padding.left = 8)
n_fuera_ventana <- m[anio >= 2022, .N] - nrow(ix)   # altas de 2022 con ingreso en 2021 (año previo en 2020, no enlazable)
notas3 <- c(
  "Categorías excluyentes; IC 95% de Clopper-Pearson; n por año, en la Tabla 2. Definiciones en la Tabla 1: revascularización sin los 50 episodios con marcador de diálisis y sin EAEI; estudio vascular: arteriografía 88.40, 88.42 u 88.48 o eco-Doppler 88.77.",
  paste0("ᵃ Revascularizaciones con EAEI en los egresos 2019–2025 del hospital sin amputación mayor. ᵇ Revascularización o estudio vascular en el episodio o en egresos del mismo paciente con alta en los 365 días antes del ingreso, en cualquier hospital GRD, unidos por el identificador 2021–2025 (ingresos desde el 1-1-2022; se excluyen ", f_n(n_fuera_ventana), " amputaciones con alta en 2022 e ingreso en 2021, cuyo año previo incluiría egresos de 2020, no enlazables). ᶜ Regresión logística mixta con intercepto aleatorio por hospital (61 hospitales; n = 18.400, sin 3 con sexo desconocido); IC 95% de Wald; severidad del GRD. ᵈ IC 95% por verosimilitud perfilada; varianza explicada: reducción de la varianza entre hospitales. EAEI: enfermedad arterial de extremidad inferior; GRD: grupos relacionados por el diagnóstico; IC 95%: intervalo de confianza del 95%; MOR: mediana de las odds ratio entre hospitales; OR: odds ratio; ref.: referencia."))
guarda_tabla(ft3, "Tabla 3. Revascularización y estudio vascular en amputaciones mayores en diabetes, 2019–2025",
             notas3, "Tabla3.docx")

# ---- 4. Tabla 1 ---------------------------------------------------------------------------
t1 <- data.table(
  Variable = c("Población y resultado", "Diabetes", "Amputación mayor", "Amputación menor",
               "Atención vascular", "Revascularización", "Marcador de diálisis", "Estudio vascular",
               "Ventana de 12 meses previos", "Capacidad vascular del hospital",
               "Condiciones registradas", "EAEI", "Infección",
               "Variables del episodio", "Servicio de Salud", "Semestre", "Edad", "Sexo", "Severidad",
               "Ingreso por urgencia", "Mortalidad intrahospitalaria", "Alta a hospitalización domiciliaria",
               "Denominador", "Beneficiarios FONASA", "Ajuste por edad y sexo"),
  Fuente = c("", "GRD", "GRD", "GRD", "", "GRD", "GRD", "GRD", "GRD", "GRD", "", "GRD", "GRD",
             "", "GRD", "GRD", "GRD", "GRD", "GRD", "GRD", "GRD", "GRD", "", "FONASA", "FONASA"),
  Def = c("",
          "CIE-10 E10–E14 en cualquiera de los 35 diagnósticos del egreso",
          "CIE-9-MC 84.13–84.19 (de la desarticulación de tobillo a la abdominopélvica) en cualquiera de los 30 procedimientos; se informa el nivel 84.13–84.14",
          "CIE-9-MC 84.11–84.12 (ortejos y pie); solo para la proporción mayores / total",
          "",
          "CIE-9-MC 39.50 (angioplastia no coronaria), 39.90 y 00.55 (stent periférico), 39.25 y 39.29 (bypass), 38.18 (endarterectomía) o 38.08 (incisión de arterias de extremidad inferior); con marcador de diálisis y sin EAEI cuenta como sin revascularización",
          "CIE-10 N18.0, N18.5, N18.6, Z99.2, Z49 o T82.4–T82.5, o CIE-9-MC 39.27, 39.42, 39.43, 39.49 o 39.95",
          "Arteriografía con contraste no especificada (CIE-9-MC 88.40), aortografía (88.42) o de extremidad inferior (88.48), o ecografía Doppler vascular periférica (88.77)",
          "Ingresos desde el 1-1-2022: egresos del mismo paciente (identificador 2021–2025) en cualquier hospital GRD con alta en los 365 días antes del ingreso, con revascularización o estudio vascular",
          "Revascularizaciones con EAEI en los egresos 2019–2025 del hospital sin amputación mayor: < 10 o ≥ 10",
          "",
          "CIE-10 I70.2, I73.9, I74.3–I74.5 o E10.5–E14.5 en cualquiera de los diagnósticos",
          "CIE-10 A40–A41, A48.0, L02–L03, M72.6 o M86 en cualquiera de los diagnósticos",
          "",
          "De residencia del paciente (29 Servicios); se excluyen los desconocidos",
          "Según la fecha de alta: enero–junio y julio–diciembre",
          "< 45, 45–64, 65–74 y ≥ 75 años (en 2025, desde tramos de 5 años)",
          "Hombre o mujer; los desconocidos se excluyen de modelos y tasas estandarizadas",
          "Nivel de severidad IR-GRD: menor (0–1), moderada (2), mayor (3)",
          "Tipo de ingreso «urgencia»", "Tipo de alta «fallecido»", "Tipo de alta «hospitalización domiciliaria»",
          "",
          "Beneficiarios ≥ 15 años a diciembre por Servicio de residencia, sexo y quinquenio de edad (15–19 a ≥ 80); en 2025, estructura 2024 por Servicio escalada a los totales nacionales por sexo y quinquenio (imputación)",
          "Método directo (tasas) e indirecto (casos esperados del modelo); estándar: beneficiarios ≥ 15 años de 2019 por sexo y quinquenio"))
setnames(t1, "Def", "Definición y códigos")
tit1 <- which(t1$Fuente == "" & t1[["Definición y códigos"]] == "")
for (cc in names(t1)) set(t1, which(t1[[cc]] == ""), cc, " ")
ft1 <- flextable(t1)
ft1 <- font(ft1, fontname = fuente, part = "all"); ft1 <- fontsize(ft1, size = 9, part = "all"); ft1 <- border_remove(ft1)
ft1 <- hline_top(ft1, border = borde, part = "header"); ft1 <- hline_bottom(ft1, border = borde, part = "header")
ft1 <- hline_bottom(ft1, border = borde, part = "body")
ft1 <- bold(ft1, part = "header"); ft1 <- bold(ft1, i = tit1, j = 1)
ft1 <- align(ft1, align = "left", part = "all"); ft1 <- valign(ft1, valign = "top", part = "body")
ft1 <- padding(ft1, padding.top = 0.5, padding.bottom = 0.5, padding.left = 2, padding.right = 2, part = "all")
ft1 <- padding(ft1, i = setdiff(seq_len(nrow(t1)), tit1), j = 1, padding.left = 8)
ft1 <- line_spacing(ft1, space = 1, part = "all"); ft1 <- width(ft1, width = c(1.6, 0.6, 3.9))
ft1 <- height_all(ft1, height = 0.05, part = "all"); ft1 <- hrule(ft1, rule = "atleast", part = "all")
guarda_tabla(ft1, "Tabla 1. Definiciones operacionales y códigos usados",
             c("Unidad de conteo: episodio de egreso de los 65 hospitales públicos presentes en 2019–2025. Revascularización y estudio vascular en el mismo episodio salvo en la ventana de 12 meses.",
               "CIE-10 y CIE-9-MC: Clasificación Internacional de Enfermedades, 10.ª revisión y 9.ª revisión, Modificación Clínica; EAEI: enfermedad arterial de extremidad inferior; FONASA: Fondo Nacional de Salud; GRD: grupos relacionados por el diagnóstico (FONASA); IR-GRD: GRD internacionales refinados."),
             "Tabla1.docx")

# ---- 5. Figuras 2 y 3 y leyendas ----------------------------------------------------------
coma <- function(d = 0) function(x) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
tema <- theme_classic(base_size = 10, base_family = "Liberation Serif") +
  theme(axis.text = element_text(color = "black"), axis.line = element_line(color = "black", linewidth = 0.4),
        axis.ticks = element_line(color = "black", linewidth = 0.4), legend.position = "top",
        legend.title = element_blank(), legend.key = element_blank())
guarda_fig <- function(g, archivo, ancho, alto) ggsave(file.path(sal, archivo), g, width = ancho, height = alto, units = "cm",
                                                       dpi = 300, device = "tiff", compression = "lzw", bg = "white")
# Figura 2: 2019 un poco arriba y 2025 un poco abajo de la línea de cada Servicio
ps <- copy(o1$por_servicio)
ps[, nombre := tools::toTitleCase(tolower(servicio_salud))]
ps[, nombre := gsub("\\bO Higgins\\b", "O'Higgins", gsub("\\bB\\. o\\b", "B. O", nombre))]
acentos <- c("Valparaiso" = "Valparaíso", "Reloncavi" = "Reloncaví", "Biobio" = "Biobío", "Aysen" = "Aysén", "Viña Del Mar" = "Viña del Mar")
for (k in names(acentos)) ps[, nombre := sub(k, acentos[[k]], nombre, fixed = TRUE)]
setorder(ps, estandarizada_2019); ps[, pos := seq_len(.N)]
desp <- 0.2
l2 <- rbind(ps[, .(pos = pos + desp, anio = "2019", t = estandarizada_2019, li = estandarizada_li_2019, ls = estandarizada_ls_2019)],
            ps[, .(pos = pos - desp, anio = "2025", t = estandarizada_2025, li = estandarizada_li_2025, ls = estandarizada_ls_2025)])
g2 <- ggplot(l2, aes(t, pos, fill = anio)) +
  geom_errorbarh(aes(xmin = li, xmax = ls), height = 0, linewidth = 0.35, color = "black") +
  geom_point(shape = 21, color = "black", size = 1.8) +
  scale_fill_manual(values = c("2019" = "white", "2025" = "black")) +
  scale_y_continuous(breaks = ps$pos, labels = ps$nombre, expand = expansion(add = 0.6)) +
  scale_x_continuous(labels = coma(0), limits = c(0, NA), expand = expansion(mult = c(0, 0.03))) +
  labs(x = "Tasa estandarizada por 100.000 beneficiarios de 15 años o más", y = NULL) + tema +
  theme(axis.text.y = element_text(size = 7.5))
guarda_fig(g2, "Figura2.tif", 16, 18)
# Figura 3: eje de 0 a 40%; intervalos que pasan de 40% se cortan con una flecha
tope <- 40
ph <- copy(o2$por_hospital)[, x := seq_len(.N)]
ph[, grupo := factor(fifelse(capacidad == "≥ 10", "Capacidad ≥ 10 revascularizaciones", "Capacidad < 10 revascularizaciones"),
                     levels = c("Capacidad < 10 revascularizaciones", "Capacidad ≥ 10 revascularizaciones"))]
ph[, ls_corte := pmin(ls, tope)]
cortados <- ph[ls > tope]
if (any(ph$pct > tope)) stop("Algún punto pasa de 40%")
g3f <- ggplot(ph, aes(x, pct, fill = grupo)) +
  geom_hline(yintercept = o2$proporcion_global, linewidth = 0.4, color = "black", linetype = "dashed") +
  geom_errorbar(aes(ymin = li, ymax = ls_corte), width = 0, linewidth = 0.35, color = "black") +
  geom_segment(data = cortados, aes(x = x, xend = x, y = tope - 3, yend = tope), inherit.aes = FALSE,
               linewidth = 0.35, arrow = arrow(length = unit(1.6, "mm"), type = "closed")) +
  geom_point(shape = 21, color = "black", size = 1.8) +
  scale_fill_manual(values = c("Capacidad < 10 revascularizaciones" = "white", "Capacidad ≥ 10 revascularizaciones" = "black")) +
  scale_x_continuous(breaks = NULL, expand = expansion(add = 1)) +
  scale_y_continuous(breaks = seq(0, tope, 10), labels = function(v) paste0(v, "%"), expand = c(0, 0)) +
  coord_cartesian(ylim = c(0, tope), clip = "on") +
  labs(x = "Hospitales, de menor a mayor proporción", y = "Revascularización en amputados") + tema
guarda_fig(g3f, "Figura3.tif", 16, 9)
glob <- f_d(o2$proporcion_global)
corte_txt <- if (nrow(cortados)) sprintf(" El eje vertical llega hasta 40%%; %s que pasa%s de ese valor se corta%s en el borde y se marca%s con una flecha (%s).",
  if (nrow(cortados) == 1) "el intervalo" else sprintf("los %d intervalos", nrow(cortados)),
  if (nrow(cortados) == 1) "" else "n", if (nrow(cortados) == 1) "" else "n", if (nrow(cortados) == 1) "" else "n",
  paste(sprintf("hospital con %s amputaciones y %s revascularizaciones: límite superior %s%%", cortados$amputaciones, cortados$revasc, f_d(cortados$ls)), collapse = "; ")) else ""
ley <- c(
  "Leyendas de las figuras (Fase 5-B2, corregidas en la B2b)", "",
  "Figura 1. Tasa semestral de amputación mayor en personas con diabetes por 100.000 beneficiarios del Fondo Nacional de Salud (FONASA) de 15 años o más, estandarizada por edad y sexo, red pública chilena, 2019–2025. Los círculos son la tasa estandarizada por el método directo (población estándar: beneficiarios FONASA de 15 años o más de 2019 por sexo y quinquenio de edad) y las barras, su intervalo de confianza del 95% de Fay y Feuer. Semestre según la fecha de alta; S1: enero a junio; S2: julio a diciembre. Persona-años: beneficiarios del año × 0,5. Excluye 1 episodio de una persona menor de 15 años y 3 con sexo desconocido.",
  "",
  "Figura 2. Tasa de amputación mayor en personas con diabetes por 100.000 beneficiarios FONASA de 15 años o más, estandarizada por edad y sexo, por Servicio de Salud de residencia, 2019 (círculo blanco, algo más arriba) y 2025 (círculo negro, algo más abajo). Las barras son el intervalo de confianza del 95% de Fay y Feuer. Servicios ordenados por la tasa de 2019. Los beneficiarios 2025 por Servicio se imputaron escalando la estructura 2024 por sexo y quinquenio a los totales nacionales 2025 del tablero público de FONASA. FONASA: Fondo Nacional de Salud.",
  "",
  paste0(sprintf("Figura 3. Proporción de amputaciones mayores en personas con diabetes con revascularización en el mismo episodio, por hospital (61 hospitales), 2019–2025, ordenados de menor a mayor. Círculo negro: hospital con 10 o más revascularizaciones de extremidad inferior con diagnóstico de enfermedad arterial de extremidad inferior en sus egresos 2019–2025 sin amputación mayor; círculo blanco: menos de 10. Las barras son el intervalo de confianza del 95%% de Clopper-Pearson. La línea discontinua marca la proporción global (%s%%).", glob),
         corte_txt,
         " Revascularización: CIE-9-MC 39.50, 39.90, 00.55, 39.29, 38.18, 39.25 o 38.08; los episodios con marcador de diálisis y sin enfermedad arterial registrada cuentan como sin revascularización."))
writeLines(ley, file.path(sal, "Leyendas_figuras_B2.txt"), useBytes = TRUE)

# ---- 6. Respaldo_B2.xlsx (hojas 1b, 6 y 7) ------------------------------------------------
wb <- loadWorkbook(busca(ent_b2, "Respaldo_B2.xlsx"))
st_tit <- createStyle(textDecoration = "bold", fontSize = 11); st_cab <- createStyle(textDecoration = "bold", border = "bottom")
st_nota <- createStyle(textDecoration = "italic", fontColour = "#404040")
ultima <- function(h) { d <- read.xlsx(wb, sheet = h, colNames = FALSE, skipEmptyRows = FALSE); if (is.null(d)) 0L else nrow(d) }
fila_act <- list(); registro <- list()
bloque <- function(h, clave, titulo, datos, nota = NULL) {
  if (is.null(fila_act[[h]])) fila_act[[h]] <<- ultima(h) + 3L
  r <- fila_act[[h]]
  writeData(wb, h, titulo, startRow = r); addStyle(wb, h, st_tit, rows = r, cols = 1); r <- r + 1L
  if (!is.null(nota)) { writeData(wb, h, nota, startRow = r); addStyle(wb, h, st_nota, rows = r, cols = 1); r <- r + 1L }
  datos <- as.data.frame(datos); writeData(wb, h, datos, startRow = r, keepNA = FALSE)
  addStyle(wb, h, st_cab, rows = r, cols = seq_len(ncol(datos)), gridExpand = TRUE)
  registro[[clave]] <<- list(hoja = h, fila_cab = r, columnas = names(datos), datos = datos)
  fila_act[[h]] <<- r + nrow(datos) + 2L
}
celda <- function(clave, i, col) { b <- registro[[clave]]; j <- match(col, b$columnas)
  if (is.na(j) || i < 1 || i > nrow(b$datos)) stop("Celda no encontrada: ", clave, " / ", col)
  list(hoja = b$hoja, celda = paste0(int2col(j), b$fila_cab + i), valor = b$datos[[col]][i]) }
fila_de <- function(clave, ...) { b <- registro[[clave]]$datos; cond <- list(...); ok <- rep(TRUE, nrow(b))
  for (k in names(cond)) ok <- ok & as.character(b[[k]]) == as.character(cond[[k]]); w <- which(ok)
  if (length(w) != 1) stop("Fila no única en ", clave); w }
# Hoja 1b: la decisión 8 se agrega como una fila más de la tabla de decisiones
h1 <- "1b. Cambios por la revisión"
d1 <- read.xlsx(wb, sheet = h1, colNames = FALSE, skipEmptyRows = FALSE)
if (!any(grepl("88.40, 88.42", d1[[3]], fixed = TRUE))) {
  writeData(wb, h1, data.frame(n = 8L, fecha = "30-11-2026",
    decision = "Estudio vascular (en el episodio y en la ventana de 12 meses): arteriografía solo 88.40 (no especificada), 88.42 (aortografía) u 88.48 (extremidad inferior), o eco-Doppler 88.77 (sin cambios). Se quitan 88.41, 88.43, 88.44, 88.47 y 88.49. Revascularización sin cambios.",
    motivo = "El rango 88.40–88.49 incluía arteriografías cerebrales, pulmonares, torácicas y abdominales, que no evalúan la circulación de la extremidad inferior (B2: 197 amputaciones entraban a «algún procedimiento vascular» solo por arteriografías distintas de 88.48)."),
    startRow = nrow(d1) + 1L, colNames = FALSE)
}
h6 <- "6. Resultados"; h7 <- "7. Diagnóstico"
# Bloques de la B2 que la B2b reemplaza: se marcan en su título
d6 <- read.xlsx(wb, sheet = h6, colNames = FALSE, skipEmptyRows = FALSE)
for (pfx in c("2a) ", "2b) ", "2d) ", "2d2) ")) {
  i <- which(startsWith(as.character(d6[[1]]), pfx))
  if (length(i) == 1 && !grepl("REEMPLAZADO", d6[[1]][i]))
    writeData(wb, h6, paste0(d6[[1]][i], " — REEMPLAZADO en la B2b para estudio vascular, ninguno y algún procedimiento vascular (la revascularización no cambia)"), startRow = i + 1L, startCol = 1)
}
bloque(h6, "b2b_a", "B2b-2a) Revascularización, estudio vascular sin revascularización y ninguno, por año y total, con el estudio vascular nuevo (88.40, 88.42, 88.48 u 88.77; % e IC 95% Clopper-Pearson)", a2n)
bloque(h6, "b2b_b", "B2b-2b) Por estrato de EAEI × infección, 2019–2025", b2n)
bloque(h6, "b2b_c", "B2b-2c) Por capacidad vascular del hospital", c2n)
bloque(h6, "b2b_c_antes", "B2b-2c0) Por capacidad, definición anterior (para comparar)", c2_antes)
bloque(h6, "b2b_d", "B2b-2d) En el episodio o en los 12 meses previos (amputaciones 2022–2025), por año y total; categorías excluyentes", d2n_anio,
       nota = "v_revasc = revascularización previa o en el episodio; v_estudio = estudio vascular previo o en el episodio, sin revascularización; v_ninguno = ninguno de los dos; algun_vascular = v_revasc + v_estudio.")
bloque(h6, "b2b_d_cap", "B2b-2d2) En el episodio o en los 12 meses previos, por capacidad (2022–2025)", d2n_cap)
bloque(h7, "b2b_cambio", "B2b) Episodios según categoría con la definición B2 (filas) y B2b (columnas)", cambio_cat)
bloque(h7, "b2b_art", "B2b) Arteriografías y estudio vascular, definición anterior y nueva (18.403 episodios)", art_quitadas)
bloque(h7, "b2b_ventana", "B2b) Ventana de 12 meses: algún procedimiento vascular, B2 frente a B2b", d2_cambio)
saveWorkbook(wb, file.path(sal, "Respaldo_B2.xlsx"), overwrite = TRUE)

# ---- 7. cifras_texto_B2.csv ---------------------------------------------------------------
cif <- fread(busca(ent_b2, "cifras_texto_B2.csv"), encoding = "UTF-8")
quitar <- grepl("^estudio_sin_revasc|^ninguno2|algun_vascular", cif$cifra)
cif <- cif[!quitar]
nuevas <- list()
C <- function(seccion, cifra, texto, ...) { refs <- list(...)
  nuevas[[length(nuevas) + 1]] <<- data.table(seccion = seccion, cifra = cifra, texto = texto, hoja = refs[[1]]$hoja,
    celdas = paste(vapply(refs, `[[`, "", "celda"), collapse = "; "),
    valores_exactos = paste(vapply(refs, function(r) format(r$valor, digits = 15), ""), collapse = "; ")) }
ci3 <- function(clave, i) { a <- lapply(c("pct", "li", "ls"), function(cc) celda(clave, i, cc))
  list(a = a, txt = sprintf("%s (IC 95%% %s–%s)", f_d(a[[1]]$valor), f_d(a[[2]]$valor), f_d(a[[3]]$valor))) }
etq <- c(estudio_sin_revasc = "Estudio vascular sin revascularización", ninguno = "Ninguno de los dos",
         v_revasc = "Revascularización previa o en el episodio", v_estudio = "Estudio vascular (sin revascularización) previo o en el episodio",
         v_ninguno = "Ninguno de los dos, previo o en el episodio", algun_vascular = "Algún procedimiento vascular previo o en el episodio")
for (v in c("estudio_sin_revasc", "ninguno")) {
  r <- ci3("b2b_a", fila_de("b2b_a", periodo = "2019–2025", variable = v)); do.call(C, c(list("Objetivo 2 (B2b)", sprintf("%s, 2019–2025 (%%)", etq[[v]]), r$txt), r$a))
  rr <- registro[["b2b_a"]]$datos; rr <- rr[rr$variable == v & rr$periodo != "2019–2025", ]
  a <- list(celda("b2b_a", fila_de("b2b_a", periodo = rr$periodo[which.min(rr$pct)], variable = v), "pct"),
            celda("b2b_a", fila_de("b2b_a", periodo = rr$periodo[which.max(rr$pct)], variable = v), "pct"))
  do.call(C, c(list("Objetivo 2 (B2b)", sprintf("%s: rango por año (%%)", etq[[v]]), sprintf("%s–%s", f_d(a[[1]]$valor), f_d(a[[2]]$valor))), a))
  for (s in levels(m$estrato)) { r <- ci3("b2b_b", fila_de("b2b_b", estrato = s, variable = v))
    do.call(C, c(list("Objetivo 2 (B2b)", sprintf("%s, %s (%%)", etq[[v]], s), r$txt), r$a)) }
  for (k in c("< 10", "≥ 10")) { r <- ci3("b2b_c", fila_de("b2b_c", capacidad = k, variable = v))
    do.call(C, c(list("Objetivo 2 (B2b)", sprintf("%s, capacidad %s (%%)", etq[[v]], k), r$txt), r$a)) }
}
for (v in c("v_revasc", "v_estudio", "v_ninguno", "algun_vascular")) {
  r <- ci3("b2b_d", fila_de("b2b_d", periodo = "2022–2025", variable = v)); do.call(C, c(list("Objetivo 2 (B2b)", sprintf("12 meses previos, %s, 2022–2025 (%%)", etq[[v]]), r$txt), r$a))
  for (k in c("< 10", "≥ 10")) { r <- ci3("b2b_d_cap", fila_de("b2b_d_cap", capacidad = k, variable = v))
    do.call(C, c(list("Objetivo 2 (B2b)", sprintf("12 meses previos, %s, capacidad %s (%%)", etq[[v]], k), r$txt), r$a)) }
}
x <- celda("b2b_art", fila_de("b2b_art", medida = "Episodios que cambian de categoría (todos: de estudio vascular a ninguno)"), "n")
C("Objetivo 2 (B2b)", "Episodios que cambian de categoría frente a la B2", f_n(x$valor), x)
x <- celda("b2b_ventana", fila_de("b2b_ventana", medida = "Pasan de «algún procedimiento vascular» a «ninguno»"), "n")
C("Objetivo 2 (B2b)", "Amputaciones 2022–2025 que dejan de tener algún procedimiento vascular", f_n(x$valor), x)
nuevas <- rbindlist(nuevas)
cif <- rbind(cif, nuevas)
fwrite(cif, file.path(sal, "cifras_texto_B2.csv"), sep = ";", bom = TRUE)

# Verificación: cada celda citada (nueva) coincide con su valor exacto en el Excel guardado
wb2 <- loadWorkbook(file.path(sal, "Respaldo_B2.xlsx")); hojas <- list(); malas <- 0L; total <- 0L
for (i in seq_len(nrow(cif))) {
  h <- cif$hoja[i]; if (is.null(hojas[[h]])) hojas[[h]] <- read.xlsx(wb2, sheet = h, colNames = FALSE, skipEmptyRows = FALSE, skipEmptyCols = FALSE)
  ce <- strsplit(cif$celdas[i], "; ")[[1]]; ex <- strsplit(cif$valores_exactos[i], "; ")[[1]]
  for (k in seq_along(ce)) { total <- total + 1L
    v <- hojas[[h]][as.integer(gsub("[A-Z]", "", ce[k])), convertFromExcelRef(ce[k])]
    ok <- if (!is.na(suppressWarnings(as.numeric(ex[k])))) isTRUE(all.equal(as.numeric(v), as.numeric(ex[k]), tolerance = 1e-12)) else identical(as.character(v), ex[k])
    if (!ok) { malas <- malas + 1L; cat("No coincide:", cif$cifra[i], ce[k], "\n") } }
}
if (malas > 0) stop("Hay celdas citadas que no coinciden con el Excel")

# ---- 8. resultados_B2.rds y Resumen_B2b.md ------------------------------------------------
rb <- readRDS(busca(ent_b2, "resultados_B2.rds"))
rb$b2b <- list(fecha = "30-11-2026", codigos_arteriografia = cod_art_nueva, por_anio = a2n, por_estrato = b2n, por_capacidad = c2n,
               por_capacidad_definicion_anterior = c2_antes, ventana_anio = d2n_anio, ventana_capacidad = d2n_cap,
               cambio_categoria = cambio_cat, arteriografias = art_quitadas, ventana_cambio = d2_cambio, tabla3 = t3)
rb$cifras_texto <- cif
saveRDS(rb, file.path(sal, "resultados_B2.rds"))

ant <- function(d, keycol, key, v) d[get(keycol) == key & variable == v]
linea <- function(txt, a, d) sprintf("- %s: %s → %s", txt, f_ci(a$pct, a$li, a$ls), f_ci(d$pct, d$li, d$ls))
md <- c("# Fase 5-B2b: corrección del estudio vascular — cifras que cambiaron (antes → después)", "",
        sprintf("Generado el %s. Estudio vascular nuevo: arteriografía 88.40, 88.42 u 88.48, o eco-Doppler 88.77. La revascularización no cambia (6,4%%; 1.178 episodios). %% (IC 95%%).", format(Sys.Date(), "%d-%m-%Y")), "",
        "**Episodios**",
        sprintf("- Cambian de categoría frente a la B2: %s de 18.403 (todos pasan de estudio vascular sin revascularización a ninguno de los dos)", f_n(n_cambian)),
        sprintf("- Con estudio vascular (cualquiera): %s → %s", f_n(sum(m$estudio_vasc)), f_n(sum(m$estudio_nuevo))), "",
        "**2019–2025**",
        linea("Estudio vascular sin revascularización", ant(o2$a2, "periodo", "2019–2025", "estudio_sin_revasc"), ant(a2n, "periodo", "2019–2025", "estudio_sin_revasc")),
        linea("Ninguno de los dos", ant(o2$a2, "periodo", "2019–2025", "ninguno2"), ant(a2n, "periodo", "2019–2025", "ninguno")), "",
        "**Por año (estudio vascular sin revascularización; ninguno de los dos)**")
for (y in as.character(anios)) md <- c(md, sprintf("- %s: %s → %s; %s → %s", y,
  f_d(ant(o2$a2, "periodo", y, "estudio_sin_revasc")$pct), f_d(ant(a2n, "periodo", y, "estudio_sin_revasc")$pct),
  f_d(ant(o2$a2, "periodo", y, "ninguno2")$pct), f_d(ant(a2n, "periodo", y, "ninguno")$pct)))
md <- c(md, "", "**Por estrato de EAEI × infección**")
for (s in levels(m$estrato)) md <- c(md,
  linea(sprintf("%s, estudio vascular sin revascularización", s), ant(o2$b2, "estrato", s, "estudio_sin_revasc"), ant(b2n, "estrato", s, "estudio_sin_revasc")),
  linea(sprintf("%s, ninguno de los dos", s), ant(o2$b2, "estrato", s, "ninguno2"), ant(b2n, "estrato", s, "ninguno")))
md <- c(md, "", "**Por capacidad vascular del hospital**")
for (k in c("< 10", "≥ 10")) md <- c(md,
  linea(sprintf("Capacidad %s, estudio vascular sin revascularización", k), ant(c2_antes, "capacidad", k, "estudio_sin_revasc_b2"), ant(c2n, "capacidad", k, "estudio_sin_revasc")),
  linea(sprintf("Capacidad %s, ninguno de los dos", k), ant(c2_antes, "capacidad", k, "ninguno_b2"), ant(c2n, "capacidad", k, "ninguno")))
md <- c(md, "", "**Episodio o 12 meses previos (amputaciones 2022–2025)**",
  linea("Algún procedimiento vascular previo o en el episodio, total", ant(o2$d2_anio, "periodo", "2022–2025", "algun_vascular"), ant(d2n_anio, "periodo", "2022–2025", "algun_vascular")))
for (k in c("< 10", "≥ 10")) md <- c(md, linea(sprintf("Ídem, capacidad %s", k), ant(o2$d2_capacidad, "capacidad", k, "algun_vascular"), ant(d2n_cap, "capacidad", k, "algun_vascular")))
md <- c(md, sprintf("- Dejan de tener algún procedimiento vascular: %s de %s amputaciones", f_n(d2_cambio[4, n]), f_n(nrow(ix))),
  "- Categorías nuevas de la Tabla 3 (sin valor anterior): revascularización previa o en el episodio; estudio vascular sin revascularización previo o en el episodio; ninguno de los dos:")
for (k in c("2022–2025", "< 10", "≥ 10")) {
  d <- if (k == "2022–2025") d2n_anio[periodo == k] else d2n_cap[capacidad == k]
  md <- c(md, sprintf("  - %s: %s; %s; %s", if (k == "2022–2025") "Total" else paste("Capacidad", k),
    f_ci(d[variable == "v_revasc", pct], d[variable == "v_revasc", li], d[variable == "v_revasc", ls]),
    f_ci(d[variable == "v_estudio", pct], d[variable == "v_estudio", li], d[variable == "v_estudio", ls]),
    f_ci(d[variable == "v_ninguno", pct], d[variable == "v_ninguno", li], d[variable == "v_ninguno", ls])))
}
md <- c(md, "", sprintf("Celdas de origen en cifras_texto_B2.csv (sección «Objetivo 2 (B2b)»); %d celdas citadas verificadas contra Respaldo_B2.xlsx.", total))
writeLines(md, file.path(sal, "Resumen_B2b.md"), useBytes = TRUE)
cat("B2b lista. Cambian de categoría:", n_cambian, "| celdas verificadas:", total, "\n")
print(cambio_cat); print(art_quitadas); print(d2_cambio)
