# =============================================================================
# 07d_tablas_figuras.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
#           2019–2025 (Rev Chil Endocrinol Diabetes)
# Fase 5-B2 — Perfil por año (punto 3), Tablas 2 y 3 (Word) y Figuras 1–3
# (TIFF, 300 dpi, blanco y negro) con sus leyendas.
#
# Uso:  Rscript 07d_tablas_figuras.R <carpeta_fase1> <carpeta_b1_salidas> <carpeta_res> <carpeta_entrega>
#   carpeta_fase1:      episodios_amputacion_2019_2025.rds
#   carpeta_b1_salidas: Diagnostico_revision_B1.xlsx (cobertura REM BS, hoja 7)
#   carpeta_res:        obj1.rds y obj2.rds (de 07b y 07c)
# Salidas: perfil.rds en carpeta_res; Tabla2.docx, Tabla3.docx, Figura1–3.tif y
#          Leyendas_figuras_B2.txt en carpeta_entrega.
# Formato de la revista: Times New Roman, coma decimal y punto de miles, sin
# líneas verticales, líneas horizontales solo bajo el título y los encabezados
# (y cierre de la tabla), notas y abreviaturas al pie, una página por tabla.
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(openxlsx); library(flextable); library(officer); library(ggplot2) })
args <- commandArgs(trailingOnly = TRUE)
f1 <- args[1]; b1s <- args[2]; res <- args[3]; ent <- args[4]
dir.create(ent, showWarnings = FALSE, recursive = TRUE)
busca <- function(dir, nombre) {
  r <- list.files(dir, paste0("^", gsub(".", "\\.", nombre, fixed = TRUE), "$"), recursive = TRUE, full.names = TRUE)
  if (!length(r)) stop("No se encontró ", nombre, " en ", dir); r[1]
}
anios <- 2019:2025
o1 <- readRDS(file.path(res, "obj1.rds")); o2 <- readRDS(file.path(res, "obj2.rds"))

# ---- Formato chileno --------------------------------------------------------------
f_n  <- function(x) formatC(round(x), format = "d", big.mark = ".", decimal.mark = ",")
f_d  <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
f_ci <- function(x, li, ls, d = 1) sprintf("%s (%s–%s)", f_d(x, d), f_d(li, d), f_d(ls, d))
f_ci2 <- function(x, li, ls, d = 1) sprintf("%s\n(%s–%s)", f_d(x, d), f_d(li, d), f_d(ls, d))   # Tabla 2: IC en segunda línea
f_np <- function(x, n) sprintf("%s (%s)", f_n(x), f_d(100 * x / n))

# ---- 3. Perfil por año ------------------------------------------------------------------
todo <- readRDS(busca(f1, "episodios_amputacion_2019_2025.rds"))
m <- todo[incluido == TRUE]
if (nrow(m) != 18403) stop("El universo no es 18.403")
limpia_dx <- function(x) gsub("[^A-Z0-9]", "", toupper(x))
tiene_pref <- function(codigos, pref) vapply(codigos, function(cs)
  any(vapply(pref, function(p) any(startsWith(cs, p)), logical(1))), logical(1))
dx <- lapply(strsplit(m$dx_todos, ";", fixed = TRUE), limpia_dx)
m[, `:=`(eaei = tiene_pref(dx, c("I702", "I739", "I743", "I744", "I745", "E105", "E115", "E125", "E135", "E145")),
         infeccion = tiene_pref(dx, c("A40", "A41", "L02", "L03", "M86", "M726", "A480")))]
if (sum(m$eaei) != sum(o2$episodios$eaei) || sum(m$infeccion) != sum(o2$episodios$infeccion)) stop("EAEI o infección no coinciden con 07c")
# Total de amputaciones en diabéticos de los 65 hospitales con Servicio válido (84.10–84.19)
tot_amp <- todo[diabetes == TRUE & hosp_comun == TRUE & servicio_valido == TRUE]
if (tot_amp[amp_mayor == TRUE, .N] != 18403) stop("La base de amputaciones totales no reproduce el universo")
perfil_de <- function(x, ta) {
  n <- nrow(x); e <- x[!is.na(estadia), estadia]
  data.table(
    indicador = c("Amputaciones mayores", "Hombres", "Edad < 45 años", "Edad 45–64 años", "Edad 65–74 años", "Edad ≥ 75 años",
                  "Ingreso por urgencia", "Estadía: mediana", "Estadía: percentil 25", "Estadía: percentil 75", "Estadía: episodios con dato",
                  "Fallecidos en el hospital", "Alta a hospitalización domiciliaria", "EAEI registrada", "Infección registrada",
                  "Amputaciones de extremidad inferior (cualquier nivel)", "Nivel más proximal 84.13 o 84.14"),
    n = c(n, sum(x$sexo == "HOMBRE"), sum(x$grupo_edad == "<45"), sum(x$grupo_edad == "45-64"), sum(x$grupo_edad == "65-74"),
          sum(x$grupo_edad == "75+"), sum(x$urgencia), median(e), quantile(e, .25), quantile(e, .75), length(e),
          sum(x$fallecido), sum(x$tipo_alta == "HOSPITALIZACIÓN DOMICILIARIA"), sum(x$eaei), sum(x$infeccion),
          nrow(ta), sum(x$nivel_mayor %chin% c("84.13", "84.14"))),
    denominador = c(n, n, n, n, n, n, n, NA, NA, NA, n, n, n, n, n, NA, n))[, pct := 100 * n / denominador][
    indicador == "Amputaciones de extremidad inferior (cualquier nivel)", pct := 100 * n_mayor_aux(ta)][]
}
n_mayor_aux <- function(ta) mean(ta$amp_mayor)
perfil <- rbindlist(lapply(c(as.list(anios), list(anios)), function(y) {
  p <- perfil_de(m[anio %in% y], tot_amp[anio %in% y])
  p[, periodo := if (length(y) > 1) "2019–2025" else as.character(y)]
}))
perfil[indicador == "Amputaciones de extremidad inferior (cualquier nivel)",
       indicador := "Amputaciones de extremidad inferior en diabéticos (cualquier nivel); pct = % mayores"]
# Episodios repetidos de una misma persona en el mismo año (identificador del año)
repet <- m[, .(episodios = .N, personas = uniqueN(id_paciente)), keyby = anio][, `:=`(repetidos = episodios - personas)][, pct := 100 * repetidos / episodios]
# Cobertura REM BS (de la B1, hoja 7)
h7 <- read.xlsx(busca(b1s, "Diagnostico_revision_B1.xlsx"), sheet = "7. Cobertura por Servicio", colNames = FALSE, skipEmptyRows = FALSE)
i_a <- which(h7$X1 == "id_servicio")[1]; i_a2 <- which(grepl("^a2\\)", h7$X1))
ta7 <- as.data.table(h7[(i_a + 1):(i_a2 - 1), 1:10]); setnames(ta7, as.character(unlist(h7[i_a, 1:10])))
ta7 <- ta7[!is.na(anio)][, `:=`(anio = as.integer(anio), pct_en_hosp_grd = as.numeric(pct_en_hosp_grd))]
nac7 <- as.data.table(h7[(i_a2 + 2):(i_a2 + 8), 1:2]); setnames(nac7, c("anio", "pct")); nac7[, `:=`(anio = as.integer(anio), pct = as.numeric(pct))]
cob_bs <- data.table(medida = c("Nacional 2019", "Nacional 2025", "Por Servicio 2019: mínimo", "Por Servicio 2019: máximo",
                                "Por Servicio 2025: mínimo", "Por Servicio 2025: máximo"),
                     pct = c(nac7[anio == 2019, pct], nac7[anio == 2025, pct], ta7[anio == 2019, min(pct_en_hosp_grd, na.rm = TRUE)],
                             ta7[anio == 2019, max(pct_en_hosp_grd, na.rm = TRUE)], ta7[anio == 2025, min(pct_en_hosp_grd, na.rm = TRUE)],
                             ta7[anio == 2025, max(pct_en_hosp_grd, na.rm = TRUE)]))
saveRDS(list(perfil = perfil, repetidos = repet, cobertura_rem_bs = cob_bs), file.path(res, "perfil.rds"))

# ---- Estilo de tablas -------------------------------------------------------------------
fuente <- "Times New Roman"
borde <- fp_border(color = "black", width = 0.75)
estilo <- function(ft, ancho) {
  ft <- font(ft, fontname = fuente, part = "all"); ft <- fontsize(ft, size = 9, part = "all")
  ft <- border_remove(ft)
  ft <- hline_top(ft, border = borde, part = "header"); ft <- hline_bottom(ft, border = borde, part = "header")
  ft <- hline_bottom(ft, border = borde, part = "body")
  ft <- align(ft, j = 1, align = "left", part = "all"); ft <- align(ft, j = -1, align = "center", part = "all")
  ft <- valign(ft, valign = "center", part = "all")
  ft <- padding(ft, padding.top = 0, padding.bottom = 0, padding.left = 2, padding.right = 2, part = "all")
  ft <- line_spacing(ft, space = 1, part = "all"); ft <- width(ft, width = ancho)
  ft <- height_all(ft, height = 0.05, part = "all"); ft <- hrule(ft, rule = "atleast", part = "all")
  ft
}
par_txt <- function(txt, size = 9, bold = FALSE, italic = FALSE)
  fpar(ftext(txt, fp_text(font.family = fuente, font.size = size, bold = bold, italic = italic)),
       fp_p = fp_par(line_spacing = 1, padding.bottom = 2))
guarda_tabla <- function(ft, titulo, notas, archivo, horizontal) {
  doc <- read_docx()
  doc <- body_add_fpar(doc, par_txt(titulo, size = 10, bold = TRUE))
  doc <- body_add_flextable(doc, ft, align = "left")
  for (nt in notas) doc <- body_add_fpar(doc, par_txt(nt, size = 8))
  ps <- if (horizontal) page_size(width = 8.5, height = 11, orient = "landscape") else page_size(width = 8.5, height = 11, orient = "portrait")
  doc <- body_set_default_section(doc, prop_section(page_size = ps, type = "continuous",
           page_margins = page_mar(top = 3 / 2.54, bottom = 3 / 2.54, left = 3 / 2.54, right = 3 / 2.54, header = 0.4, footer = 0.4, gutter = 0)))
  print(doc, target = file.path(ent, archivo))
}
etiquetas_periodo <- c(as.character(anios), "2019–2025")

# ---- Tabla 2 ---------------------------------------------------------------------------
ta <- o1$tasa_anio; rr <- o1$rr_anio
celda_p <- function(ind, d = 1) sapply(etiquetas_periodo, function(p) { r <- perfil[periodo == p & indicador == ind]; f_np(r$n, r$denominador) })
t2 <- rbind(
  data.table(c1 = "Amputaciones mayores, n", t(sapply(etiquetas_periodo, function(p) f_n(perfil[periodo == p & indicador == "Amputaciones mayores", n])))),
  data.table(c1 = "Beneficiarios FONASA ≥ 15 años, n", t(c(sapply(as.character(anios), function(p) f_n(ta[periodo == p, beneficiarios_15mas])), "—"))),
  data.table(c1 = "Tasa cruda por 100.000 (IC 95%)ᵃ", t(sapply(etiquetas_periodo, function(p) { r <- ta[periodo == p]; f_ci2(r$cruda, r$cruda_li, r$cruda_ls) }))),
  data.table(c1 = "Tasa estandarizada por 100.000 (IC 95%)ᵇ", t(sapply(etiquetas_periodo, function(p) { r <- ta[periodo == p]; f_ci2(r$estandarizada, r$estandarizada_li, r$estandarizada_ls) }))),
  data.table(c1 = "Razón de tasas ajustada frente a 2019 (IC 95%)ᶜ", t(c("1 (referencia)", sapply(2020:2025, function(y) { r <- rr[anio == y]; f_ci2(r$rr, r$rr_li, r$rr_ls, 2) }), "—"))),
  data.table(c1 = "Hombres, n (%)", t(celda_p("Hombres"))),
  data.table(c1 = "Edad < 45 años, n (%)", t(celda_p("Edad < 45 años"))),
  data.table(c1 = "Edad 45–64 años, n (%)", t(celda_p("Edad 45–64 años"))),
  data.table(c1 = "Edad 65–74 años, n (%)", t(celda_p("Edad 65–74 años"))),
  data.table(c1 = "Edad ≥ 75 años, n (%)", t(celda_p("Edad ≥ 75 años"))),
  data.table(c1 = "Ingreso por urgencia, n (%)", t(celda_p("Ingreso por urgencia"))),
  data.table(c1 = "Estadía, días, mediana (RIC)", t(sapply(etiquetas_periodo, function(p) { r <- perfil[periodo == p]
    sprintf("%s (%s–%s)", f_n(r[indicador == "Estadía: mediana", n]), f_n(r[indicador == "Estadía: percentil 25", n]), f_n(r[indicador == "Estadía: percentil 75", n])) }))),
  data.table(c1 = "Fallecidos en el hospital, n (%)", t(celda_p("Fallecidos en el hospital"))),
  data.table(c1 = "Alta a hospitalización domiciliaria, n (%)", t(celda_p("Alta a hospitalización domiciliaria"))),
  data.table(c1 = "EAEI registrada, n (%)", t(celda_p("EAEI registrada"))),
  data.table(c1 = "Infección registrada, n (%)", t(celda_p("Infección registrada"))),
  data.table(c1 = "Mayores sobre el total de amputaciones, %ᵈ", t(sapply(etiquetas_periodo, function(p)
    f_d(perfil[periodo == p & grepl("cualquier nivel", indicador), pct])))),
  data.table(c1 = "Nivel más proximal 84.13 o 84.14, n (%)ᵉ", t(celda_p("Nivel más proximal 84.13 o 84.14"))),
  use.names = FALSE)
setnames(t2, c("Característica", etiquetas_periodo))
ft2 <- estilo(flextable(t2), c(2.35, rep(0.83, 8)))
ft2 <- bold(ft2, part = "header")
notas2 <- c(
  "Amputación mayor: CIE-9-MC 84.13–84.19 en personas con diabetes (CIE-10 E10–E14), 65 hospitales públicos presentes en los siete años; año según la fecha de alta. Beneficiarios FONASA ≥ 15 años en diciembre de cada año; en 2025, total nacional del tablero público de FONASA.",
  "ᵃ Numerador: episodios de personas de 15 años o más (n = 18.402). IC 95% de Poisson exacto. ᵇ Método directo; población estándar: beneficiarios FONASA ≥ 15 años de 2019 por sexo y quinquenio de edad; IC 95% de Fay y Feuer; excluye 3 episodios con sexo desconocido (n = 18.399). ᶜ Regresión binomial negativa con los casos por Servicio de Salud de residencia y año (29 × 7), año y Servicio como factores y casos esperados por estandarización indirecta (tasas nacionales de 2019 por sexo y quinquenio) como offset; beneficiarios 2025 por Servicio imputados escalando la estructura 2024 a los totales nacionales 2025 por sexo y quinquenio. ᵈ Amputaciones mayores sobre todas las amputaciones de extremidad inferior (84.10–84.19) en diabéticos de los mismos hospitales. ᵉ Desarticulación de tobillo (84.13) o amputación a través del maléolo (84.14).",
  "EAEI: enfermedad arterial de extremidad inferior; FONASA: Fondo Nacional de Salud; IC 95%: intervalo de confianza del 95%; RIC: rango intercuartílico.")
guarda_tabla(ft2, "Tabla 2. Amputaciones mayores en personas con diabetes, tasas por 100.000 beneficiarios FONASA de 15 años o más y perfil de los casos, 2019–2025",
             notas2, "Tabla2.docx", horizontal = TRUE)

# ---- Tabla 3 ---------------------------------------------------------------------------
a2 <- o2$a2; b2 <- o2$b2
ep2 <- o2$episodios
cap3 <- rbindlist(lapply(c("revasc2", "estudio_sin_revasc", "ninguno2"), function(v) {
  if (v == "estudio_sin_revasc") ep2[, estudio_sin_revasc := estudio_vasc & !revasc2]
  r <- ep2[, .(n = .N, x = sum(get(v))), keyby = capacidad]
  r[, c("pct", "li", "ls") := as.list(100 * c(x / n, binom.test(x, n)$conf.int)), by = capacidad][, variable := v][]
}))
nh <- o2$capacidad_grupo
fila3 <- function(etq, n, d, key, keycol) {
  g <- function(v) { r <- d[get(keycol) == key & variable == v]; f_ci(r$pct, r$li, r$ls) }
  data.table(c1 = etq, n = n, rv = g("revasc2"), es = g("estudio_sin_revasc"), ni = g("ninguno2"))
}
oc <- o2$or_con_capacidad
fila_or <- function(etq, term) {
  if (is.na(term)) return(data.table(c1 = etq, n = "", rv = "1 (referencia)", es = "", ni = ""))
  r <- oc[termino == term]; data.table(c1 = etq, n = "", rv = f_ci(r$or, r$or_li, r$or_ls, 2), es = "", ni = "")
}
titulo <- function(txt) data.table(c1 = txt, n = "", rv = "", es = "", ni = "")
mt <- o2$mor
t3 <- rbind(
  titulo("Por año"),
  rbindlist(lapply(etiquetas_periodo, function(p) fila3(p, "", a2, p, "periodo"))),
  titulo("Por estrato de EAEI e infección (2019–2025)"),
  rbindlist(lapply(levels(b2$estrato), function(s) fila3(s, f_n(b2[estrato == s & variable == "revasc2", n]), b2, s, "estrato"))),
  titulo("Por capacidad vascular del hospitalᵃ"),
  rbindlist(lapply(c("< 10", "≥ 10"), function(k) fila3(sprintf("%s revascularizaciones (%s hospitales)", k, nh[capacidad == k, hospitales_con_amputaciones]),
                                                        f_n(cap3[capacidad == k & variable == "revasc2", n]), cap3, k, "capacidad"))),
  titulo("Modelo de revascularización, OR (IC 95%)ᵇ"),
  fila_or("Edad 45–64 años (ref.: < 45)", "edad445-64"), fila_or("Edad 65–74 años (ref.: < 45)", "edad465-74"),
  fila_or("Edad ≥ 75 años (ref.: < 45)", "edad475+"), fila_or("Mujer (ref.: hombre)", "sexo_fMUJER"),
  fila_or("Severidad 2 (ref.: 0–1)", "sev2"), fila_or("Severidad 3 (ref.: 0–1)", "sev3"),
  rbindlist(lapply(2020:2025, function(y) fila_or(sprintf("Año %d (ref.: 2019)", y), sprintf("anio_f%d", y)))),
  fila_or("Capacidad ≥ 10 (ref.: < 10)", "capacidad≥ 10"),
  data.table(c1 = "MOR entre hospitales, con capacidad (IC 95%)ᶜ", n = "", rv = f_ci(mt[modelo == "Con capacidad", mor], mt[modelo == "Con capacidad", mor_li], mt[modelo == "Con capacidad", mor_ls], 2), es = "", ni = ""),
  data.table(c1 = "MOR entre hospitales, sin capacidad (IC 95%)ᶜ", n = "", rv = f_ci(mt[modelo == "Sin capacidad", mor], mt[modelo == "Sin capacidad", mor_li], mt[modelo == "Sin capacidad", mor_ls], 2), es = "", ni = ""),
  data.table(c1 = "Varianza entre hospitales explicada, %ᶜ", n = "", rv = f_d(o2$varianza_explicada_pct), es = "", ni = ""),
  use.names = FALSE)
if (any(is.na(t3$rv))) stop("Falta algún término del modelo en la Tabla 3")
filas_tit <- which(t3$n == "" & t3$rv == "" & t3$es == "")
for (cc in names(t3)) set(t3, which(t3[[cc]] == ""), cc, " ")   # celdas vacías con texto de 9 pt (no 12 pt)
setnames(t3, c(" ", "n", "Revascularización", "Estudio vascular sin revascularización", "Ninguno de los dos"))
ft3 <- estilo(flextable(t3), c(2.55, 0.5, 1.2, 1.0, 0.9))
ft3 <- bold(ft3, part = "header")
ft3 <- bold(ft3, i = filas_tit, j = 1); ft3 <- italic(ft3, i = filas_tit, j = 1)
ft3 <- padding(ft3, i = setdiff(seq_len(nrow(t3)), filas_tit), j = 1, padding.left = 8)
notas3 <- c(
  "Celdas: % (IC 95% de Clopper-Pearson), salvo n y el modelo; categorías excluyentes; el n por año está en la Tabla 2. Revascularización: CIE-9-MC 39.50, 39.90, 00.55, 39.29, 38.18, 39.25 o 38.08 en el mismo episodio; con marcador de diálisis y sin EAEI cuenta como sin revascularización (n = 50). Estudio vascular: arteriografía (88.40–88.44, 88.47–88.49) o eco-Doppler periférico (88.77).",
  "ᵃ Revascularizaciones con EAEI en los egresos 2019–2025 del hospital sin amputación mayor. ᵇ Regresión logística mixta con intercepto aleatorio por hospital (61 hospitales; n = 18.400, sin 3 episodios con sexo desconocido), con todas las variables de la lista; IC 95% de Wald; severidad del GRD. ᶜ IC 95% por verosimilitud perfilada; varianza explicada: reducción de la varianza entre hospitales al agregar la capacidad.",
  "EAEI: enfermedad arterial de extremidad inferior; GRD: grupos relacionados por el diagnóstico; IC 95%: intervalo de confianza del 95%; MOR: mediana de las odds ratio entre hospitales; OR: odds ratio; ref.: referencia.")
guarda_tabla(ft3, "Tabla 3. Revascularización y estudio vascular en el mismo episodio de amputación mayor en personas con diabetes, 2019–2025",
             notas3, "Tabla3.docx", horizontal = FALSE)

# ---- Figuras -------------------------------------------------------------------------------
coma <- function(d = 0) function(x) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
tema <- theme_classic(base_size = 10, base_family = "Liberation Serif") +
  theme(axis.text = element_text(color = "black"), axis.line = element_line(color = "black", linewidth = 0.4),
        axis.ticks = element_line(color = "black", linewidth = 0.4), legend.position = "top",
        legend.title = element_blank(), legend.key = element_blank())
guarda_fig <- function(g, archivo, ancho, alto) ggsave(file.path(ent, archivo), g, width = ancho, height = alto, units = "cm",
                                                       dpi = 300, device = "tiff", compression = "lzw", bg = "white")
# Figura 1
ts <- copy(o1$tasa_semestre)[, x := seq_len(.N)]
g1 <- ggplot(ts, aes(x, estandarizada)) +
  geom_errorbar(aes(ymin = estandarizada_li, ymax = estandarizada_ls), width = 0.25, linewidth = 0.4, color = "black") +
  geom_line(linewidth = 0.4, color = "black") + geom_point(shape = 21, fill = "black", color = "black", size = 2) +
  scale_x_continuous(breaks = ts$x, labels = sub("-", "\n", ts$periodo)) +
  scale_y_continuous(labels = coma(0), limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Semestre de alta", y = "Tasa estandarizada por 100.000\nbeneficiarios de 15 años o más") + tema
guarda_fig(g1, "Figura1.tif", 16, 9)
# Figura 2
ps <- copy(o1$por_servicio)
ps[, nombre := tools::toTitleCase(tolower(servicio_salud))]
ps[, nombre := gsub("\\bO Higgins\\b", "O'Higgins", gsub("\\bB\\. o\\b", "B. O", nombre))]
acentos <- c("Valparaiso" = "Valparaíso", "Reloncavi" = "Reloncaví", "Biobio" = "Biobío", "Aysen" = "Aysén", "Viña Del Mar" = "Viña del Mar")
for (k in names(acentos)) ps[, nombre := sub(k, acentos[[k]], nombre, fixed = TRUE)]
ps[, nombre := factor(nombre, levels = nombre[order(estandarizada_2019)])]
l2 <- rbind(ps[, .(nombre, anio = "2019", t = estandarizada_2019, li = estandarizada_li_2019, ls = estandarizada_ls_2019)],
            ps[, .(nombre, anio = "2025", t = estandarizada_2025, li = estandarizada_li_2025, ls = estandarizada_ls_2025)])
g2 <- ggplot(l2, aes(t, nombre, fill = anio)) +
  geom_errorbarh(aes(xmin = li, xmax = ls), height = 0, linewidth = 0.35, color = "black", position = position_dodge(width = 0.6)) +
  geom_point(shape = 21, color = "black", size = 1.9, position = position_dodge(width = 0.6)) +
  scale_fill_manual(values = c("2019" = "white", "2025" = "black")) +
  scale_x_continuous(labels = coma(0), limits = c(0, NA), expand = expansion(mult = c(0, 0.03))) +
  labs(x = "Tasa estandarizada por 100.000 beneficiarios de 15 años o más", y = NULL) + tema +
  theme(axis.text.y = element_text(size = 7.5))
guarda_fig(g2, "Figura2.tif", 16, 17)
# Figura 3
ph <- copy(o2$por_hospital)[, x := seq_len(.N)]
ph[, grupo := factor(fifelse(capacidad == "≥ 10", "Capacidad ≥ 10 revascularizaciones", "Capacidad < 10 revascularizaciones"),
                     levels = c("Capacidad < 10 revascularizaciones", "Capacidad ≥ 10 revascularizaciones"))]
g3 <- ggplot(ph, aes(x, pct, fill = grupo)) +
  geom_hline(yintercept = o2$proporcion_global, linewidth = 0.4, color = "black") +
  geom_errorbar(aes(ymin = li, ymax = ls), width = 0, linewidth = 0.35, color = "black") +
  geom_point(shape = 21, color = "black", size = 1.8) +
  scale_fill_manual(values = c("Capacidad < 10 revascularizaciones" = "white", "Capacidad ≥ 10 revascularizaciones" = "black")) +
  scale_x_continuous(breaks = NULL, expand = expansion(add = 1)) +
  scale_y_continuous(labels = coma(0), limits = c(0, NA), expand = expansion(mult = c(0, 0.03))) +
  labs(x = "Hospitales, de menor a mayor proporción", y = "Revascularización en amputados, %") + tema
guarda_fig(g3, "Figura3.tif", 16, 9)

# ---- Leyendas -----------------------------------------------------------------------------
glob <- f_d(o2$proporcion_global)
ley <- c(
  "Leyendas de las figuras (Fase 5-B2)", "",
  "Figura 1. Tasa semestral de amputación mayor en personas con diabetes por 100.000 beneficiarios del Fondo Nacional de Salud (FONASA) de 15 años o más, estandarizada por edad y sexo, red pública chilena, 2019–2025. Los círculos son la tasa estandarizada por el método directo (población estándar: beneficiarios FONASA de 15 años o más de 2019 por sexo y quinquenio de edad) y las barras, su intervalo de confianza del 95% de Fay y Feuer. Semestre según la fecha de alta; S1: enero a junio; S2: julio a diciembre. Persona-años: beneficiarios del año × 0,5. Excluye 1 episodio de una persona menor de 15 años y 3 con sexo desconocido.",
  "",
  "Figura 2. Tasa de amputación mayor en personas con diabetes por 100.000 beneficiarios FONASA de 15 años o más, estandarizada por edad y sexo, por Servicio de Salud de residencia, 2019 (círculo blanco) y 2025 (círculo negro). Las barras son el intervalo de confianza del 95% de Fay y Feuer. Servicios ordenados por la tasa de 2019. Los beneficiarios 2025 por Servicio se imputaron escalando la estructura 2024 por sexo y quinquenio a los totales nacionales 2025 del tablero público de FONASA. FONASA: Fondo Nacional de Salud.",
  "",
  sprintf("Figura 3. Proporción de amputaciones mayores en personas con diabetes con revascularización en el mismo episodio, por hospital (61 hospitales), 2019–2025, ordenados de menor a mayor. Círculo negro: hospital con 10 o más revascularizaciones de extremidad inferior con diagnóstico de enfermedad arterial de extremidad inferior en sus egresos 2019–2025 sin amputación mayor; círculo blanco: menos de 10. Las barras son el intervalo de confianza del 95%% de Clopper-Pearson. La línea horizontal marca la proporción global (%s%%). Revascularización: CIE-9-MC 39.50, 39.90, 00.55, 39.29, 38.18, 39.25 o 38.08; los episodios con marcador de diálisis y sin enfermedad arterial registrada cuentan como sin revascularización.", glob))
writeLines(ley, file.path(ent, "Leyendas_figuras_B2.txt"), useBytes = TRUE)
cat("Tablas y figuras listas.\n"); print(t2[, 1:4]); print(t3[, 1:3])
