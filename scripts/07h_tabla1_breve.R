# =============================================================================
# 07h_tabla1_breve.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
#           2019–2025 (Rev Chil Endocrinol Diabetes)
# Fase 5-D — Tabla 1 final, abreviada (30-11-2026, decisión del autor).
# Misma definición y formato que la Tabla 1 de 07g2_correccion_estudio_vascular.R,
# sin las filas que se entienden solas o ya están en Métodos: amputación menor,
# Servicio de Salud, semestre, sexo, ingreso por urgencia, mortalidad
# intrahospitalaria, alta a hospitalización domiciliaria y ajuste por edad y sexo.
# No usa datos: reemplaza la Tabla1.docx que escribe 07g2.
#
# Uso:  Rscript 07h_tabla1_breve.R <carpeta_salida>
# Salida: Tabla1.docx (vertical, una página)
# =============================================================================
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(flextable); library(officer) })
sal <- commandArgs(trailingOnly = TRUE)[1]
dir.create(sal, showWarnings = FALSE, recursive = TRUE)
fuente <- "Times New Roman"; borde <- fp_border(color = "black", width = 0.75)
par_txt <- function(txt, size = 9, bold = FALSE)
  fpar(ftext(txt, fp_text(font.family = fuente, font.size = size, bold = bold)), fp_p = fp_par(line_spacing = 1, padding.bottom = 2))

t1 <- data.table(
  Variable = c("Población y resultado", "Diabetes", "Amputación mayor",
               "Atención vascular", "Revascularización", "Marcador de diálisis", "Estudio vascular",
               "Ventana de 12 meses previos", "Capacidad vascular del hospital",
               "Condiciones registradas", "EAEI", "Infección",
               "Variables del episodio", "Edad", "Severidad",
               "Denominador", "Beneficiarios FONASA"),
  Fuente = c("", "GRD", "GRD", "", "GRD", "GRD", "GRD", "GRD", "GRD", "", "GRD", "GRD", "", "GRD", "GRD", "", "FONASA"),
  Def = c("",
          "CIE-10 E10–E14 en cualquiera de los 35 diagnósticos del egreso",
          "CIE-9-MC 84.13–84.19 (de la desarticulación de tobillo a la abdominopélvica) en cualquiera de los 30 procedimientos; se informa el nivel 84.13–84.14",
          "",
          "CIE-9-MC 39.50 (angioplastia no coronaria), 39.90 y 00.55 (stent periférico), 39.25 y 39.29 (bypass), 38.18 (endarterectomía) o 38.08 (incisión de arterias de extremidad inferior, sobre todo embolectomía o trombectomía); con marcador de diálisis y sin EAEI cuenta como sin revascularización",
          "CIE-10 N18.0, N18.5, N18.6, Z99.2, Z49 o T82.4–T82.5, o CIE-9-MC 39.27, 39.42, 39.43, 39.49 o 39.95",
          "Arteriografía con contraste no especificada (CIE-9-MC 88.40), aortografía (88.42) o de extremidad inferior (88.48), o ecografía Doppler vascular periférica (88.77)",
          "Ingresos desde el 1-1-2022: egresos del mismo paciente (identificador 2021–2025) en cualquier hospital GRD con alta en los 365 días antes del ingreso, con revascularización o estudio vascular",
          "Revascularizaciones con EAEI en los egresos 2019–2025 del hospital sin amputación mayor: < 10 o ≥ 10",
          "",
          "CIE-10 I70.2, I73.9, I74.3–I74.5 o E10.5–E14.5 en cualquiera de los diagnósticos",
          "CIE-10 A40–A41, A48.0, L02–L03, M72.6 o M86 en cualquiera de los diagnósticos",
          "",
          "< 45, 45–64, 65–74 y ≥ 75 años (en 2025, desde tramos de 5 años)",
          "Nivel de severidad IR-GRD: menor (0–1), moderada (2), mayor (3)",
          "",
          "Beneficiarios ≥ 15 años a diciembre por Servicio de residencia, sexo y quinquenio de edad (15–19 a ≥ 80); en 2025, estructura 2024 por Servicio escalada a los totales nacionales por sexo y quinquenio (imputación)"))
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

doc <- read_docx()
doc <- body_add_fpar(doc, par_txt("Tabla 1. Definiciones operacionales y códigos usados", size = 10, bold = TRUE))
doc <- body_add_flextable(doc, ft1, align = "left")
for (nt in c("Unidad de conteo: episodio de egreso de los 65 hospitales públicos presentes en 2019–2025. Revascularización y estudio vascular en el mismo episodio salvo en la ventana de 12 meses.",
             "CIE-10 y CIE-9-MC: Clasificación Internacional de Enfermedades, 10.ª revisión y 9.ª revisión, Modificación Clínica; EAEI: enfermedad arterial de extremidad inferior; FONASA: Fondo Nacional de Salud; GRD: grupos relacionados por el diagnóstico (FONASA); IR-GRD: GRD internacionales refinados."))
  doc <- body_add_fpar(doc, par_txt(nt, size = 8))
doc <- body_set_default_section(doc, prop_section(page_size = page_size(width = 8.5, height = 11, orient = "portrait"), type = "continuous",
         page_margins = page_mar(top = 3 / 2.54, bottom = 3 / 2.54, left = 3 / 2.54, right = 3 / 2.54, header = 0.4, footer = 0.4, gutter = 0)))
print(doc, target = file.path(sal, "Tabla1.docx"))
cat("Tabla 1 abreviada:", nrow(t1) - length(tit1), "variables en", length(tit1), "grupos\n")
