# =============================================================================
# 07f_tabla1.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
#           2019–2025 (Rev Chil Endocrinol Diabetes)
# Fase 5-B2 — Tabla 1 actualizada (definiciones y códigos).
# Parte de la Tabla 1 anterior (Fase 3/Fase 5) y aplica las decisiones del autor
# del 30-11-2026: denominador FONASA y estandarización; EAEI; infección; marcador
# de diálisis; capacidad vascular del hospital; ventana de 12 meses. Se quitan el
# bloque del objetivo 3 (REM P4, intensidad) y la carga COVID-19 (covariable del
# objetivo 3, eliminado) y el denominador INE × ENS.
#
# Uso:  Rscript 07f_tabla1.R <carpeta_entrega>
# Salida: Tabla1.docx (vertical, una página)
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(flextable); library(officer) })
ent <- commandArgs(trailingOnly = TRUE)[1]
fuente <- "Times New Roman"; borde <- fp_border(color = "black", width = 0.75)

t1 <- data.table(
  Variable = c("Población y resultado", "Diabetes", "Amputación mayor", "Amputación menor",
               "Atención vascular", "Revascularización", "Marcador de diálisis", "Estudio vascular",
               "Revascularización en los 12 meses previos", "Capacidad vascular del hospital",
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
          "Arteriografía con contraste (CIE-9-MC 88.40–88.44, 88.47–88.49) o ecografía Doppler vascular periférica (88.77) en el mismo episodio",
          "Ingresos desde el 1-1-2022: egreso del mismo paciente (identificador 2021–2025) en cualquier hospital GRD, con alta en los 365 días previos, con revascularización o arteriografía (88.40–88.49)",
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
tit <- which(t1$Fuente == "" & t1[["Definición y códigos"]] == "")
for (cc in names(t1)) set(t1, which(t1[[cc]] == ""), cc, " ")   # celdas vacías con texto de 9 pt
ft <- flextable(t1)
ft <- font(ft, fontname = fuente, part = "all"); ft <- fontsize(ft, size = 9, part = "all")
ft <- border_remove(ft)
ft <- hline_top(ft, border = borde, part = "header"); ft <- hline_bottom(ft, border = borde, part = "header")
ft <- hline_bottom(ft, border = borde, part = "body")
ft <- bold(ft, part = "header"); ft <- bold(ft, i = tit, j = 1)
ft <- align(ft, align = "left", part = "all"); ft <- valign(ft, valign = "top", part = "body")
ft <- padding(ft, padding.top = 0.5, padding.bottom = 0.5, padding.left = 2, padding.right = 2, part = "all")
ft <- padding(ft, i = setdiff(seq_len(nrow(t1)), tit), j = 1, padding.left = 8)
ft <- line_spacing(ft, space = 1, part = "all"); ft <- width(ft, width = c(1.6, 0.6, 3.9))
ft <- height_all(ft, height = 0.05, part = "all"); ft <- hrule(ft, rule = "atleast", part = "all")
par_txt <- function(txt, size, bold = FALSE) fpar(ftext(txt, fp_text(font.family = fuente, font.size = size, bold = bold)),
                                                 fp_p = fp_par(line_spacing = 1, padding.bottom = 2))
doc <- read_docx()
doc <- body_add_fpar(doc, par_txt("Tabla 1. Definiciones operacionales y códigos usados", 10, TRUE))
doc <- body_add_flextable(doc, ft, align = "left")
doc <- body_add_fpar(doc, par_txt("Unidad de conteo: episodio de egreso de los 65 hospitales públicos presentes en 2019–2025. Revascularización y estudio vascular en el mismo episodio salvo en la ventana de 12 meses.", 8))
doc <- body_add_fpar(doc, par_txt("CIE-10 y CIE-9-MC: Clasificación Internacional de Enfermedades, 10.ª revisión y 9.ª revisión, Modificación Clínica; EAEI: enfermedad arterial de extremidad inferior; FONASA: Fondo Nacional de Salud; GRD: grupos relacionados por el diagnóstico (FONASA); IR-GRD: GRD internacionales refinados.", 8))
doc <- body_set_default_section(doc, prop_section(page_size = page_size(width = 8.5, height = 11, orient = "portrait"), type = "continuous",
         page_margins = page_mar(top = 3 / 2.54, bottom = 3 / 2.54, left = 3 / 2.54, right = 3 / 2.54, header = 0.4, footer = 0.4, gutter = 0)))
print(doc, target = file.path(ent, "Tabla1.docx"))
cat("Tabla 1 lista\n")
