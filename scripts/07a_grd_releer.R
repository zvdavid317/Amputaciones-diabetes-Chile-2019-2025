# =============================================================================
# 07a_grd_releer.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
#           2019–2025 (Rev Chil Endocrinol Diabetes)
# Fase 5-B2 — Reanálisis tras la revisión por pares.
# Lee TODOS los egresos de un año GRD (todos los hospitales, también los nuevos)
# y guarda dos bases reducidas:
#   cap2_<año>.rds   hospital × año: egresos; revascularizaciones de extremidad
#                    inferior con diagnóstico de EAEI (todas, como en la B1) y
#                    SIN amputación mayor en el mismo egreso (84.13–84.19
#                    excluidos: punto 2c, la variable no usa el resultado).
#   vasc_<año>.rds   egresos con revascularización, arteriografía (88.40–88.49)
#                    o eco-Doppler periférico (88.77): identificador, hospital,
#                    fechas y marcas. Base de la ventana de 12 meses (punto 2d).
#
# Uso:  Rscript 07a_grd_releer.R <año> <archivo_txt_utf8> <carpeta_salida>
# Definiciones (idénticas a la Fase 1 y la B1):
#   revascularización  39.50, 39.90, 00.55, 39.29, 38.18, 39.25, 38.08
#   EAEI               I70.2, I73.9, I74.3–I74.5, E10.5–E14.5 (prefijos CIE-10)
#   diálisis           dx N18.0, N18.5, N18.6, Z99.2, Z49, T82.4, T82.5 o
#                      px 39.27, 39.42, 39.43, 39.49, 39.95
#   revascularización válida = revascularización y NO (diálisis sin EAEI)
#                      (decisión 4 de la B2: los dudosos cuentan como sin
#                      revascularización)
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages(library(data.table))
args <- commandArgs(trailingOnly = TRUE)
anio <- as.integer(args[1]); ruta <- args[2]; salida <- args[3]
dir.create(salida, showWarnings = FALSE, recursive = TRUE)

cab <- sub("^﻿", "", names(fread(ruta, sep = "|", nrows = 0, encoding = "UTF-8")))
col_dx <- paste0("DIAGNOSTICO", 1:35); col_px <- paste0("PROCEDIMIENTO", 1:30)
col_id <- intersect(c("CIP_ENCRIPTADO", "ID_BENEFICIARIO"), cab)[1]

# Filas con campos de más (GRD 2022): se recortan, como en 01a
n_cab <- length(cab)
n_malas <- as.integer(system(sprintf("awk -F'|' 'NF>%d{c++} END{print c+0}' '%s'", n_cab, ruta), intern = TRUE))
if (n_malas > 0) {
  tmp <- tempfile(fileext = ".txt")
  system(sprintf("awk -F'|' -v OFS='|' 'NF>%d{NF=%d}1' '%s' > '%s'", n_cab, n_cab, ruta, tmp))
  ruta <- tmp
}
dt <- fread(ruta, sep = "|", select = c("COD_HOSPITAL", col_id, "FECHA_INGRESO", "FECHAALTA", col_dx, col_px),
            colClasses = "character", encoding = "UTF-8", na.strings = "", showProgress = FALSE)
names(dt) <- sub("^﻿", "", names(dt))

# Fechas: el formato se reconoce por la forma de cada valor (igual que 01a)
lee_fecha <- function(x) {
  x <- substr(trimws(x), 1, 10); f <- as.IDate(rep(NA_character_, length(x)))
  i <- !is.na(x) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x); f[i] <- as.IDate(x[i], format = "%Y-%m-%d")
  i <- !is.na(x) & grepl("^[0-9]{2}-[0-9]{2}-[0-9]{4}$", x); f[i] <- as.IDate(x[i], format = "%d-%m-%Y")
  i <- !is.na(x) & grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", x); f[i] <- as.IDate(x[i], format = "%d/%m/%Y")
  f
}
limpia_dx <- function(x) gsub("[^A-Z0-9]", "", toupper(x))
norm_px <- function(x) {
  x <- gsub("[^0-9.]", "", x); x[!is.na(x) & x == ""] <- NA_character_
  s <- !is.na(x) & !grepl(".", x, fixed = TRUE) & nchar(x) >= 3
  x[s] <- paste0(substr(x[s], 1, 2), ".", substring(x[s], 3)); x
}
tiene_pref <- function(x, pref) { r <- rep(FALSE, length(x)); for (p in pref) r <- r | startsWith(x, p); r & !is.na(x) }

pref_eaei  <- c("I702", "I739", "I743", "I744", "I745", "E105", "E115", "E125", "E135", "E145")
pref_dial  <- c("N180", "N185", "N186", "Z992", "Z49", "T824", "T825")
px_dial    <- c("39.27", "39.42", "39.43", "39.49", "39.95")
cod_revasc <- c("39.50", "39.90", "00.55", "39.29", "38.18", "39.25", "38.08")
cod_mayor  <- sprintf("84.%d", 13:19)
cod_art_b2 <- sprintf("88.4%d", 0:9)                                               # punto 2d: 88.40–88.49
cod_art_f1 <- c("88.40", "88.41", "88.42", "88.43", "88.44", "88.47", "88.48", "88.49")  # Tabla 1 (estudio vascular)

dt[, `:=`(eaei = FALSE, dial_dx = FALSE, dial_px = FALSE, revasc = FALSE, amp_mayor = FALSE,
          art_b2 = FALSE, art_f1 = FALSE, art_8848 = FALSE, doppler = FALSE)]
for (v in col_dx) {
  x <- limpia_dx(dt[[v]])
  dt[tiene_pref(x, pref_eaei), eaei := TRUE]
  dt[tiene_pref(x, pref_dial), dial_dx := TRUE]
}
for (v in col_px) {
  p <- norm_px(dt[[v]])
  dt[p %chin% cod_revasc, revasc := TRUE]
  dt[p %chin% cod_mayor,  amp_mayor := TRUE]
  dt[p %chin% px_dial,    dial_px := TRUE]
  dt[p %chin% cod_art_b2, art_b2 := TRUE]
  dt[p %chin% cod_art_f1, art_f1 := TRUE]
  dt[p == "88.48",        art_8848 := TRUE]   # arteriografía de extremidad inferior
  dt[p == "88.77",        doppler := TRUE]
}
dt[, dialisis := dial_dx | dial_px]
dt[, revasc_valida := revasc & !(dialisis & !eaei)]

# ---- cap2: capacidad por hospital ----------------------------------------------
cap <- dt[, .(egresos = .N, revasc_eaei = sum(revasc & eaei),
              revasc_eaei_sin_amp = sum(revasc & eaei & !amp_mayor),
              egresos_amp_mayor = sum(amp_mayor)), by = .(cod_hospital = COD_HOSPITAL)]
cap[, anio := anio]
saveRDS(cap, file.path(salida, sprintf("cap2_%d.rds", anio)))

# ---- vasc: egresos con algún procedimiento vascular ------------------------------
v <- dt[revasc | art_b2 | doppler, .(anio, cod_hospital = COD_HOSPITAL, id = get(col_id),
          fecha_ingreso = lee_fecha(FECHA_INGRESO), fecha_alta = lee_fecha(FECHAALTA),
          revasc, revasc_valida, eaei, dialisis, art_b2, art_f1, art_8848, doppler, amp_mayor)]
saveRDS(v, file.path(salida, sprintf("vasc_%d.rds", anio)))
cat(sprintf("Año %d | egresos %d | hospitales %d | revasc+EAEI %d | sin amputación mayor %d | egresos vasculares %d | sin fecha de alta %d | filas recortadas %d\n",
            anio, nrow(dt), uniqueN(dt$COD_HOSPITAL), sum(cap$revasc_eaei), sum(cap$revasc_eaei_sin_amp),
            nrow(v), sum(is.na(v$fecha_alta)), n_malas))
