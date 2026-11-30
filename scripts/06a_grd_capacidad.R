# =============================================================================
# 06a_grd_capacidad.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
# Fase 5-B1 — Diagnóstico para la revisión por pares (solo descriptivos).
# Lee TODOS los egresos de un año GRD y cuenta, por hospital, las
# revascularizaciones de extremidad inferior (punto 6 de la revisión) y los
# subcódigos CIE-10 de las listas del punto 2a presentes en la base.
#
# Uso:  Rscript 06a_grd_capacidad.R <año> <archivo_txt_utf8> <carpeta_salida>
# Salidas:
#   cap_hosp_<año>.rds  hospital × año: egresos, egresos con revascularización
#                       (cualquier código), con revascularización y diagnóstico
#                       de enfermedad arterial de extremidad inferior (EAEI), y
#                       conteo por código entre estos últimos.
#   subcod_<año>.rds    subcódigos CIE-10 encontrados de cada lista y su n.
#   columnas_<año>.txt  nombres de columnas (para buscar complejidad o tipo de
#                       establecimiento).
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages(library(data.table))
args <- commandArgs(trailingOnly = TRUE)
anio <- as.integer(args[1]); ruta <- args[2]; salida <- args[3]

cab <- sub("^﻿", "", names(fread(ruta, sep = "|", nrows = 0, encoding = "UTF-8")))
writeLines(cab, file.path(salida, sprintf("columnas_%d.txt", anio)))
col_dx <- paste0("DIAGNOSTICO", 1:35); col_px <- paste0("PROCEDIMIENTO", 1:30)

# Filas con campos de más (GRD 2022): se recortan, como en 01a
n_cab <- length(cab)
n_malas <- as.integer(system(sprintf("awk -F'|' 'NF>%d{c++} END{print c+0}' '%s'", n_cab, ruta), intern = TRUE))
if (n_malas > 0) {
  tmp <- tempfile(fileext = ".txt")
  system(sprintf("awk -F'|' -v OFS='|' 'NF>%d{NF=%d}1' '%s' > '%s'", n_cab, n_cab, ruta, tmp))
  ruta <- tmp
}

dt <- fread(ruta, sep = "|", select = c("COD_HOSPITAL", col_dx, col_px),
            colClasses = "character", encoding = "UTF-8", na.strings = "", showProgress = FALSE)
names(dt) <- sub("^﻿", "", names(dt))

# Códigos sin punto ni espacios para comparar por prefijo
limpia_dx <- function(x) gsub("[^A-Z0-9]", "", toupper(x))
norm_px <- function(x) {
  x <- gsub("[^0-9.]", "", x); x[!is.na(x) & x == ""] <- NA_character_
  s <- !is.na(x) & !grepl(".", x, fixed = TRUE) & nchar(x) >= 3
  x[s] <- paste0(substr(x[s], 1, 2), ".", substring(x[s], 3)); x
}

# Listas del punto 2a (prefijos CIE-10 OMS, sin punto)
pref_eaei <- c("I702", "I739", "I743", "I744", "I745", "E105", "E115", "E125", "E135", "E145")
pref_inf  <- c("A40", "A41", "L02", "L03", "M86", "M726", "A480")
pref_r02  <- "R02"
pref_dial <- c("N180", "N185", "N186", "Z992", "Z49", "T824", "T825")
tiene_pref <- function(x, pref) { r <- rep(FALSE, length(x)); for (p in pref) r <- r | startsWith(x, p); r & !is.na(x) }

dt[, eaei := FALSE]
subc <- list()
for (v in col_dx) {
  x <- limpia_dx(dt[[v]])
  dt[tiene_pref(x, pref_eaei), eaei := TRUE]
  for (lst in list(list("EAEI", pref_eaei), list("Infección", pref_inf), list("R02", pref_r02),
                   list("Diálisis", pref_dial))) {
    h <- x[tiene_pref(x, lst[[2]])]
    if (length(h)) subc[[length(subc) + 1]] <- data.table(lista = lst[[1]], codigo = h)
  }
}
cod_revasc <- c("39.50", "39.90", "00.55", "39.29", "38.18", "39.25", "38.08")
for (cc in cod_revasc) set(dt, j = paste0("r_", cc), value = FALSE)
for (v in col_px) {
  p <- norm_px(dt[[v]])
  for (cc in cod_revasc) { i <- which(p == cc); if (length(i)) set(dt, i, paste0("r_", cc), TRUE) }
}
rcols <- paste0("r_", cod_revasc)
dt[, revasc := Reduce(`|`, .SD), .SDcols = rcols]

cap <- dt[, c(list(egresos = .N, egresos_revasc = sum(revasc), revasc_eaei = sum(revasc & eaei)),
              lapply(.SD, function(z) sum(z & eaei))),
          by = .(cod_hospital = COD_HOSPITAL), .SDcols = rcols]
cap[, anio := anio]
saveRDS(cap, file.path(salida, sprintf("cap_hosp_%d.rds", anio)))
sc <- rbindlist(subc)[, .N, by = .(lista, codigo)][, anio := anio]
saveRDS(sc, file.path(salida, sprintf("subcod_%d.rds", anio)))
cat(sprintf("Año %d | egresos %d | con revascularización %d | con revascularización y EAEI %d | filas recortadas %d\n",
            anio, nrow(dt), sum(dt$revasc), sum(dt$revasc & dt$eaei), n_malas))
