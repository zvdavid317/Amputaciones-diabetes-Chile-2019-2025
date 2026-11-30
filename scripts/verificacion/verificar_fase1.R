# =============================================================================
# verificar_fase1.R — Compara las bases reconstruidas con 01_construir_bases.R
# con las de la Fase 1 original (24-11-2026).
# Uso: Rscript verificar_fase1.R <trabajo_reconstruido> <trabajo_original> <informe.md>
# Puntos 1–4 del pedido: universo, mismo conjunto de episodios, columnas y tipos,
# y diagrama de flujo; más la comparación de grd_agr, rem_bs, comuna_servicio y
# denominador_servicio_anio.
# =============================================================================
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE); rec <- a[1]; ori <- a[2]; inf <- a[3]
f_n <- function(x) formatC(x, format = "d", big.mark = ".")
out <- c("# Verificación de la Fase 1 reconstruida", "", sprintf("Fecha: %s", format(Sys.time(), "%d-%m-%Y %H:%M")), "")
ok_all <- TRUE
marca <- function(ok) { if (!ok) ok_all <<- FALSE; if (ok) "coincide" else "**NO coincide**" }

er <- readRDS(file.path(rec, "salidas", "episodios_amputacion_2019_2025.rds"))
eo <- readRDS(file.path(ori, "salidas", "episodios_amputacion_2019_2025.rds"))

# 1. Universo
esperado <- c(2130, 2106, 2249, 2690, 2804, 3128, 3296)
por_anio <- er[incluido == TRUE, .N, keyby = anio]
ok1 <- sum(er$incluido) == 18403 && identical(as.numeric(por_anio$N), esperado)
out <- c(out, "## 1. Universo", "",
         sprintf("Total incluido: %s (esperado 18.403) — %s", f_n(sum(er$incluido)), marca(ok1)), "",
         "| Año | Reconstruido | Esperado |", "| --- | --- | --- |",
         sprintf("| %d | %s | %s |", por_anio$anio, f_n(por_anio$N), f_n(esperado)), "")

# 2. Mismo conjunto de episodios (unión por hospital, identificador, fechas y procedimientos)
clave <- c("anio", "cod_hospital", "id_paciente", "fecha_ingreso", "fecha_alta", "px_todos")
cuenta <- function(x) x[, .(n = .N), by = clave]
cmp <- function(r, o, etq) {
  m <- merge(cuenta(r), cuenta(o), by = clave, all = TRUE, suffixes = c("_rec", "_ori"))
  m[is.na(n_rec), n_rec := 0L]; m[is.na(n_ori), n_ori := 0L]
  coinc <- m[, sum(pmin(n_rec, n_ori))]; solo_r <- m[, sum(pmax(n_rec - n_ori, 0))]; solo_o <- m[, sum(pmax(n_ori - n_rec, 0))]
  c(sprintf("- %s: %s episodios reconstruidos, %s originales; coinciden %s; solo en la reconstrucción %s; solo en el original %s.",
            etq, f_n(nrow(r)), f_n(nrow(o)), f_n(coinc), f_n(solo_r), f_n(solo_o)))
}
ok2 <- isTRUE(all.equal(er[order(anio, cod_hospital, id_paciente, fecha_ingreso, fecha_alta, px_todos)],
                        eo[order(anio, cod_hospital, id_paciente, fecha_ingreso, fecha_alta, px_todos)], check.attributes = FALSE))
dif_filas <- if (!ok2) all.equal(er, eo) else character(0)
out <- c(out, "## 2. Conjunto de episodios", "",
         "Clave de unión: año, hospital, identificador, fecha de ingreso, fecha de alta y lista de procedimientos.", "",
         cmp(er[incluido == TRUE], eo[incluido == TRUE], "Universo analizado (incluido)"),
         cmp(er, eo, "Base completa (toda amputación 84.10–84.19, todas las causas y hospitales)"), "",
         sprintf("Comparación celda a celda de la base completa (mismas filas en el mismo orden, todos los valores): %s.", marca(ok2)),
         if (length(dif_filas)) paste("Diferencias:", paste(head(dif_filas, 10), collapse = "; ")) else NULL, "")

# 3. Columnas y tipos
tr <- sapply(er, function(x) paste(class(x), collapse = "/")); to <- sapply(eo, function(x) paste(class(x), collapse = "/"))
ok3 <- identical(names(er), names(eo)) && identical(tr, to)
out <- c(out, "## 3. Columnas y tipos", "",
         sprintf("%d columnas, mismos nombres, mismo orden y mismas clases: %s.", ncol(er), marca(ok3)), "")
if (!ok3) out <- c(out, sprintf("- Solo en la reconstrucción: %s", paste(setdiff(names(er), names(eo)), collapse = ", ")),
                   sprintf("- Solo en el original: %s", paste(setdiff(names(eo), names(er)), collapse = ", ")))

# 4. Flujo
fr <- fread(file.path(rec, "salidas", "flujo_seleccion.csv")); fo <- fread(file.path(ori, "salidas", "flujo_seleccion.csv"))
tot <- fr[, .(egresos = sum(egresos_totales), hosp_excl = sum(egresos_hosp_nuevos), en_65 = sum(egresos_65_hosp),
              dm = sum(egresos_diabetes_65), amp = sum(amp_mayor_dm_65), excl = sum(excl_servicio_no_valido),
              incl = sum(incluidas), nos = sum(info_solo_84_10_dm_65))]
esp4 <- c(6944613, 112070, 6832543, 1128413, 18406, 3, 18403, 103)
ok4 <- identical(as.numeric(unlist(tot)), esp4) && isTRUE(all.equal(fr, fo, check.attributes = FALSE))
out <- c(out, "## 4. Diagrama de flujo", "",
         "| Paso | Reconstruido | Esperado |", "| --- | --- | --- |",
         sprintf("| %s | %s | %s |", c("Egresos GRD 2019–2025", "En hospitales excluidos (no presentes los 7 años)", "En los 65 hospitales",
                                       "Con diabetes (E10–E14)", "Con amputación mayor (84.13–84.19)", "Excluidos por Servicio de residencia no válido",
                                       "Incluidos", "Diabéticos con solo 84.10 (informativo)"),
                 f_n(as.numeric(unlist(tot))), f_n(esp4)), "",
         sprintf("flujo_seleccion.csv, año a año y columna a columna, frente al original: %s.", marca(ok4)), "")

# Otras bases que leen 06 y 07
comp <- function(f) {
  r <- readRDS(file.path(rec, "bases", f)); o <- readRDS(file.path(ori, "bases", f))
  k <- names(o); ok <- identical(sort(names(r)), sort(k)) && isTRUE(all.equal(setorderv(copy(r)[, ..k], k), setorderv(copy(o), k), check.attributes = FALSE))
  sprintf("| %s | %s | %s | %s |", f, f_n(nrow(r)), f_n(nrow(o)), marca(ok))
}
archs <- c(sprintf("grd_agr_%d.rds", 2019:2025), sprintf("rem_bs_%d.rds", 2019:2025), "comuna_servicio.rds", "denominador_servicio_anio.rds")
out <- c(out, "## Otras bases que leen los scripts 06 y 07", "", "| Archivo | Filas reconstruido | Filas original | Contenido |", "| --- | --- | --- | --- |",
         vapply(archs, comp, ""), "")
out <- c(out, sprintf("**Resultado de los puntos 1–4: %s.**", if (ok_all) "todo coincide" else "hay diferencias (ver arriba)"))
writeLines(out, inf, useBytes = TRUE)
cat(out, sep = "\n")
