# =============================================================================
# 06c_fonasa_denominador.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
# Fase 5-B1, punto 1 — Beneficiarios FONASA como denominador alternativo.
# SOLO DESCRIPTIVOS (sin modelos).
#
# Uso:  Rscript 06c_fonasa_denominador.R <carpeta_fonasa> <carpeta_fase1> <carpeta_b1_salidas> <carpeta_b1_bases>
#   carpeta_fonasa:     fonasa_agr_<año>.csv y fonasa_cab_<año>.txt (de 06b)
#   carpeta_fase1:      comuna_servicio.rds y denominador_servicio_anio.rds (INE)
#   carpeta_b1_salidas: Episodios_marcados.rds (de 06_diagnostico_revision.R)
# Salida: fonasa_resultados.rds en carpeta_b1_bases (lo lee 06_diagnostico_revision.R)
#
# Definiciones:
# - Beneficiarios de 15 años o más (tramos quinquenales; tramo «S.I.» excluido).
# - Comuna → Servicio con la misma relación comuna–Servicio usada para el INE
#   (Servicio modal de cada comuna en GRD 2019–2020).
# - Tasa estandarizada por edad y sexo, método directo; población estándar =
#   beneficiarios FONASA ≥ 15 años de 2019 (15–19 … 75–79, 80+ × sexo).
#   IC 95% de Fay y Feuer (basado en la distribución de Poisson exacta).
# - Diabéticos FONASA estimados = beneficiarios × prevalencia ENS por grupo de
#   edad (15–24 1,8%; 25–44 6,3%; 45–64 18,3%; ≥ 65 30,6%).
# - Numerador: los 18.403 episodios; las tasas ≥ 15 años excluyen 1 episodio de
#   5–9 años y la estandarizada además 3 con sexo DESCONOCIDO.
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages(library(data.table))
args <- commandArgs(trailingOnly = TRUE)
dfon <- args[1]; f1 <- args[2]; sal <- args[3]; bas <- args[4]
ruta1 <- function(nombre) list.files(f1, paste0("^", gsub(".", "\\.", nombre, fixed = TRUE), "$"), recursive = TRUE, full.names = TRUE)[1]
fmt <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
fmt0 <- function(x) formatC(round(x), format = "d", big.mark = ".", decimal.mark = ",")

arch <- list.files(dfon, "^fonasa_agr_[0-9]{4}\\.csv$", full.names = TRUE)
anios_f <- sort(as.integer(sub(".*_([0-9]{4})\\.csv$", "\\1", arch)))
fo <- rbindlist(lapply(anios_f, function(y) {
  d <- fread(file.path(dfon, sprintf("fonasa_agr_%d.csv", y)), sep = "|", colClasses = list(character = 1:6))
  d[, anio := y]
  setnames(d, "servicio_salud", "servicio_fonasa")   # Servicio según FONASA; se usa la relación comuna–Servicio del INE
}))

# ---- a) Descripción de los archivos -------------------------------------------
cab <- rbindlist(lapply(anios_f, function(y) {
  cc <- strsplit(readLines(file.path(dfon, sprintf("fonasa_cab_%d.txt", y)), warn = FALSE), "[|,]")[[1]]
  data.table(anio = y, n_columnas = length(cc), columnas = paste(cc, collapse = ", "))
}))
desc <- fo[, .(meses = paste(sort(unique(mes)), collapse = ","), beneficiarios = as.numeric(sum(n)),
               sexo_indeterminado = as.numeric(sum(n[!toupper(sexo) %chin% c("HOMBRE", "MUJER", "SIN DESAGREGAR")])),
               edad_sin_dato = as.numeric(sum(n[!grepl("^[0-9]|^M", edad_tramo)])),
               comuna_desconocida = if (any(comuna == "NACIONAL (TABLERO)")) NA_real_ else as.numeric(
                 sum(n[toupper(comuna) %chin% c("DESCONOCIDA", "DESCONOCIDO", "SIN INFORMACION", "")])),
               fuente = if (any(comuna == "NACIONAL (TABLERO)")) "Tablero Tableau FONASA (nacional, transcrito)" else "Base por beneficiario (datos abiertos)",
               comunas = uniqueN(comuna)), keyby = anio]
desc <- merge(desc, cab[, .(anio, n_columnas)], by = "anio")
categorias <- rbind(fo[, .(n = sum(n)), by = .(anio, categoria = sexo)][, variable := "sexo"],
                    fo[, .(n = sum(n)), by = .(anio, categoria = edad_tramo)][, variable := "edad_tramo"])
categorias <- dcast(categorias, variable + categoria ~ anio, value.var = "n", fill = 0)

# ---- Edad: tramo quinquenal y grupos ------------------------------------------
norm <- function(x) { x <- toupper(trimws(x)); x <- chartr("ÁÉÍÓÚÜÑ", "AEIOUUN", x)
                      x <- gsub("[^A-Z ]", " ", x); gsub(" +", " ", trimws(x)) }
fo[, sexo := toupper(sexo)]                                        # 2021+: «Hombre», «Mujer»
fo[, clave := norm(comuna)]
fo[, edad_inf := suppressWarnings(as.integer(sub("^([0-9]+).*$", "\\1", edad_tramo)))]
fo[, edad_sup := suppressWarnings(as.integer(sub("^[0-9]+ a ([0-9]+).*$", "\\1", edad_tramo)))]
fo[grepl("^M", edad_tramo), edad_inf := 100L]                     # «Más de 99 años» (2019–2020)
fo <- fo[!is.na(edad_inf)]
fo[, n := as.numeric(n)]

# Reparto de tramos de 10 años (2022+ en algunos años) en sus dos quinquenios.
# Decisión del autor (27-11-2026): la proporción de cada mitad del decenio se toma
# de los años con tramos quinquenales más cercanos, antes y después (promedio si hay
# ambos), por comuna × sexo × decenio; si falta, la proporción nacional sexo × decenio.
fo[, decenal := !is.na(edad_sup) & edad_sup - edad_inf == 9]
anios_dec <- sort(unique(fo[decenal == TRUE, anio]))
anios_quin <- setdiff(anios_f, anios_dec)
ref <- fo[anio %in% anios_quin & !is.na(edad_sup) & edad_sup - edad_inf == 4 & edad_inf >= 10 & edad_inf < 80]
ref[, dec := edad_inf - edad_inf %% 10]
ref[, mitad := fifelse(edad_inf %% 10 == 0, "inf", "sup")]
ref_c <- dcast(ref[, .(n = sum(n)), by = .(anio, clave, sexo, dec, mitad)], anio + clave + sexo + dec ~ mitad, value.var = "n", fill = 0)
ref_c[, p_inf := inf / (inf + sup)]
ref_n <- dcast(ref[, .(n = sum(n)), by = .(anio, sexo, dec, mitad)], anio + sexo + dec ~ mitad, value.var = "n", fill = 0)
ref_n[, p_inf_nac := inf / (inf + sup)]
reparto <- list()
for (y in anios_dec) {
  r <- c(max(anios_quin[anios_quin < y], -Inf), min(anios_quin[anios_quin > y], Inf)); r <- r[is.finite(r)]
  if (!length(r)) stop("No hay años quinquenales para repartir ", y)
  pc <- ref_c[anio %in% r, .(p_inf = mean(p_inf, na.rm = TRUE)), by = .(clave, sexo, dec)]
  pn <- ref_n[anio %in% r, .(p_inf_nac = mean(p_inf_nac)), by = .(sexo, dec)]
  d <- fo[anio == y & decenal == TRUE & edad_inf >= 10]
  d <- merge(d, pc, by.x = c("clave", "sexo", "edad_inf"), by.y = c("clave", "sexo", "dec"), all.x = TRUE)
  d <- merge(d, pn, by.x = c("sexo", "edad_inf"), by.y = c("sexo", "dec"), all.x = TRUE)
  d[, fuente := fifelse(!is.na(p_inf), "comuna", NA_character_)]
  d[is.na(p_inf) & !is.na(p_inf_nac), `:=`(p_inf = p_inf_nac, fuente = "nacional")]
  d[is.na(p_inf), `:=`(p_inf = 0.5, fuente = "mitades iguales")]   # sin referencia (p. ej. sexo indeterminado)
  reparto[[length(reparto) + 1]] <- data.table(anio = y, referencia = paste(r, collapse = " y "),
    beneficiarios_repartidos = sum(d$n), proporcion_de_la_comuna = sum(d[fuente == "comuna", n]),
    proporcion_nacional = sum(d[fuente == "nacional", n]), mitades_iguales = sum(d[fuente == "mitades iguales", n]))
  d[, fuente := NULL]
  baja <- copy(d)[, `:=`(n = n * p_inf, edad_sup = edad_inf + 4L)]
  alta <- copy(d)[, `:=`(n = n * (1 - p_inf), edad_inf = edad_inf + 5L, edad_sup = edad_inf + 9L)]
  nuevas <- rbind(baja, alta)[, `:=`(p_inf = NULL, p_inf_nac = NULL)]
  fo <- rbind(fo[!(anio == y & decenal == TRUE & edad_inf >= 10)], nuevas, use.names = TRUE)
}
reparto <- if (length(reparto)) rbindlist(reparto) else data.table(nota = "Sin años con tramos de 10 años")
# Quinquenios armonizados: 2021+ cierra en «80 a más años», así que el último tramo es 80+ en todos los años
fo[, quinquenio := fifelse(edad_inf >= 80, "80+", sprintf("%02d-%02d", edad_inf, edad_inf + 4))]
fo[, grupo_est := fifelse(edad_inf >= 80, "80+", sprintf("%d-%d", edad_inf, edad_inf + 4))]   # para estandarizar
fo[, grupo_ens := fcase(edad_inf >= 65, "65+", edad_inf >= 45, "45-64", edad_inf >= 25, "25-44",
                        edad_inf >= 15, "15-24", default = NA_character_)]
fo15 <- fo[edad_inf >= 15]
prev <- c("15-24" = 0.018, "25-44" = 0.063, "45-64" = 0.183, "65+" = 0.306)

# ---- b) Comuna → Servicio -------------------------------------------------------
cs <- readRDS(ruta1("comuna_servicio.rds"))
cs[, cod := sprintf("%05d", as.integer(cod_comuna))]
cs[, clave := norm(comuna_ine)]
# Grafías alternativas (las mismas del 01b) y otras de FONASA
equiv <- c("AISEN" = "AYSEN", "COIHAIQUE" = "COYHAIQUE", "CON CON" = "CONCON", "LLAY LLAY" = "LLAILLAY",
           "TREGUACO" = "TREHUACO", "PAIHUANO" = "PAIGUANO", "MARCHIGUE" = "MARCHIHUE",
           "CABO DE HORNOS NAVARINO" = "CABO DE HORNOS", "CABO DE HORNOS EX NAVARINO" = "CABO DE HORNOS",
           "TREHUACO" = "TREGUACO", "OHIGGINS" = "O HIGGINS", "TIL TIL" = "TILTIL", "O HIGGINS" = "OHIGGINS")
fo15[, cod := fifelse(grepl("^[0-9]+$", cod_comuna) & cod_comuna != "0", sprintf("%05d", suppressWarnings(as.integer(cod_comuna))), NA_character_)]
fo15[is.na(cod), cod := cs$cod[match(clave, cs$clave)]]                       # 1.º nombre tal cual
fo15[is.na(cod) & clave %chin% names(equiv), cod := cs$cod[match(equiv[clave], cs$clave)]]   # 2.º grafía alternativa
fo15 <- merge(fo15, cs[, .(cod, servicio_salud)], by = "cod", all.x = TRUE)
# Años solo nacionales (2025, tablero público): no se asignan a Servicio
anios_nac <- unique(fo15[comuna == "NACIONAL (TABLERO)", anio])
sin_asignar <- fo15[is.na(servicio_salud) & !anio %in% anios_nac,
                    .(beneficiarios_15mas = sum(n)), by = .(anio, cod_comuna, comuna)][order(anio, -beneficiarios_15mas)]

# ---- c) Denominador Servicio × año × sexo × quinquenio --------------------------
den <- fo15[!is.na(servicio_salud), .(beneficiarios = sum(n)),
            by = .(servicio_salud, anio, sexo, quinquenio, grupo_ens)]
den[, diabeticos_estimados := beneficiarios * prev[grupo_ens]]
setorder(den, servicio_salud, anio, sexo, quinquenio)

# ---- d) Totales nacionales, crecimiento y cobertura FONASA/INE -----------------
nac <- fo15[, .(beneficiarios_15mas = sum(n)), by = anio]
nac_g <- dcast(fo15[, .(n = sum(n)), by = .(anio, grupo_ens)], anio ~ grupo_ens, value.var = "n")
nac <- merge(nac, nac_g, by = "anio")
creci <- NULL
if (all(c(2019, 2025) %in% nac$anio)) {
  v <- setdiff(names(nac), "anio")
  creci <- data.table(medida = v, crecimiento_2019_2025_pct = sapply(v, function(k)
    100 * (nac[anio == 2025][[k]] / nac[anio == 2019][[k]] - 1)))
}
ine <- readRDS(ruta1("denominador_servicio_anio.rds"))
cob <- merge(den[, .(fonasa_15mas = sum(beneficiarios)), by = .(servicio_salud, anio)],
             ine[, .(servicio_salud, anio, ine_15mas = pob_15mas)], by = c("servicio_salud", "anio"))
cob[, cobertura_pct := 100 * fonasa_15mas / ine_15mas]
cob_w <- dcast(cob, servicio_salud ~ anio, value.var = "cobertura_pct")
cob_nac <- merge(nac[, .(anio, fonasa_15mas = beneficiarios_15mas)], ine[, .(ine_15mas = sum(pob_15mas)), by = anio], by = "anio")
cob_nac[, cobertura_pct := 100 * fonasa_15mas / ine_15mas]

# ---- e) Tasas nacionales ---------------------------------------------------------
ep <- readRDS(file.path(sal, "Episodios_marcados.rds"))
li <- as.integer(sub("^([0-9]+).*$", "\\1", ep$tramo5))
ep[, `:=`(edad_inf = li, grupo_est = fifelse(li >= 80, "80+", sprintf("%d-%d", li, li + 4)))]
c15 <- ep[edad_inf >= 15]
pois <- function(x, pt) { ci <- poisson.test(x)$conf.int; c(1e5 * x / pt, 1e5 * ci[1] / pt, 1e5 * ci[2] / pt) }
# Estándar: beneficiarios ≥ 15 años 2019 por grupo de edad × sexo (si 2019 está presente)
std <- fo15[anio == min(anio) & sexo %chin% c("HOMBRE", "MUJER"), .(pob_std = sum(n)), by = .(grupo_est, sexo)]
std[, w := pob_std / sum(pob_std)]
# Fay & Feuer (1997): IC gamma para tasa estandarizada directa
dsr <- function(casos, pob, w) {
  y <- sum(w * casos / pob); v <- sum(w^2 * casos / pob^2); wm <- max(w / pob)
  li <- if (y > 0) qgamma(0.025, shape = y^2 / v, scale = v / y) else 0
  ls <- qgamma(0.975, shape = (y + wm)^2 / (v + wm^2), scale = (v + wm^2) / (y + wm))
  1e5 * c(y, li, ls)
}
tasas <- rbindlist(lapply(anios_f, function(y) {
  casos <- nrow(c15[anio == y]); b15 <- fo15[anio == y, sum(n)]
  dm <- fo15[anio == y, sum(n * prev[grupo_ens])]
  cr <- pois(casos, b15); td <- pois(casos, dm)
  cel <- merge(fo15[anio == y & sexo %chin% c("HOMBRE", "MUJER"), .(pob = sum(n)), by = .(grupo_est, sexo)],
               c15[anio == y & sexo %chin% c("HOMBRE", "MUJER"), .(casos = .N), by = .(grupo_est, sexo)],
               by = c("grupo_est", "sexo"), all.x = TRUE)
  cel[is.na(casos), casos := 0L]
  cel <- merge(cel, std[, .(grupo_est, sexo, w)], by = c("grupo_est", "sexo"))
  es <- dsr(cel$casos, cel$pob, cel$w)
  data.table(anio = y, casos_15mas = casos, beneficiarios_15mas = b15, diabeticos_fonasa_est = dm,
             cruda = cr[1], cruda_li = cr[2], cruda_ls = cr[3],
             estandarizada = es[1], estandarizada_li = es[2], estandarizada_ls = es[3],
             por_diabeticos = td[1], por_diabeticos_li = td[2], por_diabeticos_ls = td[3])
}))
razones <- NULL; resumen <- data.table(cifra = character(), valor = character())
add <- function(c, v) resumen <<- rbind(resumen, data.table(cifra = c, valor = v))
add("Años FONASA disponibles", paste(anios_f, collapse = ", "))
add("Beneficiarios ≥ 15 años por año", paste(sprintf("%d: %s", nac$anio, fmt0(nac$beneficiarios_15mas)), collapse = "; "))
add("Comunas sin asignar a Servicio: beneficiarios ≥ 15 años por año",
    paste(sin_asignar[, .(b = sum(beneficiarios_15mas)), by = anio][, sprintf("%d: %s", anio, fmt0(b))], collapse = "; "))
if (length(anios_nac)) add("Fuente FONASA 2025", "Tablero público Tableau de FONASA (dic-2025), nacional × sexo × tramo, transcrito; sin desagregación por comuna")
add("Cobertura FONASA/INE ≥ 15 años, nacional (%)", paste(sprintf("%d: %s", cob_nac$anio, fmt(cob_nac$cobertura_pct)), collapse = "; "))
if (all(c(2019, 2025) %in% anios_f)) {
  r <- tasas[anio == 2025] ; b <- tasas[anio == 2019]
  # Tasa actual del manuscrito, recalculada: todos los episodios del año / diabéticos estimados INE + ENS (Fase 1)
  ine_tasa <- merge(ep[, .(casos = .N), by = anio], ine[, .(diab = sum(diab_est)), by = anio], by = "anio")
  ine_tasa[, tasa := 1e5 * casos / diab]
  razones <- data.table(medida = c("Tasa cruda por 100.000 beneficiarios ≥ 15 años",
                                   "Tasa estandarizada por edad y sexo (estándar FONASA 2019)",
                                   "Tasa por 100.000 diabéticos FONASA estimados",
                                   "Actual: por 100.000 diabéticos estimados con INE (manuscrito)"),
                        tasa_2019 = c(b$cruda, b$estandarizada, b$por_diabeticos, ine_tasa[anio == 2019, tasa]),
                        tasa_2025 = c(r$cruda, r$estandarizada, r$por_diabeticos, ine_tasa[anio == 2025, tasa]))
  razones[, razon_2025_2019 := tasa_2025 / tasa_2019]
  for (k in seq_len(nrow(razones))) add(sprintf("%s: 2019 → 2025 (razón)", razones$medida[k]),
    sprintf("%s → %s (%s)", fmt(razones$tasa_2019[k]), fmt(razones$tasa_2025[k]), fmt(razones$razon_2025_2019[k], 2)))
  if (!is.null(creci)) add("Crecimiento beneficiarios 2019→2025: ≥ 15; 15–24; 25–44; 45–64; ≥ 65 (%)",
    paste(fmt(creci$crecimiento_2019_2025_pct[match(c("beneficiarios_15mas", "15-24", "25-44", "45-64", "65+"), creci$medida)]), collapse = "; "))
} else add("Razones 2025/2019", "Pendientes: faltan años FONASA")

hojas <- list(
  list(titulo = "a) Archivos FONASA: corte, totales, datos faltantes y columnas", datos = desc),
  list(titulo = "a2) Columnas por año", datos = cab),
  list(titulo = "a3) Categorías de sexo y tramo de edad por año (todas las edades, como vienen en el archivo)", datos = categorias),
  list(titulo = "a4) Reparto de tramos de 10 años en quinquenios (decisión del autor, 27-11-2026)",
       nota = "Proporción de cada mitad del decenio según los años quinquenales más cercanos (promedio si hay antes y después), por comuna × sexo × decenio; si falta, proporción nacional sexo × decenio. 0–9 y 80 o más no se reparten.",
       datos = reparto),
  list(titulo = "b) Comunas sin asignar a Servicio (≥ 15 años)", datos = if (nrow(sin_asignar)) sin_asignar else data.table(nota = "Ninguna")),
  list(titulo = "d) Totales nacionales ≥ 15 años por año y grupo de edad ENS", datos = nac),
  list(titulo = "d2) Crecimiento 2019→2025 (%)", datos = if (is.null(creci)) data.table(nota = "Pendiente: faltan años") else creci),
  list(titulo = "d3) Cobertura FONASA/INE ≥ 15 años, nacional", datos = cob_nac),
  list(titulo = "d4) Cobertura FONASA/INE ≥ 15 años por Servicio y año (%)",
       nota = "2025 sin columna: el tablero público solo entrega el total nacional por sexo y edad.", datos = cob_w),
  list(titulo = "e) Tasas nacionales por año con IC 95% (cruda y por diabéticos: Poisson exacto; estandarizada: Fay-Feuer)",
       nota = "Numerador: episodios de ≥ 15 años (18.402 de 18.403; 1 de 5–9 años). Estandarizada: sin 3 episodios con sexo DESCONOCIDO. FONASA: corte de diciembre de cada año; 2025 desde el tablero público de FONASA (nacional por sexo y edad, transcrito el 27-11-2026).",
       datos = tasas),
  list(titulo = "e2) Razón cruda 2025/2019 de cada tasa, frente a la actual (INE)", datos = if (is.null(razones)) data.table(nota = "Pendiente: faltan años") else razones))
# Totales nacionales ≥ 15 años por sexo × quinquenio (todos los beneficiarios, también los sin Servicio); los usa la B2
nac_sq <- fo15[, .(beneficiarios = sum(n)), by = .(anio, sexo, grupo_est)]
saveRDS(list(denominador = den, resumen = resumen, hojas = hojas, nacional_sexo_quinquenio = nac_sq), file.path(bas, "fonasa_resultados.rds"))
print(desc); print(tasas); print(resumen)
