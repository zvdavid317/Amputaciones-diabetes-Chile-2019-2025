# =============================================================================
# 07b_objetivo1.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
#           2019–2025 (Rev Chil Endocrinol Diabetes)
# Fase 5-B2 — Objetivo 1 con denominador FONASA (decisiones del autor, 30-11-2026).
#
# Uso:  Rscript 07b_objetivo1.R <carpeta_fase1> <carpeta_b1> <carpeta_salida>
#   carpeta_fase1: episodios_amputacion_2019_2025.rds (se busca en subcarpetas)
#   carpeta_b1:    denominador_fonasa_servicio_anio_sexo_edad.csv (2019–2024) y
#                  fonasa_resultados.rds (totales nacionales por sexo × quinquenio,
#                  2019–2025; 2025 desde el tablero público de FONASA)
# Salida: obj1.rds (todas las tablas del objetivo 1)
#
# Definiciones:
# - Numerador: amputaciones mayores en diabéticos de 15 años o más (18.402). Para
#   las tasas estandarizadas y el modelo se excluyen además los 3 episodios con
#   sexo DESCONOCIDO (18.399).
# - Denominador: beneficiarios FONASA ≥ 15 años, corte de diciembre de cada año.
#   Tasas nacionales: todos los beneficiarios ≥ 15 (también los sin Servicio).
# - FONASA 2025 por Servicio (decisión 2, imputación declarada): estructura 2024
#   Servicio × sexo × quinquenio × (total nacional 2025 / total nacional 2024) del
#   mismo sexo × quinquenio. Los beneficiarios de sexo indeterminado o sin
#   información (no entran en tasas estandarizadas ni modelo) se escalan con la
#   razón del total nacional ≥ 15.
# - Estandarización directa: estándar = beneficiarios FONASA ≥ 15 de 2019 por sexo
#   × quinquenio (15–19 … 75–79, 80+). IC 95% de Fay y Feuer (1997).
# - Tasa cruda: IC 95% Poisson exacto (poisson.test).
# - Semestre según fecha de alta; persona-años = beneficiarios del año × 0,5.
# - Modelo: binomial negativa (MASS::glm.nb), casos por Servicio × año (29 × 7),
#   año y Servicio como factores, offset = log(casos esperados); casos esperados
#   = Σ beneficiarios del Servicio-año por sexo × quinquenio × tasa nacional 2019
#   de ese sexo × quinquenio (estandarización indirecta). IC 95% de Wald.
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(MASS) })
args <- commandArgs(trailingOnly = TRUE)
f1 <- args[1]; b1 <- args[2]; sal <- args[3]
dir.create(sal, showWarnings = FALSE, recursive = TRUE)
busca <- function(dir, nombre) {
  r <- list.files(dir, paste0("^", gsub(".", "\\.", nombre, fixed = TRUE), "$"), recursive = TRUE, full.names = TRUE)
  if (!length(r)) stop("No se encontró ", nombre, " en ", dir); r[1]
}
anios <- 2019:2025

# ---- 0. Universo -------------------------------------------------------------
ep <- readRDS(busca(f1, "episodios_amputacion_2019_2025.rds"))[incluido == TRUE]
n_esperado <- c(2130, 2106, 2249, 2690, 2804, 3128, 3296)
if (nrow(ep) != 18403 || !all(ep[, .N, keyby = anio]$N == n_esperado)) stop("El universo no es 18.403")
ep[, edad_inf := as.integer(sub("^([0-9]+).*$", "\\1", tramo5))]
ep[, grupo_est := fifelse(edad_inf >= 80, "80+", sprintf("%d-%d", edad_inf, edad_inf + 4))]
c15  <- ep[edad_inf >= 15]                               # 18.402
c15s <- c15[sexo %chin% c("HOMBRE", "MUJER")]            # 18.399
n_num <- data.table(medida = c("Universo", "15 años o más", "15 años o más y sexo conocido",
                               "Excluidos: menores de 15", "Excluidos: sexo DESCONOCIDO (≥ 15)"),
                    n = c(nrow(ep), nrow(c15), nrow(c15s), nrow(ep) - nrow(c15), nrow(c15) - nrow(c15s)))

# ---- 1. Denominadores ----------------------------------------------------------
fr  <- readRDS(busca(b1, "fonasa_resultados.rds"))
nac <- as.data.table(fr$nacional_sexo_quinquenio)      # anio × sexo × grupo_est, todos los beneficiarios
nac[, sexo := chartr("Ó", "O", sexo)]
nac_tot <- nac[, .(benef_15 = sum(beneficiarios)), keyby = anio]
nac_hm  <- nac[sexo %chin% c("HOMBRE", "MUJER"), .(pob = sum(beneficiarios)), by = .(anio, sexo, grupo_est)]

den <- fread(busca(b1, "denominador_fonasa_servicio_anio_sexo_edad.csv"), sep = ";", dec = ",", encoding = "UTF-8")
den[, sexo := chartr("Ó", "O", sexo)]
den <- den[, .(beneficiarios = sum(beneficiarios)), by = .(servicio_salud, anio, sexo, grupo_est = sub("^0", "", quinquenio))]
den[, imputado := FALSE]
if (max(den$anio) != 2024) stop("Se esperaba el denominador por Servicio 2019–2024")
# Imputación 2025 por Servicio
fac <- merge(nac_hm[anio == 2025, .(sexo, grupo_est, p25 = pob)], nac_hm[anio == 2024, .(sexo, grupo_est, p24 = pob)],
             by = c("sexo", "grupo_est"))
fac[, factor := p25 / p24]
fac_tot <- nac_tot[anio == 2025, benef_15] / nac_tot[anio == 2024, benef_15]
d25 <- merge(den[anio == 2024], fac[, .(sexo, grupo_est, factor)], by = c("sexo", "grupo_est"), all.x = TRUE)
d25[is.na(factor), factor := fac_tot]                    # sexo indeterminado o sin información
d25[, `:=`(anio = 2025L, beneficiarios = beneficiarios * factor, imputado = TRUE)]
den <- rbind(den, d25[, .(servicio_salud, anio, sexo, grupo_est, beneficiarios, imputado)])
setorder(den, servicio_salud, anio, sexo, grupo_est)
fac_tabla <- fac[order(sexo, grupo_est)][, .(sexo, quinquenio = grupo_est, total_nacional_2024 = p24,
                                             total_nacional_2025 = p25, factor)]

# ---- 2. Utilidades ---------------------------------------------------------------
pois <- function(x, pt) { ci <- poisson.test(round(x))$conf.int; 1e5 * c(x / pt, ci[1] / pt, ci[2] / pt) }
std <- nac_hm[anio == 2019, .(grupo_est, sexo, w = pob / sum(pob))]
# Fay y Feuer (1997): IC gamma para la tasa estandarizada directa
dsr <- function(casos, pob, w) {
  y <- sum(w * casos / pob); v <- sum(w^2 * casos / pob^2); wm <- max(w / pob)
  li <- if (y > 0) qgamma(0.025, shape = y^2 / v, scale = v / y) else 0
  ls <- qgamma(0.975, shape = (y + wm)^2 / (v + wm^2), scale = (v + wm^2) / (y + wm))
  1e5 * c(y, li, ls)
}
celdas <- function(pob_dt, casos_dt) {   # une población y casos por sexo × quinquenio con los pesos
  x <- merge(merge(std, pob_dt, by = c("grupo_est", "sexo"), all.x = TRUE), casos_dt, by = c("grupo_est", "sexo"), all.x = TRUE)
  x[is.na(casos), casos := 0L]; x
}

# ---- 3. Tasas nacionales anuales (1b) -------------------------------------------
tasa_anio <- rbindlist(lapply(c(anios, NA), function(y) {
  sel <- if (is.na(y)) anios else y
  casos <- nrow(c15[anio %in% sel]); b <- nac_tot[anio %in% sel, sum(benef_15)]
  cr <- pois(casos, b)
  x <- celdas(nac_hm[anio %in% sel, .(pob = sum(pob)), by = .(grupo_est, sexo)],
              c15s[anio %in% sel, .(casos = .N), by = .(grupo_est, sexo)])
  es <- dsr(x$casos, x$pob, x$w)
  data.table(periodo = if (is.na(y)) "2019–2025" else as.character(y), casos_15mas = casos,
             casos_15mas_sexo_conocido = sum(x$casos), beneficiarios_15mas = b,
             beneficiarios_15mas_hm = sum(x$pob),
             cruda = cr[1], cruda_li = cr[2], cruda_ls = cr[3],
             estandarizada = es[1], estandarizada_li = es[2], estandarizada_ls = es[3])
}))

# ---- 4. Tasas semestrales estandarizadas (1c, Figura 1) ---------------------------
tasa_sem <- rbindlist(lapply(anios, function(y) rbindlist(lapply(1:2, function(s) {
  casos <- nrow(c15[anio == y & semestre == s])
  cr <- pois(casos, 0.5 * nac_tot[anio == y, benef_15])
  x <- celdas(nac_hm[anio == y, .(pob = 0.5 * pob), by = .(grupo_est, sexo)],
              c15s[anio == y & semestre == s, .(casos = .N), by = .(grupo_est, sexo)])
  es <- dsr(x$casos, x$pob, x$w)
  data.table(anio = y, semestre = s, periodo = sprintf("%d-S%d", y, s), casos_15mas = casos,
             casos_15mas_sexo_conocido = sum(x$casos), persona_anios_15mas = 0.5 * nac_tot[anio == y, benef_15],
             cruda = cr[1], cruda_li = cr[2], cruda_ls = cr[3],
             estandarizada = es[1], estandarizada_li = es[2], estandarizada_ls = es[3])
}))))

# ---- 5. Panel Servicio × año y modelo (1d) ----------------------------------------
tasa19 <- merge(nac_hm[anio == 2019, .(grupo_est, sexo, pob)], c15s[anio == 2019, .(casos = .N), by = .(grupo_est, sexo)],
                by = c("grupo_est", "sexo"), all.x = TRUE)
tasa19[is.na(casos), casos := 0L]; tasa19[, tasa_2019 := casos / pob]
esp <- merge(den[sexo %chin% c("HOMBRE", "MUJER")], tasa19[, .(grupo_est, sexo, tasa_2019)], by = c("grupo_est", "sexo"))
panel <- esp[, .(beneficiarios_15mas_hm = sum(beneficiarios), esperados = sum(beneficiarios * tasa_2019),
                 imputado = any(imputado)), by = .(servicio_salud, anio)]
panel <- merge(panel, den[, .(beneficiarios_15mas = sum(beneficiarios)), by = .(servicio_salud, anio)], by = c("servicio_salud", "anio"))
cs <- c15s[, .(casos = .N), by = .(servicio_salud, anio)]
panel <- merge(panel, cs, by = c("servicio_salud", "anio"), all.x = TRUE)
panel[is.na(casos), casos := 0L]
panel <- merge(panel, c15[, .(casos_15mas_todos = .N), by = .(servicio_salud, anio)], by = c("servicio_salud", "anio"), all.x = TRUE)
panel[is.na(casos_15mas_todos), casos_15mas_todos := 0L]
setcolorder(panel, c("servicio_salud", "anio", "casos", "casos_15mas_todos", "beneficiarios_15mas",
                     "beneficiarios_15mas_hm", "esperados", "imputado"))
setorder(panel, servicio_salud, anio)
if (nrow(panel) != 203) stop("El panel no tiene 203 celdas: ", nrow(panel))
if (sum(panel$casos) != nrow(c15s)) stop("Los casos del panel no suman 18.399")
panel[, `:=`(f_anio = relevel(factor(anio), ref = "2019"), f_serv = factor(servicio_salud))]
mod1 <- glm.nb(casos ~ f_anio + f_serv + offset(log(esperados)), data = panel)
b <- coef(summary(mod1)); ci <- confint.default(mod1)
rr <- data.table(termino = rownames(b), coef = b[, 1], ee = b[, 2], z = b[, 3], p = b[, 4],
                 rr = exp(b[, 1]), rr_li = exp(ci[rownames(b), 1]), rr_ls = exp(ci[rownames(b), 2]))
rr_anio <- rbind(data.table(anio = 2019L, rr = 1, rr_li = NA_real_, rr_ls = NA_real_),
                 rr[grepl("^f_anio", termino), .(anio = as.integer(sub("f_anio", "", termino)), rr, rr_li, rr_ls)])
res_dev <- residuals(mod1, type = "deviance"); res_pea <- residuals(mod1, type = "pearson")
diag1 <- data.table(medida = c("Observaciones (Servicio × año)", "Theta (binomial negativa)", "EE de theta",
                               "Iteraciones", "Convergió", "Devianza residual", "Grados de libertad residuales",
                               "Devianza / gl", "Chi² de Pearson / gl", "Residuos de devianza: mínimo",
                               "Residuos de devianza: percentil 25", "Residuos de devianza: mediana",
                               "Residuos de devianza: percentil 75", "Residuos de devianza: máximo",
                               "Residuos de Pearson con |r| > 2 (n)", "Residuos de Pearson con |r| > 3 (n)",
                               "AIC", "Casos observados (suma)", "Casos ajustados (suma)"),
                    valor = c(nrow(panel), mod1$theta, mod1$SE.theta, mod1$iter, as.numeric(mod1$converged),
                              deviance(mod1), df.residual(mod1), deviance(mod1) / df.residual(mod1),
                              sum(res_pea^2) / df.residual(mod1), quantile(res_dev, c(0, .25, .5, .75, 1)),
                              sum(abs(res_pea) > 2), sum(abs(res_pea) > 3), AIC(mod1), sum(panel$casos), sum(fitted(mod1))))
panel[, `:=`(ajustados = fitted(mod1), residuo_devianza = res_dev, residuo_pearson = res_pea)]

# ---- 6. Por Servicio: tasa estandarizada directa 2019 y 2025 (1e) -----------------
por_serv <- rbindlist(lapply(sort(unique(den$servicio_salud)), function(s) rbindlist(lapply(c(2019L, 2025L), function(y) {
  x <- celdas(den[servicio_salud == s & anio == y & sexo %chin% c("HOMBRE", "MUJER"), .(pob = sum(beneficiarios)), by = .(grupo_est, sexo)],
              c15s[servicio_salud == s & anio == y, .(casos = .N), by = .(grupo_est, sexo)])
  es <- dsr(x$casos, x$pob, x$w)
  data.table(servicio_salud = s, anio = y, casos = sum(x$casos), beneficiarios_15mas_hm = sum(x$pob),
             estandarizada = es[1], estandarizada_li = es[2], estandarizada_ls = es[3])
}))))
serv_w <- dcast(por_serv, servicio_salud ~ anio, value.var = c("casos", "estandarizada", "estandarizada_li", "estandarizada_ls"))
serv_w[, sube := estandarizada_2025 > estandarizada_2019]
serv_w[, razon_2025_2019 := estandarizada_2025 / estandarizada_2019]
setorder(serv_w, estandarizada_2019)
resumen_serv <- data.table(medida = c("Servicios", "Servicios en que la tasa estandarizada sube (2025 > 2019)",
                                      "Tasa estandarizada 2019: mínimo", "Tasa estandarizada 2019: máximo",
                                      "Tasa estandarizada 2025: mínimo", "Tasa estandarizada 2025: máximo"),
                           valor = c(nrow(serv_w), sum(serv_w$sube), min(serv_w$estandarizada_2019), max(serv_w$estandarizada_2019),
                                     min(serv_w$estandarizada_2025), max(serv_w$estandarizada_2025)))

saveRDS(list(n_numerador = n_num, factor_2025 = fac_tabla, factor_2025_otros_sexos = fac_tot,
             denominador_servicio = den, tasa_anio = tasa_anio, tasa_semestre = tasa_sem,
             tasa_2019_sexo_quinquenio = tasa19, panel = panel[, !c("f_anio", "f_serv")],
             modelo_coeficientes = rr, rr_anio = rr_anio, diagnostico = diag1,
             por_servicio = serv_w, resumen_servicio = resumen_serv), file.path(sal, "obj1.rds"))
saveRDS(mod1, file.path(sal, "modelo_obj1.rds"))
print(n_num); print(tasa_anio[, .(periodo, casos_15mas, cruda, estandarizada)]); print(rr_anio); print(diag1); print(resumen_serv)
