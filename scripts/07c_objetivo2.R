# =============================================================================
# 07c_objetivo2.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
#           2019–2025 (Rev Chil Endocrinol Diabetes)
# Fase 5-B2 — Objetivo 2: revascularización y estudio vascular (decisiones del
# autor, 30-11-2026).
#
# Uso:  Rscript 07c_objetivo2.R <carpeta_fase1> <carpeta_b1> <carpeta_b2_bases> <carpeta_salida>
#   carpeta_fase1:    episodios_amputacion_2019_2025.rds
#   carpeta_b1:       cap_hosp_<año>.rds (grupos de capacidad de la B1, para comparar)
#   carpeta_b2_bases: cap2_<año>.rds y vasc_<año>.rds (de 07a)
# Salida: obj2.rds
#
# Definiciones:
# - Revascularización: 39.50, 39.90, 00.55, 39.29, 38.18, 39.25, 38.08 en el
#   mismo episodio; los episodios con marcador de diálisis y SIN EAEI cuentan
#   como sin revascularización (decisión 4; 50 episodios en la B1).
# - Estudio vascular: arteriografía 88.40–88.44, 88.47–88.49 o eco-Doppler 88.77
#   (Tabla 1). Categorías excluyentes: revascularización; estudio vascular sin
#   revascularización; ninguno de los dos.
# - EAEI e infección: listas de la B1 (prefijos CIE-10).
# - Capacidad vascular del hospital: revascularizaciones de extremidad inferior
#   con diagnóstico de EAEI en egresos 2019–2025 SIN amputación mayor
#   (84.13–84.19); < 10 frente a ≥ 10 en 7 años.
# - Ventana de 12 meses (amputaciones con ingreso desde el 1-1-2022): egresos del
#   mismo identificador (tramo 2021–2025) en cualquier hospital GRD con fecha de
#   alta entre 365 días antes del ingreso y el día del ingreso, distintos del
#   propio episodio, con revascularización válida o arteriografía 88.40–88.49
#   (y, para «algún procedimiento vascular», eco-Doppler 88.77).
# - Modelo: lme4::glmer, revascularización ~ grupo de edad (4) + sexo +
#   severidad (0–1, 2, 3) + año + capacidad + (1 | hospital), n = 18.400 (sin
#   los 3 con sexo DESCONOCIDO). OR con IC 95% de Wald; MOR con IC 95% por
#   verosimilitud perfilada de la desviación estándar entre hospitales.
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(lme4) })
args <- commandArgs(trailingOnly = TRUE)
f1 <- args[1]; b1 <- args[2]; b2b <- args[3]; sal <- args[4]
dir.create(sal, showWarnings = FALSE, recursive = TRUE)
busca <- function(dir, nombre) {
  r <- list.files(dir, paste0("^", gsub(".", "\\.", nombre, fixed = TRUE), "$"), recursive = TRUE, full.names = TRUE)
  if (!length(r)) stop("No se encontró ", nombre, " en ", dir); r[1]
}
anios <- 2019:2025
cp <- function(x, n) { if (n == 0) return(c(NA, NA, NA)); ci <- binom.test(x, n)$conf.int; 100 * c(x / n, ci) }
prop <- function(dt, var, by) {   # % con IC 95% de Clopper-Pearson de una variable lógica
  r <- dt[, .(n = .N, x = sum(get(var))), keyby = by]
  r[, c("pct", "li", "ls") := as.list(cp(x, n)), by = seq_len(nrow(r))]
  r[, variable := var][]
}

# ---- 0. Universo y marcas (definiciones de la B1, recalculadas) -----------------
m <- readRDS(busca(f1, "episodios_amputacion_2019_2025.rds"))[incluido == TRUE]
n_esperado <- c(2130, 2106, 2249, 2690, 2804, 3128, 3296)
if (nrow(m) != 18403 || !all(m[, .N, keyby = anio]$N == n_esperado)) stop("El universo no es 18.403")
limpia_dx <- function(x) gsub("[^A-Z0-9]", "", toupper(x))
tiene_pref <- function(codigos, pref) vapply(codigos, function(cs)
  any(vapply(pref, function(p) any(startsWith(cs, p)), logical(1))), logical(1))
pref_eaei <- c("I702", "I739", "I743", "I744", "I745", "E105", "E115", "E125", "E135", "E145")
pref_inf  <- c("A40", "A41", "L02", "L03", "M86", "M726", "A480")
pref_dial <- c("N180", "N185", "N186", "Z992", "Z49", "T824", "T825")
px_dial   <- c("39.27", "39.42", "39.43", "39.49", "39.95")
dx <- lapply(strsplit(m$dx_todos, ";", fixed = TRUE), limpia_dx)
px <- strsplit(m$px_todos, ";", fixed = TRUE)
m[, `:=`(eaei = tiene_pref(dx, pref_eaei), infeccion = tiene_pref(dx, pref_inf),
         dialisis = tiene_pref(dx, pref_dial) | vapply(px, function(p) any(p %chin% px_dial), logical(1)))]
m[, revasc_dudosa := revasc & dialisis & !eaei]
m[, revasc2 := revasc & !revasc_dudosa]
m[, estudio_sin_revasc := estudio_vasc & !revasc2]
m[, ninguno2 := !revasc2 & !estudio_vasc]
m[, estrato := factor(paste0(fifelse(eaei, "EAEI sí", "EAEI no"), " / ", fifelse(infeccion, "infección sí", "infección no")),
                      levels = c("EAEI sí / infección sí", "EAEI sí / infección no", "EAEI no / infección sí", "EAEI no / infección no"))]
control <- data.table(medida = c("Episodios", "Con EAEI", "Con infección", "Revascularización (definición anterior)",
                                 "Revascularizaciones dudosas (diálisis sin EAEI)", "Revascularización (definición B2)",
                                 "Estudio vascular (cualquiera)", "Estudio vascular sin revascularización", "Ninguno de los dos"),
                      n = c(nrow(m), sum(m$eaei), sum(m$infeccion), sum(m$revasc), sum(m$revasc_dudosa), sum(m$revasc2),
                            sum(m$estudio_vasc), sum(m$estudio_sin_revasc), sum(m$ninguno2)))
if (sum(m$revasc_dudosa) != 50) stop("Los dudosos no son 50 como en la B1")

# ---- 2a. Por año y total ------------------------------------------------------------
m[, periodo := as.character(anio)]
mt <- rbind(m, copy(m)[, periodo := "2019–2025"])
a2 <- rbindlist(lapply(c("revasc2", "estudio_sin_revasc", "ninguno2", "estudio_vasc"), function(v) prop(mt, v, "periodo")))

# ---- 2b. Estratos EAEI × infección ----------------------------------------------------
b2 <- rbindlist(lapply(c("revasc2", "estudio_sin_revasc", "ninguno2"), function(v) prop(m, v, "estrato")))

# ---- 2c. Capacidad vascular del hospital ----------------------------------------------
cap2 <- rbindlist(lapply(anios, function(y) readRDS(busca(b2b, sprintf("cap2_%d.rds", y)))))
cap1 <- rbindlist(lapply(anios, function(y) readRDS(busca(b1, sprintf("cap_hosp_%d.rds", y)))), fill = TRUE)
hosp65 <- sort(unique(cap1[anio == 2019, cod_hospital]))   # los 65 hospitales de 2019, presentes los 7 años
if (!all(sapply(anios, function(y) all(hosp65 %chin% cap1[anio == y, cod_hospital])))) stop("Algún hospital de 2019 falta en otro año")
cap1 <- cap1[cod_hospital %chin% hosp65]
if (length(hosp65) != 65) stop("Se esperaban los 65 hospitales de la B1")
ver_cap <- merge(cap2[cod_hospital %chin% hosp65, .(revasc_eaei_b2 = sum(revasc_eaei)), by = anio],
                 cap1[, .(revasc_eaei_b1 = sum(revasc_eaei)), by = anio], by = "anio")
cap <- merge(cap2[cod_hospital %chin% hosp65, .(egresos = sum(egresos), revasc_eaei_7a = sum(revasc_eaei),
                                                  revasc_eaei_sin_amp_7a = sum(revasc_eaei_sin_amp)), by = cod_hospital],
             cap1[, .(revasc_eaei_b1 = sum(revasc_eaei)), by = cod_hospital], by = "cod_hospital")
cap[, capacidad := factor(fifelse(revasc_eaei_sin_amp_7a >= 10, "≥ 10", "< 10"), levels = c("< 10", "≥ 10"))]
cap[, capacidad_b1 := factor(fifelse(revasc_eaei_b1 >= 10, "≥ 10", "< 10"), levels = c("< 10", "≥ 10"))]
cap[, grupo_b1_3 := fcase(revasc_eaei_b1 == 0, "Sin revascularizaciones", revasc_eaei_b1 < 10, "1–9 en 7 años", default = "≥ 10 en 7 años")]
cambio <- cap[, .N, by = .(capacidad_b1, capacidad)][order(capacidad_b1, capacidad)]
m <- merge(m, cap[, .(cod_hospital, capacidad, revasc_eaei_sin_amp_7a)], by = "cod_hospital", all.x = TRUE)
if (anyNA(m$capacidad)) stop("Hay amputaciones en hospitales sin capacidad calculada")
hosp_amp <- m[, .(amputaciones = .N), by = .(cod_hospital, capacidad)]
cap_grupo <- merge(prop(m, "revasc2", "capacidad"), hosp_amp[, .(hospitales_con_amputaciones = .N), by = capacidad], by = "capacidad")
cap_grupo <- merge(cap_grupo, cap[, .(hospitales_65 = .N), by = capacidad], by = "capacidad")
cap_resumen <- data.table(
  medida = c("Hospitales (65)", "Hospitales < 10", "Hospitales ≥ 10", "Hospitales con amputaciones (n)",
             "Cambian de grupo frente a la B1 (de < 10 a ≥ 10)", "Cambian de grupo frente a la B1 (de ≥ 10 a < 10)",
             "Revascularizaciones con EAEI, todos los egresos 2019–2025 (65 hospitales)",
             "Revascularizaciones con EAEI, sin amputación mayor (65 hospitales)"),
  valor = c(nrow(cap), sum(cap$capacidad == "< 10"), sum(cap$capacidad == "≥ 10"), uniqueN(m$cod_hospital),
            cap[capacidad_b1 == "< 10" & capacidad == "≥ 10", .N], cap[capacidad_b1 == "≥ 10" & capacidad == "< 10", .N],
            sum(cap$revasc_eaei_7a), sum(cap$revasc_eaei_sin_amp_7a)))

# ---- 2d. Revascularización en los 12 meses previos ------------------------------------
vasc <- rbindlist(lapply(2021:2025, function(y) readRDS(busca(b2b, sprintf("vasc_%d.rds", y)))))
vasc <- vasc[!is.na(id) & trimws(id) != "" & !is.na(fecha_alta)]
ix <- m[fecha_ingreso >= as.IDate("2022-01-01") | (is.na(fecha_ingreso) & fecha_alta >= as.IDate("2022-01-01"))]
ix[, ref := fifelse(is.na(fecha_ingreso), fecha_alta, fecha_ingreso)]
ix[, fila := .I]
ix[, id_valido := !is.na(id_paciente) & trimws(id_paciente) != ""]
cand <- merge(ix[id_valido == TRUE, .(fila, id = id_paciente, cod_hospital, ref, fi = fecha_ingreso, fa = fecha_alta)],
              vasc[, .(id, h_prev = cod_hospital, fi_prev = fecha_ingreso, fa_prev = fecha_alta, revasc_valida, art_b2, art_f1, art_8848, doppler)],
              by = "id", allow.cartesian = TRUE)
cand <- cand[fa_prev <= ref & fa_prev >= ref - 365L]
cand <- cand[!(h_prev == cod_hospital & fa_prev == fa & (fi_prev == fi | (is.na(fi_prev) & is.na(fi))))]   # el propio episodio
prev <- cand[, .(prev_revasc = any(revasc_valida), prev_art = any(art_b2), prev_art_solo_88_45_46 = any(art_b2 & !art_f1), prev_art_8848 = any(art_8848),
                 prev_doppler = any(doppler), prev_otro_hospital = any(h_prev != cod_hospital)), by = fila]
ix <- merge(ix, prev, by = "fila", all.x = TRUE)
for (v in c("prev_revasc", "prev_art", "prev_art_solo_88_45_46", "prev_art_8848", "prev_doppler", "prev_otro_hospital")) ix[is.na(get(v)), (v) := FALSE]
ix[, prev_o_episodio_revasc := prev_revasc | revasc2]
ix[, algun_vascular := prev_revasc | prev_art | prev_doppler | revasc2 | estudio_vasc]
ix[, periodo := as.character(anio)]
ixt <- rbind(ix, copy(ix)[, periodo := "2022–2025"])
d2_anio <- rbindlist(lapply(c("prev_revasc", "prev_o_episodio_revasc", "algun_vascular"), function(v) prop(ixt, v, "periodo")))
d2_cap  <- rbindlist(lapply(c("prev_revasc", "prev_o_episodio_revasc", "algun_vascular"), function(v) prop(ixt[periodo == "2022–2025"], v, "capacidad")))
d2_ctrl <- data.table(medida = c("Amputaciones con ingreso desde el 1-1-2022", "  de ellas sin fecha de ingreso (se usa la fecha de alta)",
                                 "  sin identificador", "Egresos vasculares 2021–2025 con identificador (todos los hospitales)",
                                 "Egresos previos encontrados en la ventana", "Amputaciones con revascularización previa",
                                 "  previa en otro hospital (cualquier procedimiento vascular previo)",
                                 "Amputaciones con arteriografía previa", "  de ellas con arteriografía de extremidad inferior (88.48)",
                                 "  de ellas solo por 88.45 u 88.46 (fuera de la Tabla 1)",
                                 "Amputaciones cuyo único procedimiento vascular previo es una arteriografía distinta de 88.48",
                                 "Amputaciones con eco-Doppler previo"),
                      n = c(nrow(ix), ix[is.na(fecha_ingreso), .N], ix[id_valido == FALSE, .N], nrow(vasc), nrow(cand),
                            sum(ix$prev_revasc), sum(ix$prev_otro_hospital), sum(ix$prev_art), sum(ix$prev_art_8848),
                            sum(ix$prev_art_solo_88_45_46),
                            ix[prev_art & !prev_art_8848 & !prev_revasc & !prev_doppler, .N], sum(ix$prev_doppler)))

# ---- 2e. Modelo logístico mixto ------------------------------------------------------
d <- m[sexo %chin% c("HOMBRE", "MUJER")]
d[, `:=`(edad4 = factor(grupo_edad, levels = c("<45", "45-64", "65-74", "75+")),
         sexo_f = factor(sexo, levels = c("HOMBRE", "MUJER")),
         sev = factor(fifelse(severidad <= 1, "0-1", as.character(severidad)), levels = c("0-1", "2", "3")),
         anio_f = factor(anio), hospital = factor(cod_hospital), y = as.integer(revasc2))]
if (nrow(d) != 18400) stop("El modelo debe tener n = 18.400")
ctl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
or_tab <- function(mod) {
  b <- coef(summary(mod)); data.table(termino = rownames(b), coef = b[, 1], ee = b[, 2], z = b[, 3], p = b[, 4],
                                      or = exp(b[, 1]), or_li = exp(b[, 1] - qnorm(.975) * b[, 2]), or_ls = exp(b[, 1] + qnorm(.975) * b[, 2]))
}
mor <- function(sd) exp(sqrt(2) * sd * qnorm(0.75))
perfil <- function(mod) {
  ci <- confint(mod, parm = "theta_", method = "profile", oldNames = FALSE)
  sd <- as.data.frame(VarCorr(mod))$sdcor[1]
  data.table(sd = sd, sd_li = ci[1, 1], sd_ls = ci[1, 2], varianza = sd^2, mor = mor(sd), mor_li = mor(ci[1, 1]), mor_ls = mor(ci[1, 2]))
}
# Los ajustes y los perfiles (unos 12 minutos) se guardan en caché; se reutilizan
# solo si los datos del modelo son idénticos (misma huella de los datos).
huella <- paste(nrow(d), sum(d$y), sum(as.integer(d$capacidad)), sum(as.integer(d$edad4) * d$y), sum(d$anio * d$y), sep = "-")
cache <- file.path(sal, "cache_modelos_obj2.rds")
if (file.exists(cache) && identical(readRDS(cache)$huella, huella)) {
  cc <- readRDS(cache); mod_c <- cc$con; mod_s <- cc$sin; re_c <- cc$re_c; re_s <- cc$re_s
  cat("Modelos y perfiles leídos de la caché\n")
} else {
  mod_c <- glmer(y ~ edad4 + sexo_f + sev + anio_f + capacidad + (1 | hospital), data = d, family = binomial, control = ctl)
  mod_s <- glmer(y ~ edad4 + sexo_f + sev + anio_f + (1 | hospital), data = d, family = binomial, control = ctl)
  re_c <- perfil(mod_c); re_s <- perfil(mod_s)
  saveRDS(list(huella = huella, con = mod_c, sin = mod_s, re_c = re_c, re_s = re_s), cache)
}
mor_tab <- rbind(cbind(modelo = "Con capacidad", re_c), cbind(modelo = "Sin capacidad", re_s))
var_expl <- 100 * (1 - re_c$varianza / re_s$varianza)
conv <- function(mod, nombre) {
  msgs <- mod@optinfo$conv$lme4$messages; g <- mod@optinfo$derivs
  rel <- if (!is.null(g)) with(g, max(abs(solve(Hessian, gradient)))) else NA_real_
  data.table(modelo = nombre, optimizador = mod@optinfo$optimizer, codigo_convergencia = mod@optinfo$conv$opt,
             advertencias = if (length(msgs)) paste(msgs, collapse = " | ") else "ninguna",
             gradiente_relativo_max = rel, singular = isSingular(mod), log_verosimilitud = as.numeric(logLik(mod)),
             AIC = AIC(mod), n = nobs(mod), hospitales = ngrps(mod))
}
conv_tab <- rbind(conv(mod_c, "Con capacidad"), conv(mod_s, "Sin capacidad"))
# Separación: eventos por nivel de cada variable y coeficientes extremos
sep <- rbindlist(lapply(c("edad4", "sexo_f", "sev", "anio_f", "capacidad"), function(v)
  d[, .(n = .N, eventos = sum(y), no_eventos = sum(1 - y)), keyby = .(nivel = get(v))][, variable := v][]))
sep[, celda_vacia := eventos == 0 | no_eventos == 0]
oc <- or_tab(mod_c); os <- or_tab(mod_s)
sep_coef <- data.table(medida = c("Niveles con 0 eventos o 0 no eventos", "Coeficientes con |coef| > 10", "Errores estándar > 5",
                                  "Hospitales con 0 revascularizaciones (de 61)", "Hospitales con 100% de revascularización"),
                       valor = c(sum(sep$celda_vacia), sum(abs(oc$coef) > 10), sum(oc$ee > 5),
                                 d[, sum(y), by = hospital][V1 == 0, .N], d[, mean(y), by = hospital][V1 == 1, .N]))
icc <- data.table(modelo = c("Con capacidad", "Sin capacidad"), icc = c(re_c$varianza, re_s$varianza) / (c(re_c$varianza, re_s$varianza) + pi^2 / 3))

# ---- 2f. Por hospital (Figura 3) -----------------------------------------------------
f3 <- m[, .(amputaciones = .N, revasc = sum(revasc2)), by = .(cod_hospital, capacidad, revasc_eaei_sin_amp_7a)]
f3[, c("pct", "li", "ls") := as.list(cp(revasc, amputaciones)), by = cod_hospital]
setorder(f3, pct, -amputaciones)
global <- 100 * mean(m$revasc2)

saveRDS(list(control = control, a2 = a2, b2 = b2, capacidad_hospital = cap, capacidad_cambio = cambio,
             capacidad_verificacion = ver_cap, capacidad_grupo = cap_grupo, capacidad_resumen = cap_resumen,
             d2_anio = d2_anio, d2_capacidad = d2_cap, d2_control = d2_ctrl,
             or_con_capacidad = oc, or_sin_capacidad = os, mor = mor_tab, varianza_explicada_pct = var_expl,
             convergencia = conv_tab, separacion = sep, separacion_resumen = sep_coef, icc = icc,
             por_hospital = f3, proporcion_global = global,
             episodios = m[, .(anio, cod_hospital, capacidad, eaei, infeccion, dialisis, revasc_dudosa, revasc2,
                               estudio_vasc, ninguno2)]), file.path(sal, "obj2.rds"))
saveRDS(list(con = mod_c, sin = mod_s), file.path(sal, "modelos_obj2.rds"))
print(control); print(a2[periodo == "2019–2025"]); print(b2); print(cambio); print(ver_cap); print(cap_grupo); print(cap_resumen)
print(d2_ctrl); print(d2_anio); print(d2_cap); print(oc); print(mor_tab); cat("Varianza explicada %:", var_expl, "\n")
print(conv_tab); print(sep_coef); print(sep[celda_vacia == TRUE])
