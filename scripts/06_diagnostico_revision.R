# =============================================================================
# 06_diagnostico_revision.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
#           2019–2025 (Rev Chil Endocrinol Diabetes)
# Fase 5-B1 — Diagnóstico de datos para la revisión por pares.
# SOLO DESCRIPTIVOS: no se ajustan modelos, no se cambia ninguna definición del
# manuscrito. Definiciones de la Tabla 1, 65 hospitales presentes los 7 años,
# asignación por Servicio de Salud de residencia.
#
# Uso:  Rscript 06_diagnostico_revision.R <carpeta_fase1> <carpeta_b1> <carpeta_salida>
#   carpeta_fase1: carpeta de la Fase 1 (Fase1_amputaciones descomprimido; se busca en subcarpetas) (episodios_amputacion_2019_2025.rds,
#                  grd_agr_<año>.rds, rem_bs_<año>.rds, comuna_servicio.rds,
#                  denominador_servicio_anio.rds)
#   carpeta_b1:    salidas de 06a (cap_hosp_<año>.rds, subcod_<año>.rds,
#                  columnas_<año>.txt) y, si existe, fonasa_benef.rds (06b)
# Salidas: Diagnostico_revision_B1.xlsx, Episodios_marcados.csv/.rds,
#          denominador_fonasa_servicio_anio_sexo_edad.csv (si hay FONASA),
#          cifras_resumen_B1.csv (base del resumen en Markdown).
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(openxlsx) })
args <- commandArgs(trailingOnly = TRUE)
f1 <- args[1]; b1 <- args[2]; sal <- args[3]
dir.create(sal, showWarnings = FALSE, recursive = TRUE)
anios <- 2019:2025
# Busca un archivo de la Fase 1 en cualquier subcarpeta (bases_analiticas, bases_intermedias, …)
ruta1 <- function(nombre) {
  r <- list.files(f1, paste0("^", gsub(".", "\\.", nombre, fixed = TRUE), "$"), recursive = TRUE, full.names = TRUE)
  if (!length(r)) stop("No se encontró ", nombre, " en ", f1); r[1]
}

# ---- Utilidades --------------------------------------------------------------
# Proporción con IC 95% de Clopper-Pearson (exacto binomial)
cp <- function(x, n) {
  if (n == 0) return(list(pct = NA_real_, li = NA_real_, ls = NA_real_))
  ci <- binom.test(x, n)$conf.int
  list(pct = 100 * x / n, li = 100 * ci[1], ls = 100 * ci[2])
}
# Formato chileno: punto de miles y coma decimal
fmt <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
fmt0 <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
limpia_dx <- function(x) gsub("[^A-Z0-9]", "", toupper(x))
# TRUE si algún código del episodio empieza con alguno de los prefijos (todas las combinaciones)
tiene_pref <- function(codigos, pref) vapply(codigos, function(cs)
  any(vapply(pref, function(p) any(startsWith(cs, p)), logical(1))), logical(1))
resumen <- list()
R <- function(punto, cifra, valor, origen) resumen[[length(resumen) + 1]] <<-
  data.table(punto = punto, cifra = cifra, valor = valor, origen = origen)

# ---- 0. Universo base ----------------------------------------------------------
ep <- readRDS(ruta1("episodios_amputacion_2019_2025.rds"))
m  <- ep[incluido == TRUE]
n_esperado <- c(2130, 2106, 2249, 2690, 2804, 3128, 3296)
n_obs <- m[, .N, keyby = anio]$N
if (nrow(m) != 18403 || !all(n_obs == n_esperado))
  stop("El universo no coincide con 18.403 o con los n por año; se detiene el diagnóstico.")
cat("Universo verificado: 18.403 episodios;", paste(n_obs, collapse = "; "), "\n")

# Listas del punto 2a y 3b (prefijos CIE-10 OMS sin punto; CIE-9-MC con punto)
pref_eaei <- c("I702", "I739", "I743", "I744", "I745", "E105", "E115", "E125", "E135", "E145")
pref_inf  <- c("A40", "A41", "L02", "L03", "M86", "M726", "A480")
pref_r02  <- "R02"
pref_dial <- c("N180", "N185", "N186", "Z992", "Z49", "T824", "T825")
px_dial   <- c("39.27", "39.42", "39.43", "39.49", "39.95")
cod_revasc <- c("39.50", "39.90", "00.55", "39.29", "38.18", "39.25", "38.08")

dx <- lapply(strsplit(m$dx_todos, ";", fixed = TRUE), limpia_dx)
px <- strsplit(m$px_todos, ";", fixed = TRUE)
m[, `:=`(eaei = tiene_pref(dx, pref_eaei), infeccion = tiene_pref(dx, pref_inf),
         gangrena_r02 = tiene_pref(dx, pref_r02), dialisis_dx = tiene_pref(dx, pref_dial),
         dialisis_px = vapply(px, function(p) any(p %chin% px_dial), logical(1)))]
for (cc in cod_revasc) m[, (paste0("r_", cc)) := vapply(px, function(p) cc %chin% p, logical(1))]
m[, dialisis := dialisis_dx | dialisis_px]
m[, eaei_codigo_I := tiene_pref(dx, c("I702", "I739", "I743", "I744", "I745"))]   # desglose: códigos I70–I74
m[, eaei_solo_E1x5 := eaei & !eaei_codigo_I]                                        # desglose: solo E10.5–E14.5
m[, revasc_dudosa := revasc & dialisis & !eaei]
m[, ninguno := !revasc & !estudio_vasc]
m[, estrato := factor(paste0(fifelse(eaei, "EAEI sí", "EAEI no"), " / ", fifelse(infeccion, "infección sí", "infección no")),
                      levels = c("EAEI sí / infección sí", "EAEI sí / infección no",
                                 "EAEI no / infección sí", "EAEI no / infección no"))]

# ---- Punto 2: enfermedad arterial e infección ---------------------------------
sub_ep <- rbindlist(lapply(list(list("EAEI", pref_eaei), list("Infección", pref_inf), list("R02", pref_r02)),
  function(l) { cods <- unlist(lapply(dx, function(cs) unique(cs[Reduce(`|`, lapply(l[[2]], function(p) startsWith(cs, p)))])))
                if (!length(cods)) return(NULL); data.table(lista = l[[1]], codigo = cods)[, .(episodios = .N), by = .(lista, codigo)] }))
sub_todos <- rbindlist(lapply(list.files(b1, "^subcod_[0-9]{4}\\.rds$", full.names = TRUE), readRDS))
if (nrow(sub_todos)) sub_todos <- sub_todos[lista != "Diálisis", .(menciones_todos_egresos = sum(N)), by = .(lista, codigo)]
p2a <- merge(sub_ep, sub_todos, by = c("lista", "codigo"), all = TRUE)
p2a[is.na(episodios), episodios := 0L]
setorder(p2a, lista, codigo)

tab_cruz <- function(d) d[, .N, by = .(eaei, infeccion)]
p2b <- rbind(m[, .(n = .N), by = .(periodo = as.character(anio), estrato)],
             m[, .(n = .N), by = estrato][, periodo := "2019–2025"], use.names = TRUE)
p2b[, pct := 100 * n / sum(n), by = periodo]
p2b <- dcast(p2b, estrato ~ periodo, value.var = c("n", "pct"))
gangrena <- rbind(m[, .(r02 = sum(gangrena_r02), n = .N), by = .(periodo = as.character(anio))],
                  m[, .(r02 = sum(gangrena_r02), n = .N)][, periodo := "2019–2025"])
gangrena[, pct := 100 * r02 / n]

resultado_estrato <- function(d, por) {
  d[, {
    a <- cp(sum(revasc), .N); b <- cp(sum(estudio_vasc), .N); c <- cp(sum(ninguno), .N)
    .(n = .N, revasc_n = sum(revasc), revasc_pct = a$pct, revasc_li = a$li, revasc_ls = a$ls,
      estudio_n = sum(estudio_vasc), estudio_pct = b$pct, estudio_li = b$li, estudio_ls = b$ls,
      ninguno_n = sum(ninguno), ninguno_pct = c$pct, ninguno_li = c$li, ninguno_ls = c$ls)
  }, by = por]
}
p2c <- rbind(resultado_estrato(m[, periodo := as.character(anio)], c("estrato", "periodo")),
             resultado_estrato(m[, periodo := "2019–2025"], c("estrato", "periodo")))
setorder(p2c, estrato, periodo)
m[, periodo := NULL]

h_eaei <- m[, .(amputaciones = .N, con_eaei = sum(eaei), pct_eaei = 100 * mean(eaei)), by = cod_hospital]
setorder(h_eaei, pct_eaei)
q <- quantile(h_eaei$pct_eaei, c(.25, .5, .75))
p2d <- data.table(medida = c("Hospitales con casos", "Mediana (%)", "P25 (%)", "P75 (%)", "Mínimo (%)", "Máximo (%)"),
                  valor = c(nrow(h_eaei), q[2], q[1], q[3], min(h_eaei$pct_eaei), max(h_eaei$pct_eaei)))
p2b3 <- rbind(m[, .(n = .N, eaei = sum(eaei), con_codigo_I70_I74 = sum(eaei_codigo_I), solo_E1x5 = sum(eaei_solo_E1x5)),
                  by = .(periodo = as.character(anio))],
              m[, .(periodo = "2019–2025", n = .N, eaei = sum(eaei), con_codigo_I70_I74 = sum(eaei_codigo_I), solo_E1x5 = sum(eaei_solo_E1x5))])
p2b3[, `:=`(pct_eaei = 100 * eaei / n, pct_codigo_I = 100 * con_codigo_I70_I74 / n, pct_solo_E1x5 = 100 * solo_E1x5 / n)]
tot_eaei <- cp(sum(m$eaei), nrow(m)); tot_inf <- cp(sum(m$infeccion), nrow(m))
R("2", "Con EAEI registrada, 2019–2025 (%)", fmt(tot_eaei$pct), "Hoja 2, tabla b")
R("2", "EAEI: con código I70.2–I74.5; solo E10.5–E14.5 (% de 18.403)", sprintf("%s; %s", fmt(p2b3[periodo == "2019–2025", pct_codigo_I]), fmt(p2b3[periodo == "2019–2025", pct_solo_E1x5])), "Hoja 2, tabla b3")
R("2", "Con infección registrada, 2019–2025 (%)", fmt(tot_inf$pct), "Hoja 2, tabla b")
R("2", "Con R02 (gangrena no especificada), 2019–2025 (%)", fmt(gangrena[periodo == "2019–2025", pct]), "Hoja 2, tabla b2")
for (e in levels(m$estrato)) {
  z <- p2c[estrato == e & periodo == "2019–2025"]
  R("2", sprintf("%s: n; revascularización %% (IC 95%%); ninguno %%", e),
    sprintf("%s; %s (%s–%s); %s", fmt0(z$n), fmt(z$revasc_pct), fmt(z$revasc_li), fmt(z$revasc_ls), fmt(z$ninguno_pct)),
    "Hoja 2, tabla c")
}
R("2", "EAEI registrada por hospital: mediana (RIC); mínimo–máximo (%)",
  sprintf("%s (%s–%s); %s–%s", fmt(q[2]), fmt(q[1]), fmt(q[3]), fmt(min(h_eaei$pct_eaei)), fmt(max(h_eaei$pct_eaei))),
  "Hoja 2, tabla d")

# ---- Punto 3: especificidad de la revascularización ------------------------
rv <- m[revasc == TRUE]
p3a <- data.table(codigo = cod_revasc,
                  episodios = sapply(cod_revasc, function(cc) sum(rv[[paste0("r_", cc)]])))
p3a[, pct_de_revascularizados := 100 * episodios / nrow(rv)]
p3b <- data.table(
  medida = c("Episodios con revascularización", "Con marcador de diálisis (diagnóstico o procedimiento)",
             "  por diagnóstico", "  por procedimiento", "Con diálisis y SIN diagnóstico de EAEI (dudosos)"),
  episodios = c(nrow(rv), sum(rv$dialisis), sum(rv$dialisis_dx), sum(rv$dialisis_px), sum(rv$revasc_dudosa)))
marc <- c(setNames(pref_dial, pref_dial), setNames(px_dial, px_dial))
p3b2 <- data.table(marcador = names(marc), tipo = c(rep("diagnóstico CIE-10", length(pref_dial)), rep("procedimiento CIE-9-MC", length(px_dial))),
  episodios_revascularizados = c(sapply(pref_dial, function(p) sum(vapply(dx[m$revasc], function(cs) any(startsWith(cs, p)), logical(1)))),
                                 sapply(px_dial, function(p) sum(vapply(px[m$revasc], function(z) p %chin% z, logical(1))))))
p3c <- rbind(
  m[, {a <- cp(sum(revasc), .N); b <- cp(sum(revasc & !revasc_dudosa), .N)
       d <- m[anio == .BY$anio & !revasc_dudosa]; e <- cp(sum(d$revasc), nrow(d))
       .(n = .N, revasc_actual_pct = a$pct, revasc_actual_li = a$li, revasc_actual_ls = a$ls,
         dudosos = sum(revasc_dudosa),
         reclasif_pct = b$pct, reclasif_li = b$li, reclasif_ls = b$ls,
         n_sin_dudosos = nrow(d), excluidos_pct = e$pct, excluidos_li = e$li, excluidos_ls = e$ls)}, by = anio][, periodo := as.character(anio)],
  {a <- cp(sum(m$revasc), nrow(m)); b <- cp(sum(m$revasc & !m$revasc_dudosa), nrow(m)); d <- m[revasc_dudosa == FALSE]; e <- cp(sum(d$revasc), nrow(d))
   data.table(anio = NA_integer_, n = nrow(m), revasc_actual_pct = a$pct, revasc_actual_li = a$li, revasc_actual_ls = a$ls,
              dudosos = sum(m$revasc_dudosa), reclasif_pct = b$pct, reclasif_li = b$li, reclasif_ls = b$ls,
              n_sin_dudosos = nrow(d), excluidos_pct = e$pct, excluidos_li = e$li, excluidos_ls = e$ls, periodo = "2019–2025")})
p3c[, anio := NULL]; setcolorder(p3c, "periodo")
z <- p3c[periodo == "2019–2025"]
R("3", "Episodios con revascularización (n)", fmt0(nrow(rv)), "Hoja 3, tabla a")
R("3", "Con marcador de diálisis; de ellos sin EAEI (dudosos)", sprintf("%s; %s", fmt0(sum(rv$dialisis)), fmt0(sum(rv$revasc_dudosa))), "Hoja 3, tabla b")
R("3", "Revascularización 2019–2025: actual; sin dudosos (reclasificados); sin dudosos (excluidos) (%)",
  sprintf("%s; %s; %s", fmt(z$revasc_actual_pct), fmt(z$reclasif_pct), fmt(z$excluidos_pct)), "Hoja 3, tabla c")

# ---- Punto 4: amputaciones solo a nivel de tobillo (84.13–84.14) --------------
m[, solo_tobillo := nivel_mayor %chin% c("84.13", "84.14")]
p4 <- rbind(m[, .(n = .N, solo_84_13_84_14 = sum(solo_tobillo), solo_84_13 = sum(nivel_mayor == "84.13"),
                  solo_84_14 = sum(nivel_mayor == "84.14")), by = .(periodo = as.character(anio))],
            m[, .(periodo = "2019–2025", n = .N, solo_84_13_84_14 = sum(solo_tobillo),
                  solo_84_13 = sum(nivel_mayor == "84.13"), solo_84_14 = sum(nivel_mayor == "84.14"))])
p4[, pct := 100 * solo_84_13_84_14 / n]
R("4", "Nivel más proximal solo 84.13 o 84.14: n (% de 18.403)",
  sprintf("%s (%s%%)", fmt0(p4[periodo == "2019–2025", solo_84_13_84_14]), fmt(p4[periodo == "2019–2025", pct], 2)), "Hoja 4")

# ---- Punto 5: episodios frente a personas ------------------------------------
cols <- rbindlist(lapply(anios, function(y) {
  f <- file.path(b1, sprintf("columnas_%d.txt", y)); cc <- if (file.exists(f)) readLines(f) else character()
  data.table(anio = y, identificador = paste(intersect(c("CIP_ENCRIPTADO", "ID_BENEFICIARIO"), cc), collapse = ", "),
             n_columnas = length(cc))
}))
ids_anio <- split(m$id_paciente, m$anio)
solap <- rbindlist(lapply(1:6, function(i) data.table(
  par = sprintf("%d–%d", anios[i], anios[i + 1]),
  pct_ids_anio2_vistos_en_anio1 = 100 * mean(unique(ids_anio[[i + 1]]) %chin% unique(ids_anio[[i]])))))
p5a <- merge(cols, m[, .(largo_id = paste(sort(unique(nchar(id_paciente))), collapse = ","),
                         ids_distintos = uniqueN(id_paciente)), by = anio], by = "anio")
# Matriz completa de solapamiento: % de identificadores del año B ya vistos en el año A
solap_mat <- CJ(anio_A = anios, anio_B = anios)[anio_A < anio_B]
solap_mat[, pct := mapply(function(a, b) 100 * mean(unique(ids_anio[[as.character(b)]]) %chin% unique(ids_anio[[as.character(a)]])), anio_A, anio_B)]
solap_w <- dcast(solap_mat, anio_A ~ anio_B, value.var = "pct")
# Tramos unibles: se corta donde el solapamiento entre años consecutivos es < 1%
corte <- solap$pct_ids_anio2_vistos_en_anio1 < 1
grupo <- cumsum(c(TRUE, corte)); tramos <- split(anios, grupo)
setorder(m, id_paciente, fecha_alta, fecha_ingreso)
orden_persona <- function(d) d[, orden := seq_len(.N), by = id_paciente][]
p5b <- rbindlist(lapply(tramos, function(ys) {
  t <- orden_persona(copy(m[anio %in% ys])); np <- t[, .N, by = id_paciente]
  data.table(tramo = sprintf("%d–%d (%s)", min(ys), max(ys), paste(unique(cols[anio %in% ys, identificador]), collapse = " → ")),
             episodios = nrow(t), personas = nrow(np), episodios_por_persona = nrow(t) / nrow(np),
             personas_1_ep = sum(np$N == 1), personas_2_ep = sum(np$N == 2), personas_3mas_ep = sum(np$N >= 3),
             episodios_2do_o_mas = sum(t$orden >= 2), pct_episodios_2do_o_mas = 100 * sum(t$orden >= 2) / nrow(t))
}))
m[, orden_anio := seq_len(.N), by = .(anio, id_paciente)]
p5c <- m[, .(episodios = .N, personas = uniqueN(id_paciente), episodios_2do_o_mas = sum(orden_anio >= 2),
             episodios_de_personas_con_2_o_mas = sum(id_paciente %chin% id_paciente[duplicated(id_paciente)])), keyby = anio]
p5c[, `:=`(pct_2do_o_mas = 100 * episodios_2do_o_mas / episodios,
           pct_de_personas_con_2_o_mas = 100 * episodios_de_personas_con_2_o_mas / episodios)]
R("5", "Tramos con identificador unible (corte donde el solapamiento consecutivo es < 1%)",
  paste(sapply(tramos, function(ys) sprintf("%d–%d", min(ys), max(ys))), collapse = " y "), "Hoja 5, tablas a2–a3")
for (k in seq_len(nrow(p5b))) R("5", sprintf("%s: personas; episodios por persona; %% episodios 2.ª o posterior", p5b$tramo[k]),
  sprintf("%s; %s; %s%%", fmt0(p5b$personas[k]), fmt(p5b$episodios_por_persona[k], 2), fmt(p5b$pct_episodios_2do_o_mas[k])), "Hoja 5, tabla b")
R("5", "Mismo año: % de episodios 2.ª o posterior (rango 2019–2025)",
  sprintf("%s–%s%%", fmt(min(p5c$pct_2do_o_mas)), fmt(max(p5c$pct_2do_o_mas))), "Hoja 5, tabla c")

# ---- Punto 6: capacidad de revascularización de cada hospital ----------------
cap <- rbindlist(lapply(list.files(b1, "^cap_hosp_[0-9]{4}\\.rds$", full.names = TRUE), readRDS), fill = TRUE)
agr <- rbindlist(lapply(anios, function(y) readRDS(ruta1(sprintf("grd_agr_%d.rds", y)))))
h65 <- Reduce(intersect, split(agr$cod_hospital, agr$anio))
cap65 <- cap[cod_hospital %chin% h65]
p6a <- dcast(cap65, cod_hospital ~ anio, value.var = "revasc_eaei", fill = 0)
p6a[, total_7_anios := rowSums(.SD), .SDcols = as.character(anios)]
tot_cap <- cap65[, .(egresos = sum(egresos), revasc_cualquiera = sum(egresos_revasc), revasc_eaei = sum(revasc_eaei)), by = cod_hospital]
p6a <- merge(p6a, tot_cap, by = "cod_hospital")
p6a[, capacidad := factor(fcase(total_7_anios == 0, "Sin revascularizaciones",
                                total_7_anios <= 9, "1–9 en 7 años",
                                default = "≥ 10 en 7 años"),
                          levels = c("Sin revascularizaciones", "1–9 en 7 años", "≥ 10 en 7 años"))]
amp_h <- m[, .(amputaciones = .N, revasc_amputados = sum(revasc)), by = cod_hospital]
p6a <- merge(p6a, amp_h, by = "cod_hospital", all.x = TRUE)
for (v in c("amputaciones", "revasc_amputados")) set(p6a, which(is.na(p6a[[v]])), v, 0L)
setorder(p6a, capacidad, -amputaciones)
p6b <- p6a[, .(hospitales = .N, hospitales_con_amputaciones = sum(amputaciones > 0)), by = capacidad][order(capacidad)]
sin_rv_amp <- p6a[amputaciones > 0 & revasc_amputados == 0]
p6c <- data.table(
  medida = c("Hospitales con amputaciones y sin revascularización en amputados (7 años)",
             "  de ellos, sin ninguna revascularización con EAEI en todos sus egresos",
             "  de ellos, sin ninguna revascularización (cualquier diagnóstico) en todos sus egresos"),
  hospitales = c(nrow(sin_rv_amp), sum(sin_rv_amp$total_7_anios == 0), sum(sin_rv_amp$revasc_cualquiera == 0)))
m <- merge(m, p6a[, .(cod_hospital, capacidad)], by = "cod_hospital", all.x = TRUE)
p6d <- m[, {a <- cp(sum(revasc), .N); .(hospitales = uniqueN(cod_hospital), amputaciones = .N,
          pct_de_amputaciones = 100 * .N / nrow(m), revasc_n = sum(revasc), revasc_pct = a$pct, revasc_li = a$li, revasc_ls = a$ls)},
         by = capacidad][order(capacidad)]
# 6e. Variable de complejidad o tipo de establecimiento en las bases
todas_cols <- unique(unlist(lapply(anios, function(y) { f <- file.path(b1, sprintf("columnas_%d.txt", y)); if (file.exists(f)) readLines(f) })))
cand <- grep("COMPLEJ|NIVEL|TIPO_EST|TIPO_HOSP|TIPO_ESTABLEC|CATEG", todas_cols, value = TRUE)
p6e <- data.table(revision = c("Columnas GRD revisadas (2019–2025)", "Columnas candidatas a complejidad o tipo de establecimiento",
                               "REM (series P y BS)"),
                  resultado = c(length(todas_cols), if (length(cand)) paste(cand, collapse = ", ") else "Ninguna",
                                "Los archivos de datos solo traen IdServicio, IdEstablecimiento, IdRegion e IdComuna; no traen complejidad ni tipo de establecimiento"))
for (k in seq_len(nrow(p6b))) R("6", sprintf("Hospitales «%s»", p6b$capacidad[k]), fmt0(p6b$hospitales[k]), "Hoja 6, tabla b")
R("6", "Sin revascularización en amputados; de ellos sin ninguna revascularización con EAEI en todos sus egresos",
  sprintf("%s; %s", fmt0(p6c$hospitales[1]), fmt0(p6c$hospitales[2])), "Hoja 6, tabla c")
for (k in seq_len(nrow(p6d))) R("6", sprintf("«%s»: amputaciones (%%); revascularización en amputados %% (IC 95%%)", p6d$capacidad[k]),
  sprintf("%s (%s%%); %s (%s–%s)", fmt0(p6d$amputaciones[k]), fmt(p6d$pct_de_amputaciones[k]), fmt(p6d$revasc_pct[k]),
          fmt(p6d$revasc_li[k]), fmt(p6d$revasc_ls[k])), "Hoja 6, tabla d")

# ---- Punto 7: cobertura GRD por Servicio de Salud ---------------------------
eq <- data.table(
  id_servicio = c(1:26, 28, 29, 33),
  servicio = c("ARICA", "IQUIQUE", "ANTOFAGASTA", "ATACAMA", "COQUIMBO", "VALPARAISO SAN ANTONIO",
    "VIÑA DEL MAR QUILLOTA", "ACONCAGUA", "METROPOLITANO NORTE", "METROPOLITANO OCCIDENTE",
    "METROPOLITANO CENTRAL", "METROPOLITANO ORIENTE", "METROPOLITANO SUR", "METROPOLITANO SURORIENTE",
    "LIBERTADOR B. O HIGGINS", "DEL MAULE", "ÑUBLE", "CONCEPCIÓN", "TALCAHUANO", "BIOBIO",
    "ARAUCANÍA SUR", "VALDIVIA", "OSORNO", "DEL RELONCAVÍ", "AYSEN", "MAGALLANES", "ARAUCO",
    "ARAUCANÍA NORTE", "CHILOÉ"))
bs <- rbindlist(lapply(anios, function(y) readRDS(ruta1(sprintf("rem_bs_%d.rds", y)))), fill = TRUE)
bs <- bs[variable %chin% c("muslo", "pierna")]
bs[, en_grd := id_establecimiento %chin% h65]
bs_est <- bs[, .(valor = sum(valor)), by = .(anio, id_servicio, id_establecimiento, en_grd)]
p7a <- bs_est[, .(bs_hosp_grd = sum(valor[en_grd]), bs_otros = sum(valor[!en_grd]),
                  establecimientos_con_amputaciones = sum(valor > 0),
                  de_ellos_en_grd = sum(valor > 0 & en_grd)), by = .(anio, id_servicio)]
p7a[, pct_en_hosp_grd := 100 * bs_hosp_grd / (bs_hosp_grd + bs_otros)]
# Amputaciones GRD de muslo y pierna (84.17 + 84.15, todas las causas) en esos hospitales,
# asignadas al Servicio del hospital (IdServicio del establecimiento en el REM)
hosp_srv <- unique(bs[en_grd == TRUE, .(cod_hospital = id_establecimiento, id_servicio)])
hosp_srv <- hosp_srv[!duplicated(cod_hospital)]
g <- ep[hosp_comun == TRUE, .(grd_muslo_pierna = sum(grepl("84.17", px_todos, fixed = TRUE)) +
                                sum(grepl("84.15", px_todos, fixed = TRUE))), by = .(anio, cod_hospital)]
g <- merge(g, hosp_srv, by = "cod_hospital")[, .(grd_muslo_pierna = sum(grd_muslo_pierna)), by = .(anio, id_servicio)]
p7a <- merge(p7a, g, by = c("anio", "id_servicio"), all.x = TRUE)
p7a[is.na(grd_muslo_pierna), grd_muslo_pierna := 0L]
p7a[, cobertura_grd_sobre_bs_hosp_grd := fifelse(bs_hosp_grd > 0, 100 * grd_muslo_pierna / bs_hosp_grd, NA_real_)]
p7a <- merge(eq, p7a, by = "id_servicio", all.y = TRUE)
setorder(p7a, id_servicio, anio)
p7a_res <- p7a[anio %in% c(2019, 2025), .(servicio, anio, pct_en_hosp_grd, cobertura_grd_sobre_bs_hosp_grd)]
nac7 <- bs_est[, .(pct = 100 * sum(valor[en_grd]) / sum(valor)), by = anio][order(anio)]
R("7", "% de amputaciones REM BS (muslo y pierna) hechas en los 65 hospitales GRD, nacional 2019; 2025",
  sprintf("%s; %s", fmt(nac7[anio == 2019, pct]), fmt(nac7[anio == 2025, pct])), "Hoja 7, tabla a")
r19 <- p7a[anio == 2019 & !is.na(pct_en_hosp_grd)]
R("7", "Mismo % por Servicio 2019: mínimo–máximo", sprintf("%s–%s", fmt(min(r19$pct_en_hosp_grd)), fmt(max(r19$pct_en_hosp_grd))), "Hoja 7, tabla a")
excl <- ep[amp_mayor & diabetes & hosp_comun == FALSE]
p7b <- dcast(excl[, .N, by = .(servicio_salud, anio)], servicio_salud ~ anio, value.var = "N", fill = 0)
p7b[, total := rowSums(.SD), .SDcols = setdiff(names(p7b), "servicio_salud")]
setorder(p7b, -total)
p7b_h <- excl[, .(amputaciones_dm = .N, anios = paste(sort(unique(anio)), collapse = ",")), by = cod_hospital][order(-amputaciones_dm)]
h_nuevos <- setdiff(unique(agr$cod_hospital), h65)
hosp_anio_nuevos <- agr[cod_hospital %chin% h_nuevos, uniqueN(paste(anio, cod_hospital))]
R("7", "Hospitales GRD excluidos: distintos (hospital-años); con amputaciones mayores en diabéticos; amputaciones que quedan fuera, 2023–2025",
  sprintf("%s (%s); %s; %s", fmt0(length(h_nuevos)), fmt0(hosp_anio_nuevos), fmt0(uniqueN(excl$cod_hospital)), fmt0(nrow(excl))), "Hoja 7, tabla b")

# ---- Punto 1: beneficiarios FONASA (si 06b dejó la base) -----------------------
f_fon <- file.path(b1, "fonasa_resultados.rds")
p1 <- if (file.exists(f_fon)) readRDS(f_fon) else NULL
if (!is.null(p1)) {
  fwrite(p1$denominador, file.path(sal, "denominador_fonasa_servicio_anio_sexo_edad.csv"), sep = ";", bom = TRUE, dec = ",")
  for (k in seq_len(nrow(p1$resumen))) R("1", p1$resumen$cifra[k], p1$resumen$valor[k], "Hoja 1")
}

# ---- Episodios marcados --------------------------------------------------------
em <- m[, .(anio, semestre, cod_hospital, servicio_salud, id_paciente, sexo, tramo5,
            eaei, eaei_codigo_I, eaei_solo_E1x5, infeccion, gangrena_r02, dialisis_dx, dialisis_px, dialisis,
            revasc, estudio_vasc, ninguno, revasc_dudosa, nivel_mayor, solo_tobillo,
            capacidad_hospital = as.character(capacidad), orden_anio)]
saveRDS(em, file.path(sal, "Episodios_marcados.rds"))
fwrite(em, file.path(sal, "Episodios_marcados.csv"), sep = ";", bom = TRUE)

# ---- Excel ---------------------------------------------------------------------
wb <- createWorkbook()
e_tit <- createStyle(textDecoration = "bold", fontSize = 12)
e_enc <- createStyle(textDecoration = "bold", border = "bottom", wrapText = TRUE, valign = "top")
f_ent <- createStyle(numFmt = "#,##0"); f_dec <- createStyle(numFmt = "0.0")
escribe <- function(hoja, bloques) {
  addWorksheet(wb, hoja); fila <- 1
  for (b in bloques) {
    writeData(wb, hoja, b$titulo, startRow = fila); addStyle(wb, hoja, e_tit, rows = fila, cols = 1); fila <- fila + 1
    if (!is.null(b$nota)) { writeData(wb, hoja, b$nota, startRow = fila); fila <- fila + 1 }
    d <- as.data.frame(b$datos)
    writeData(wb, hoja, d, startRow = fila, headerStyle = e_enc)
    for (j in seq_along(d)) if (is.numeric(d[[j]])) {
      st <- if (all(d[[j]] == round(d[[j]]), na.rm = TRUE)) f_ent else f_dec
      addStyle(wb, hoja, st, rows = (fila + 1):(fila + nrow(d)), cols = j, stack = TRUE)
    }
    fila <- fila + nrow(d) + 3
  }
  setColWidths(wb, hoja, 1:30, "auto")
}
escribe("Resumen", list(list(titulo = "Cifras clave del diagnóstico B1 (solo descriptivos; origen = hoja y tabla)",
                             datos = rbindlist(resumen)[order(punto)])))
if (!is.null(p1)) escribe("1. FONASA", p1$hojas) else
  escribe("1. FONASA", list(list(titulo = "Punto 1 pendiente", datos = data.table(estado = "Archivos de beneficiarios FONASA no recibidos en el chat"))))
escribe("2. EAEI e infección", list(
  list(titulo = "a) Subcódigos CIE-10 (OMS) encontrados", nota = "episodios = entre los 18.403; menciones_todos_egresos = menciones en todos los egresos GRD 2019–2025, todos los hospitales", datos = p2a),
  list(titulo = "b) Enfermedad arterial de extremidad inferior (EAEI) × infección, por año", datos = p2b),
  list(titulo = "b2) Gangrena no especificada (R02), aparte", datos = gangrena),
  list(titulo = "b3) Desglose de la EAEI: con algún código I70.2–I74.5 frente a solo E10.5–E14.5", datos = p2b3),
  list(titulo = "c) Revascularización, estudio vascular y ninguno (%, IC 95% Clopper-Pearson) por estrato y año", datos = p2c),
  list(titulo = "d) % con EAEI registrada por hospital (hospitales con casos)", datos = p2d),
  list(titulo = "d2) Detalle por hospital", datos = h_eaei)))
escribe("3. Revascularización", list(
  list(titulo = "a) Episodios con revascularización: conteo por código (un episodio puede tener varios)", datos = p3a),
  list(titulo = "b) Marcadores de acceso de diálisis en el mismo episodio", datos = p3b),
  list(titulo = "b2) Marcadores de diálisis por código, entre los episodios con revascularización", datos = p3b2),
  list(titulo = "c) Proporción de revascularización sin los episodios dudosos (IC 95% Clopper-Pearson)",
       nota = "reclasif = los dudosos se cuentan como no revascularizados (denominador 18.403); excluidos = se sacan del denominador", datos = p3c)))
escribe("4. Nivel de amputación", list(list(titulo = "Episodios cuyo nivel más proximal es solo 84.13 o 84.14", datos = p4)))
escribe("5. Episodios y personas", list(
  list(titulo = "a) Identificador por año y largo del identificador", datos = p5a),
  list(titulo = "a2) Solapamiento de identificadores entre años consecutivos (entre amputados)", datos = solap),
  list(titulo = "a3) Matriz de solapamiento: % de identificadores del año (columna) ya vistos en el año (fila)", datos = solap_w),
  list(titulo = "b) Personas y episodios por persona, en los tramos con identificador unible", datos = p5b),
  list(titulo = "c) Dentro de cada año calendario", datos = p5c)))
escribe("6. Capacidad hospital", list(
  list(titulo = "a) Revascularizaciones de extremidad inferior con diagnóstico de EAEI, todos los egresos, por hospital y año (65 hospitales)", datos = p6a),
  list(titulo = "b) Distribución por grupo de capacidad", datos = p6b),
  list(titulo = "c) Hospitales sin revascularización en amputados", datos = p6c),
  list(titulo = "c2) Lista", datos = sin_rv_amp[, .(cod_hospital, amputaciones, revasc_eaei_todos_egresos = total_7_anios, revasc_cualquiera_todos_egresos = revasc_cualquiera)]),
  list(titulo = "d) Amputaciones y revascularización en amputados según capacidad (IC 95% Clopper-Pearson)", datos = p6d),
  list(titulo = "e) Variable de complejidad o tipo de establecimiento", datos = p6e)))
escribe("7. Cobertura por Servicio", list(
  list(titulo = "a) REM BS, amputaciones de muslo y pierna (01012365 + 01012387, todas las causas) por Servicio del establecimiento y año",
       nota = "pct_en_hosp_grd = % de las amputaciones REM BS del Servicio hechas en los 65 hospitales GRD; cobertura_grd_sobre_bs_hosp_grd = GRD (84.17 + 84.15) / REM BS en esos mismos hospitales. Servicio del establecimiento, no de residencia.",
       datos = p7a),
  list(titulo = "a2) Nacional: % hecho en los 65 hospitales GRD", datos = nac7),
  list(titulo = "b) Amputaciones mayores en diabéticos en los hospitales GRD excluidos, por Servicio de residencia y año", datos = p7b),
  list(titulo = "b2) Por hospital excluido", datos = p7b_h)))
saveWorkbook(wb, file.path(sal, "Diagnostico_revision_B1.xlsx"), overwrite = TRUE)
fwrite(rbindlist(resumen), file.path(sal, "cifras_resumen_B1.csv"), sep = ";", bom = TRUE)

# ---- Resumen en Markdown (cifras clave, sin interpretación) ---------------------
titulos <- c("1" = "Beneficiarios FONASA (denominador alternativo)", "2" = "Enfermedad arterial e infección registradas",
             "3" = "Especificidad de los códigos de revascularización", "4" = "Amputaciones solo a nivel de tobillo (84.13–84.14)",
             "5" = "Episodios frente a personas", "6" = "Capacidad de revascularización de cada hospital",
             "7" = "Cobertura GRD por Servicio de Salud")
rs <- rbindlist(resumen)
md <- c("# Fase 5-B1: diagnóstico de datos para la revisión por pares",
        "", sprintf("Universo: 18.403 amputaciones mayores en diabéticos (65 hospitales, Servicio de residencia válido), verificado. Generado el %s. Solo descriptivos; detalle y origen de cada cifra en Diagnostico_revision_B1.xlsx.", format(Sys.Date(), "%d-%m-%Y")), "")
for (k in names(titulos)) {
  md <- c(md, sprintf("**%s. %s**", k, titulos[[k]]))
  z <- rs[punto == k]
  md <- c(md, if (nrow(z)) sprintf("- %s: %s", z$cifra, z$valor) else "- Pendiente: archivos de beneficiarios FONASA no recibidos.", "")
}
writeLines(md, file.path(sal, "Resumen_B1.md"))
print(rbindlist(resumen), nrows = 200)
