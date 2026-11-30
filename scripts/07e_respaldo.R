# =============================================================================
# 07e_respaldo.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
#           2019–2025 (Rev Chil Endocrinol Diabetes)
# Fase 5-B2 — Respaldo_B2.xlsx, resultados_B2.rds, cifras_texto_B2.csv y
# Resumen_B2.md. Las cifras van a precisión completa en el Excel (sin redondear);
# el texto y el resumen las muestran con coma decimal y punto de miles.
#
# Uso:  Rscript 07e_respaldo.R <carpeta_res> <carpeta_b1_salidas> <carpeta_entrega>
#   carpeta_res:        obj1.rds, obj2.rds, perfil.rds
#   carpeta_b1_salidas: Diagnostico_revision_B1.xlsx (hoja Resumen, se copia)
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(openxlsx) })
args <- commandArgs(trailingOnly = TRUE)
res <- args[1]; b1s <- args[2]; ent <- args[3]
o1 <- readRDS(file.path(res, "obj1.rds")); o2 <- readRDS(file.path(res, "obj2.rds")); pf <- readRDS(file.path(res, "perfil.rds"))
f_n  <- function(x) formatC(round(x), format = "d", big.mark = ".", decimal.mark = ",")
f_d  <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
f_ci <- function(x, li, ls, d = 1) sprintf("%s (IC 95%% %s–%s)", f_d(x, d), f_d(li, d), f_d(ls, d))

# ---- Escritor con registro de celdas ---------------------------------------------------
wb <- createWorkbook()
st_tit <- createStyle(textDecoration = "bold", fontSize = 11)
st_cab <- createStyle(textDecoration = "bold", border = "bottom")
st_nota <- createStyle(textDecoration = "italic", fontColour = "#404040")
fila_act <- list(); registro <- list()
hoja <- function(nombre) { addWorksheet(wb, nombre); fila_act[[nombre]] <<- 1L }
bloque <- function(h, clave, titulo, datos, nota = NULL) {
  r <- fila_act[[h]]
  writeData(wb, h, titulo, startRow = r); addStyle(wb, h, st_tit, rows = r, cols = 1); r <- r + 1L
  if (!is.null(nota)) { writeData(wb, h, nota, startRow = r); addStyle(wb, h, st_nota, rows = r, cols = 1); r <- r + 1L }
  datos <- as.data.frame(datos)
  writeData(wb, h, datos, startRow = r, keepNA = FALSE)
  addStyle(wb, h, st_cab, rows = r, cols = seq_len(ncol(datos)), gridExpand = TRUE)
  registro[[clave]] <<- list(hoja = h, fila_cab = r, columnas = names(datos), datos = datos)
  fila_act[[h]] <<- r + nrow(datos) + 2L
}
celda <- function(clave, i, col) {   # dirección y valor de una celda registrada
  b <- registro[[clave]]; j <- match(col, b$columnas)
  if (is.na(j) || i < 1 || i > nrow(b$datos)) stop("Celda no encontrada: ", clave, " / ", col)
  list(hoja = b$hoja, celda = paste0(int2col(j), b$fila_cab + i), valor = b$datos[[col]][i])
}
fila_de <- function(clave, ...) {   # índice de la fila que cumple las condiciones (columna = valor)
  b <- registro[[clave]]$datos; cond <- list(...); ok <- rep(TRUE, nrow(b))
  for (k in names(cond)) ok <- ok & as.character(b[[k]]) == as.character(cond[[k]])
  w <- which(ok); if (length(w) != 1) stop("Fila no única en ", clave, ": ", paste(names(cond), cond, collapse = ", ")); w
}

# ---- 1b. Cambios por la revisión ----------------------------------------------------------
hoja("1b. Cambios por la revisión")
cambios <- data.table(
  n = 1:7, fecha = "30-11-2026",
  decision = c("Denominador del objetivo 1: beneficiarios FONASA de 15 años o más, con ajuste por edad y sexo (estandarización directa y casos esperados por estandarización indirecta). Reemplaza a los diabéticos estimados (INE × ENS), que dejan de usarse.",
               "FONASA 2025 por Servicio: estructura 2024 (Servicio × sexo × quinquenio) escalada a los totales nacionales 2025 del tablero público por sexo × quinquenio (factor = total nacional 2025 / total nacional 2024). Imputación declarada.",
               "Objetivo 2: resultado principal = revascularización; se estratifica (no se restringe) por EAEI e infección; se agregan la capacidad vascular del hospital (revascularizaciones con EAEI en egresos sin amputación mayor, < 10 o ≥ 10 en 7 años) y la revascularización en los 12 meses previos (2022–2025).",
               "Revascularización: mismos códigos; los 50 episodios con marcador de diálisis y sin EAEI cuentan como sin revascularización; 38.08 se mantiene.",
               "Amputación mayor sin cambios (84.13–84.19; universo 18.403); se informan los 1.102 episodios (6,0%) con nivel más proximal 84.13 o 84.14.",
               "Se elimina el objetivo 3 (estudio de eventos y serie P4): no se corre.",
               "Identificadores: tramos unibles 2019–2020 y 2021–2025."),
  motivo = c("Revisión por pares. B1: el denominador INE × ENS supone igual prevalencia de diabetes por edad en todos los Servicios y no es la población de la red pública; los beneficiarios FONASA sí lo son (cobertura FONASA/INE ≥ 15 años de 78,1% en 2019 a 86,5% en 2025, distinta entre Servicios).",
             "B1: FONASA no publica la base por beneficiario 2025; el tablero público solo trae totales nacionales por sexo y tramo de edad.",
             "Revisión por pares. B1: EAEI registrada en 83,0% e infección en 26,6%; la revascularización difiere entre estratos y entre hospitales según su capacidad; el identificador de 2021–2025 permite buscar egresos previos.",
             "B1: 50 de 1.228 revascularizaciones tienen marcador de diálisis sin EAEI; pueden ser procedimientos de acceso vascular y no revascularizaciones de extremidad.",
             "Revisión por pares: desarticulación de tobillo y amputación transmaleolar (B1: 1.102 episodios) se informan sin cambiar la definición.",
             "Falló la comprobación de tendencias previas del estudio de eventos (2019-S1: razón de tasas 1,10; IC 95% 1,02–1,19, Fase 2), por lo que no permite atribuir el exceso posterior a la caída de la evaluación del pie.",
             "B1: ningún identificador de 2021 aparece en 2020 (solapamiento 0%); entre 2021 y 2025 el solapamiento anual es de 4,2% a 5,7%."))
bloque("1b. Cambios por la revisión", "cambios", "Decisiones del autor tras la revisión por pares (cerradas antes de ver resultados)", cambios)

# ---- 5. Panel ------------------------------------------------------------------------------
hoja("5. Panel")
bloque("5. Panel", "panel", "Panel Servicio de Salud de residencia × año (29 × 7 = 203): casos, beneficiarios y casos esperados",
       o1$panel[, .(servicio_salud, anio, casos, casos_15mas_todos, beneficiarios_15mas, beneficiarios_15mas_hm, esperados, imputado_2025 = imputado,
                    ajustados, residuo_devianza, residuo_pearson)],
       nota = "casos = episodios ≥ 15 años con sexo conocido (entran al modelo); casos_15mas_todos incluye sexo desconocido; beneficiarios_15mas_hm = hombres y mujeres; esperados = Σ beneficiarios por sexo × quinquenio × tasa nacional 2019; imputado_2025 = beneficiarios 2025 escalados desde 2024.")

# ---- 6. Resultados --------------------------------------------------------------------------
h6 <- "6. Resultados"; hoja(h6)
bloque(h6, "1a", "1a) Numerador del objetivo 1", o1$n_numerador)
bloque(h6, "1b", "1b) Tasas nacionales por 100.000 beneficiarios FONASA ≥ 15 años: cruda (IC 95% Poisson exacto) y estandarizada (método directo, estándar FONASA 2019 sexo × quinquenio, IC 95% Fay-Feuer)", o1$tasa_anio)
bloque(h6, "1c", "1c) Tasa semestral (semestre por fecha de alta; persona-años = beneficiarios del año × 0,5)", o1$tasa_semestre)
bloque(h6, "1d_rr", "1d) Modelo binomial negativo: razón de tasas ajustada por edad y sexo de cada año frente a 2019 (IC 95% de Wald)", o1$rr_anio)
bloque(h6, "1d_coef", "1d2) Modelo binomial negativo: todos los coeficientes (escala log)", o1$modelo_coeficientes)
bloque(h6, "1d_tasa19", "1d3) Tasas nacionales 2019 por sexo × quinquenio usadas para los casos esperados", o1$tasa_2019_sexo_quinquenio)
bloque(h6, "1d_fac", "1d4) Imputación FONASA 2025 por Servicio: factor por sexo × quinquenio (total nacional 2025 / 2024)",
       o1$factor_2025, nota = sprintf("Sexo indeterminado o sin información: factor del total nacional ≥ 15 años = %s.", format(o1$factor_2025_otros_sexos, digits = 15)))
bloque(h6, "1e", "1e) Tasa estandarizada por Servicio de Salud de residencia, 2019 y 2025 (IC 95% Fay-Feuer)", o1$por_servicio)
bloque(h6, "1e_res", "1e2) Resumen por Servicio", o1$resumen_servicio)
bloque(h6, "2_ctrl", "2·) Control de las marcas del objetivo 2", o2$control)
bloque(h6, "2a", "2a) Revascularización, estudio vascular sin revascularización y ninguno, por año y total (% e IC 95% Clopper-Pearson; categorías excluyentes; estudio_vasc = cualquier estudio vascular)", o2$a2)
bloque(h6, "2b", "2b) Por estrato de EAEI × infección, 2019–2025", o2$b2)
bloque(h6, "2c_hosp", "2c) Capacidad vascular por hospital (65): revascularizaciones con EAEI en egresos 2019–2025, todas y sin amputación mayor; grupo B2 y grupo B1", o2$capacidad_hospital)
bloque(h6, "2c_cambio", "2c2) Hospitales según grupo B1 (todas las revascularizaciones con EAEI) y grupo B2 (sin amputación mayor)", o2$capacidad_cambio)
bloque(h6, "2c_grupo", "2c3) Revascularización en amputados por grupo de capacidad", o2$capacidad_grupo)
bloque(h6, "2c_res", "2c4) Resumen de capacidad", o2$capacidad_resumen)
bloque(h6, "2c_ver", "2c5) Verificación: revascularizaciones con EAEI por año, relectura B2 frente a B1 (65 hospitales)", o2$capacidad_verificacion)
bloque(h6, "2d_anio", "2d) Ventana de 12 meses previos (amputaciones con ingreso desde el 1-1-2022), por año", o2$d2_anio,
       nota = "prev_revasc = revascularización previa; prev_o_episodio_revasc = previa o en el episodio; algun_vascular = revascularización, arteriografía (88.40–88.49) o eco-Doppler previos o en el episodio.")
bloque(h6, "2d_cap", "2d2) Ventana de 12 meses previos, por grupo de capacidad (2022–2025)", o2$d2_capacidad)
bloque(h6, "2d_ctrl", "2d3) Control de la búsqueda", o2$d2_control)
bloque(h6, "2e_or", "2e) Modelo logístico mixto con capacidad: odds ratios (IC 95% de Wald)", o2$or_con_capacidad)
bloque(h6, "2e_or_sin", "2e2) Mismo modelo sin capacidad (solo para la MOR sin capacidad)", o2$or_sin_capacidad)
bloque(h6, "2e_mor", "2e3) Desviación estándar entre hospitales y MOR (IC 95% por verosimilitud perfilada)", o2$mor)
bloque(h6, "2e_var", "2e4) Varianza entre hospitales explicada por la capacidad", data.table(medida = "Varianza explicada, %", valor = o2$varianza_explicada_pct))
bloque(h6, "2f", "2f) Revascularización en amputados por hospital (61), ordenados de menor a mayor (Figura 3)", o2$por_hospital)
bloque(h6, "2f_glob", "2f2) Proporción global de revascularización", data.table(medida = "Revascularización global, %", valor = o2$proporcion_global))
bloque(h6, "3_perfil", "3a) Perfil por año (pct = n / denominador × 100; en la fila de amputaciones de cualquier nivel, pct = % de mayores)", pf$perfil)
bloque(h6, "3_rep", "3b) Episodios repetidos de una misma persona en el mismo año", pf$repetidos)
bloque(h6, "3_cob", "3c) Cobertura REM BS: % de las amputaciones de muslo y pierna hechas en los 65 hospitales GRD (de la B1, hoja 7)", pf$cobertura_rem_bs)

# ---- 7. Diagnóstico ---------------------------------------------------------------------------
h7 <- "7. Diagnóstico"; hoja(h7)
bloque(h7, "d1", "Objetivo 1: binomial negativa (sobredispersión, residuos, convergencia)", o1$diagnostico)
bloque(h7, "d2_conv", "Objetivo 2: convergencia de los modelos logísticos mixtos", o2$convergencia)
bloque(h7, "d2_sep", "Objetivo 2: separación — eventos por nivel de cada variable", o2$separacion)
bloque(h7, "d2_sep_res", "Objetivo 2: separación — resumen", o2$separacion_resumen)
bloque(h7, "d2_var", "Objetivo 2: varianza entre hospitales (con y sin capacidad)", o2$mor[, .(modelo, sd, sd_li, sd_ls, varianza)])
bloque(h7, "d2_icc", "Objetivo 2: correlación intraclase (escala latente, π²/3)", o2$icc)

# ---- 10. Diagnóstico B1 -------------------------------------------------------------------------
r10 <- read.xlsx(list.files(b1s, "^Diagnostico_revision_B1\\.xlsx$", recursive = TRUE, full.names = TRUE)[1], sheet = "Resumen", colNames = FALSE)
addWorksheet(wb, "10. Diagnóstico B1"); writeData(wb, "10. Diagnóstico B1", r10, colNames = FALSE)
for (h in names(wb)) setColWidths(wb, h, cols = 1:20, widths = "auto")
saveWorkbook(wb, file.path(ent, "Respaldo_B2.xlsx"), overwrite = TRUE)

# ---- cifras_texto_B2.csv ------------------------------------------------------------------------
cifras <- list()
C <- function(seccion, cifra, texto, ...) { refs <- list(...)
  cifras[[length(cifras) + 1]] <<- data.table(seccion = seccion, cifra = cifra, texto = texto,
    hoja = refs[[1]]$hoja, celdas = paste(vapply(refs, `[[`, "", "celda"), collapse = "; "),
    valores_exactos = paste(vapply(refs, function(r) format(r$valor, digits = 15), ""), collapse = "; ")) }
ci3 <- function(clave, i, v = "", d = 1, cols = c("cruda", "cruda_li", "cruda_ls")) {
  a <- lapply(cols, function(cc) celda(clave, i, cc)); list(a = a, txt = f_ci(a[[1]]$valor, a[[2]]$valor, a[[3]]$valor, d)) }
# Objetivo 1
for (k in c("Universo", "15 años o más", "15 años o más y sexo conocido")) {
  i <- fila_de("1a", medida = k); x <- celda("1a", i, "n"); C("Objetivo 1", paste("n:", k), f_n(x$valor), x) }
for (p in c("2019", "2025", "2019–2025")) {
  i <- fila_de("1b", periodo = p)
  r <- ci3("1b", i); do.call(C, c(list("Objetivo 1", sprintf("Tasa cruda %s por 100.000 beneficiarios ≥ 15", p), r$txt), r$a))
  r <- ci3("1b", i, cols = c("estandarizada", "estandarizada_li", "estandarizada_ls"))
  do.call(C, c(list("Objetivo 1", sprintf("Tasa estandarizada %s por 100.000", p), r$txt), r$a))
}
for (y in 2020:2025) { i <- fila_de("1d_rr", anio = y); r <- ci3("1d_rr", i, d = 2, cols = c("rr", "rr_li", "rr_ls"))
  do.call(C, c(list("Objetivo 1", sprintf("Razón de tasas ajustada %d frente a 2019", y), r$txt), r$a)) }
x <- celda("d1", fila_de("d1", medida = "Theta (binomial negativa)"), "valor"); C("Objetivo 1", "Theta del modelo binomial negativo", f_d(x$valor), x)
x <- celda("d1", fila_de("d1", medida = "Chi² de Pearson / gl"), "valor"); C("Objetivo 1", "Chi² de Pearson / gl", f_d(x$valor, 2), x)
x <- celda("1e_res", fila_de("1e_res", medida = "Servicios en que la tasa estandarizada sube (2025 > 2019)"), "valor")
C("Objetivo 1", "Servicios en que sube la tasa estandarizada (de 29)", f_n(x$valor), x)
for (k in c("Tasa estandarizada 2019: mínimo", "Tasa estandarizada 2019: máximo", "Tasa estandarizada 2025: mínimo", "Tasa estandarizada 2025: máximo")) {
  x <- celda("1e_res", fila_de("1e_res", medida = k), "valor"); C("Objetivo 1", paste("Por Servicio,", k), f_d(x$valor), x) }
# Objetivo 2
for (v in c("revasc2", "estudio_sin_revasc", "ninguno2")) {
  i <- fila_de("2a", periodo = "2019–2025", variable = v); r <- ci3("2a", i, cols = c("pct", "li", "ls"))
  do.call(C, c(list("Objetivo 2", sprintf("%s, 2019–2025 (%%)", v), r$txt), r$a))
  rr <- registro[["2a"]]$datos; rr <- rr[rr$variable == v & rr$periodo != "2019–2025", ]
  ii <- c(fila_de("2a", periodo = rr$periodo[which.min(rr$pct)], variable = v), fila_de("2a", periodo = rr$periodo[which.max(rr$pct)], variable = v))
  a <- lapply(ii, function(i) celda("2a", i, "pct"))
  do.call(C, c(list("Objetivo 2", sprintf("%s: rango por año (%%)", v), sprintf("%s–%s", f_d(a[[1]]$valor), f_d(a[[2]]$valor))), a))
}
for (s in c("EAEI sí / infección sí", "EAEI sí / infección no", "EAEI no / infección sí", "EAEI no / infección no")) {
  i <- fila_de("2b", estrato = s, variable = "revasc2"); r <- ci3("2b", i, cols = c("pct", "li", "ls"))
  do.call(C, c(list("Objetivo 2", sprintf("Revascularización, %s (%%)", s), r$txt), r$a)) }
for (k in c("Hospitales < 10", "Hospitales ≥ 10", "Cambian de grupo frente a la B1 (de < 10 a ≥ 10)", "Cambian de grupo frente a la B1 (de ≥ 10 a < 10)")) {
  x <- celda("2c_res", fila_de("2c_res", medida = k), "valor"); C("Objetivo 2", paste("Capacidad:", k), f_n(x$valor), x) }
for (k in c("< 10", "≥ 10")) {
  i <- fila_de("2c_grupo", capacidad = k); r <- ci3("2c_grupo", i, cols = c("pct", "li", "ls"))
  do.call(C, c(list("Objetivo 2", sprintf("Revascularización en amputados, capacidad %s (%%)", k), r$txt), r$a))
  x <- celda("2c_grupo", i, "hospitales_con_amputaciones"); C("Objetivo 2", sprintf("Hospitales con amputaciones, capacidad %s", k), f_n(x$valor), x) }
for (v in c("prev_revasc", "prev_o_episodio_revasc", "algun_vascular")) {
  i <- fila_de("2d_anio", periodo = "2022–2025", variable = v); r <- ci3("2d_anio", i, cols = c("pct", "li", "ls"))
  do.call(C, c(list("Objetivo 2", sprintf("12 meses previos, %s, 2022–2025 (%%)", v), r$txt), r$a))
  for (k in c("< 10", "≥ 10")) { i <- fila_de("2d_cap", capacidad = k, variable = v); r <- ci3("2d_cap", i, cols = c("pct", "li", "ls"))
    do.call(C, c(list("Objetivo 2", sprintf("12 meses previos, %s, capacidad %s (%%)", v, k), r$txt), r$a)) } }
x <- celda("2d_ctrl", fila_de("2d_ctrl", medida = "Amputaciones con ingreso desde el 1-1-2022"), "n"); C("Objetivo 2", "Amputaciones con ingreso desde el 1-1-2022", f_n(x$valor), x)
i <- fila_de("2e_or", termino = "capacidad≥ 10"); r <- ci3("2e_or", i, d = 2, cols = c("or", "or_li", "or_ls"))
do.call(C, c(list("Objetivo 2", "OR de revascularización, capacidad ≥ 10 frente a < 10", r$txt), r$a))
for (mm in c("Con capacidad", "Sin capacidad")) { i <- fila_de("2e_mor", modelo = mm); r <- ci3("2e_mor", i, d = 2, cols = c("mor", "mor_li", "mor_ls"))
  do.call(C, c(list("Objetivo 2", sprintf("MOR %s", tolower(mm)), r$txt), r$a)) }
x <- celda("2e_var", 1, "valor"); C("Objetivo 2", "Varianza entre hospitales explicada por la capacidad (%)", f_d(x$valor), x)
x <- celda("d2_sep_res", fila_de("d2_sep_res", medida = "Hospitales con 0 revascularizaciones (de 61)"), "valor"); C("Objetivo 2", "Hospitales sin revascularización en amputados (de 61)", f_n(x$valor), x)
x <- celda("2f_glob", 1, "valor"); C("Objetivo 2", "Revascularización global (%)", f_d(x$valor), x)
# Perfil y otras cifras
pp <- function(ind, per) fila_de("3_perfil", indicador = ind, periodo = per)
for (per in c("2019", "2025", "2019–2025")) for (ind in c("Hombres", "Ingreso por urgencia", "Fallecidos en el hospital", "Alta a hospitalización domiciliaria",
                                                       "EAEI registrada", "Infección registrada", "Nivel más proximal 84.13 o 84.14")) {
  i <- pp(ind, per); a <- list(celda("3_perfil", i, "n"), celda("3_perfil", i, "pct"))
  do.call(C, c(list("Perfil", sprintf("%s, %s: n (%%)", ind, per), sprintf("%s (%s%%)", f_n(a[[1]]$valor), f_d(a[[2]]$valor))), a)) }
for (per in c("2019", "2025", "2019–2025")) { a <- list(celda("3_perfil", pp("Estadía: mediana", per), "n"), celda("3_perfil", pp("Estadía: percentil 25", per), "n"), celda("3_perfil", pp("Estadía: percentil 75", per), "n"))
  do.call(C, c(list("Perfil", sprintf("Estadía mediana (RIC), %s, días", per), sprintf("%s (%s–%s)", f_n(a[[1]]$valor), f_n(a[[2]]$valor), f_n(a[[3]]$valor))), a)) }
rp <- registro[["3_rep"]]$datos; a <- list(celda("3_rep", which.min(rp$pct), "pct"), celda("3_rep", which.max(rp$pct), "pct"))
do.call(C, c(list("Otras cifras", "Episodios repetidos de una misma persona en el mismo año: rango (%)", sprintf("%s–%s", f_d(a[[1]]$valor), f_d(a[[2]]$valor))), a))
for (k in registro[["3_cob"]]$datos$medida) { x <- celda("3_cob", fila_de("3_cob", medida = k), "pct"); C("Otras cifras", paste("Cobertura REM BS,", k, "(%)"), f_d(x$valor), x) }
cifras <- rbindlist(cifras)
fwrite(cifras, file.path(ent, "cifras_texto_B2.csv"), sep = ";", bom = TRUE)

# ---- resultados_B2.rds y Resumen_B2.md ----------------------------------------------------------
saveRDS(list(objetivo1 = o1, objetivo2 = o2, perfil = pf, cambios = cambios, cifras_texto = cifras), file.path(ent, "resultados_B2.rds"))
md <- c("# Fase 5-B2: reanálisis tras la revisión por pares — cifras", "",
        sprintf("Generado el %s. Solo cifras; cada una con su hoja y celda de Respaldo_B2.xlsx en cifras_texto_B2.csv.", format(Sys.Date(), "%d-%m-%Y")), "")
for (s in unique(cifras$seccion)) {
  md <- c(md, sprintf("**%s**", s))
  md <- c(md, cifras[seccion == s, sprintf("- %s: %s (%s, %s)", cifra, texto, hoja, celdas)], "")
}
writeLines(md, file.path(ent, "Resumen_B2.md"), useBytes = TRUE)
cat("Respaldo listo:", nrow(cifras), "cifras registradas\n")
