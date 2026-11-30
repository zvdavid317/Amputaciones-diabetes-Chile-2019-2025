# =============================================================================
# 01_construir_bases.R
# Proyecto: Amputaciones mayores en personas con diabetes, red pública chilena
#           2019–2025 (Rev Chil Endocrinol Diabetes)
# Fase 1, versión para el repositorio: un solo script que construye, desde los
# archivos originales, las bases que usan los scripts 06 y 07.
# Reúne la lógica de los scripts originales de la Fase 1 (24-11-2026):
# 01a_grd_extraer.R, 01b_denominador.R, 01e_rem_bs.R y las secciones 2 (base de
# episodios) y 4 (diagrama de flujo) de 01f_bases_analiticas.R. No incluye la
# serie P del REM (P4), que solo usaba el objetivo 3, eliminado en la Fase 5-B2.
#
# Se corre por pasos (01_ejecutar.sh los llama en orden, un año a la vez):
#   Rscript 01_construir_bases.R grd   <año> <GRD_año.txt en UTF-8> <bases>
#       → grd_ep_<año>.rds (episodios con amputación 84.10–84.19, todas las causas),
#         grd_agr_<año>.rds (egresos por hospital × Servicio de residencia × semestre),
#         grd_com_<año>.rds (relación comuna–Servicio; años con COMUNA)
#   Rscript 01_construir_bases.R ine   <xlsx proyecciones INE por comuna> <bases>
#       → comuna_servicio.rds, denominador_servicio_anio.rds (INE × ENS; solo lo usa
#         06c para comparar con la tasa anterior)
#   Rscript 01_construir_bases.R rembs <año> <SerieBS_año.txt|csv en UTF-8> <diccionario SBS> <bases>
#       → rem_bs_<año>.rds (amputaciones del REM BS por establecimiento y código)
#   Rscript 01_construir_bases.R final <bases> <salidas>
#       → episodios_amputacion_2019_2025.rds, flujo_seleccion.csv
#
# Definiciones (documento de contexto):
#   diabetes          CIE-10 E10–E14 en cualquiera de los 35 diagnósticos
#   amputación mayor  CIE-9-MC 84.13–84.19 en cualquiera de los 30 procedimientos
#   amputación menor  84.11–84.12; sin especificar 84.10
#   hospitales        los 65 presentes en los siete años (2019–2025)
#   Servicio          de residencia (SERVICIO_SALUD), válido = uno de los 29
#   semestre          según la fecha de alta
#   edad              2019–2024: a la fecha de ingreso desde FECHA_NACIMIENTO (si el
#                     ingreso es DESCONOCIDO, a la fecha de alta); 2025: TRAMO_EDAD
#   severidad         IR_29301_SEVERIDAD como entero («DESCONOCIDO» → NA)
# Armonizaciones: la codificación (UTF-16 en 2022–2023, Latin-1 en 2024) la lleva a
# UTF-8 01_ejecutar.sh; las fechas se leen según la forma de cada valor
# (aaaa-mm-dd o dd-mm-aaaa, también mezcladas en 2023); la fila de 2022 con un
# separador de más se recorta al número de columnas de la cabecera.
# =============================================================================

invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))   # acentos y Ñ correctos
suppressPackageStartupMessages(library(data.table))
args <- commandArgs(trailingOnly = TRUE)
paso <- args[1]
anios <- 2019:2025
invalidos <- c("DESCONOCIDO", "IGNORADO", "NO APLICA")

# =============================================================================
# Paso «grd»: extracción y reducción de una base GRD anual
# =============================================================================
paso_grd <- function(anio, ruta, salida) {
  dir.create(salida, showWarnings = FALSE, recursive = TRUE)
  # ---- Columnas disponibles y selección
  cab <- names(fread(ruta, sep = "|", nrows = 0, encoding = "UTF-8"))
  cab <- sub("^\uFEFF", "", cab)                 # quita BOM si existe (2025)
  col_dx   <- paste0("DIAGNOSTICO", 1:35)
  col_px   <- paste0("PROCEDIMIENTO", 1:30)
  col_id   <- intersect(c("CIP_ENCRIPTADO", "ID_BENEFICIARIO"), cab)[1]
  col_edad <- intersect(c("FECHA_NACIMIENTO", "TRAMO_EDAD"), cab)
  col_base <- c("COD_HOSPITAL", col_id, "SEXO", col_edad,
                intersect(c("PROVINCIA", "COMUNA"), cab),
                "SERVICIO_SALUD", "TIPO_INGRESO", "FECHA_INGRESO", "FECHAALTA",
                "TIPOALTA", "IR_29301_COD_GRD", "IR_29301_SEVERIDAD")
  faltan <- setdiff(c(col_base, col_dx, col_px), cab)
  if (length(faltan)) stop("Columnas ausentes: ", paste(faltan, collapse = ", "))

  # Filas con campos de más (separador «|» sobrante): se recortan al número de
  # columnas de la cabecera. En GRD 2022 hay una sola fila así; el campo extra
  # está después de la columna 123, por lo que códigos, fechas y Servicio quedan
  # en su posición correcta.
  n_cab <- length(cab)
  n_malas <- as.integer(system(sprintf("awk -F'|' 'NF>%d{c++} END{print c+0}' '%s'", n_cab, ruta), intern = TRUE))
  if (n_malas > 0) {
    tmp <- tempfile(fileext = ".txt")
    system(sprintf("awk -F'|' -v OFS='|' 'NF>%d{NF=%d}1' '%s' > '%s'", n_cab, n_cab, ruta, tmp))
    ruta <- tmp
  }
  cat("Filas con campos de más, recortadas:", n_malas, "\n")
  dt <- fread(ruta, sep = "|", select = c(col_base, col_dx, col_px), colClasses = "character",
              encoding = "UTF-8", na.strings = "", showProgress = FALSE)
  names(dt) <- sub("^\uFEFF", "", names(dt))
  n_leidos <- nrow(dt)
  for (v in c(col_dx, col_px)) set(dt, j = v, value = trimws(dt[[v]]))

  # ---- Fechas: el formato se reconoce por la forma de cada valor (en 2023 la
  # fecha de nacimiento viene aaaa-mm-dd y las de ingreso y alta dd-mm-aaaa;
  # «DESCONOCIDO» queda NA)
  lee_fecha <- function(x) {
    x <- substr(trimws(x), 1, 10)
    f <- as.IDate(rep(NA_character_, length(x)))
    i <- !is.na(x) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x); f[i] <- as.IDate(x[i], format = "%Y-%m-%d")
    i <- !is.na(x) & grepl("^[0-9]{2}-[0-9]{2}-[0-9]{4}$", x); f[i] <- as.IDate(x[i], format = "%d-%m-%Y")
    i <- !is.na(x) & grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", x); f[i] <- as.IDate(x[i], format = "%d/%m/%Y")
    f
  }
  dt[, fecha_ingreso := lee_fecha(FECHA_INGRESO)]
  dt[, fecha_alta    := lee_fecha(FECHAALTA)]
  dt[, semestre := fifelse(month(fecha_alta) <= 6, 1L, 2L)]
  set(dt, j = "anio", value = anio)   # año del archivo (año de alta)

  # ---- Banderas a nivel de episodio
  dx3 <- function(v) substr(dt[[v]], 1, 3)
  dt[, diabetes := FALSE][, covid := FALSE]
  for (v in col_dx) {
    d3 <- dx3(v)
    dt[d3 %chin% c("E10", "E11", "E12", "E13", "E14"), diabetes := TRUE]
    dt[substr(get(v), 1, 5) %chin% c("U07.1", "U07.2") | d3 %chin% c("U071", "U072"), covid := TRUE]
  }
  norm_px <- function(x) {   # normaliza un código de procedimiento a la forma «84.15»
    x <- gsub("[^0-9.]", "", x)
    x[!is.na(x) & x == ""] <- NA_character_
    sinpunto <- !is.na(x) & !grepl(".", x, fixed = TRUE) & nchar(x) >= 3
    x[sinpunto] <- paste0(substr(x[sinpunto], 1, 2), ".", substring(x[sinpunto], 3))
    x
  }
  for (v in col_px) set(dt, j = v, value = norm_px(dt[[v]]))
  cod_mayor  <- sprintf("84.%d", 13:19)
  cod_menor  <- c("84.11", "84.12")
  cod_nos    <- "84.10"
  cod_revasc <- c("39.50", "39.90", "00.55", "39.29", "38.18", "39.25", "38.08")
  cod_arteri <- c("88.40", "88.41", "88.42", "88.43", "88.44", "88.47", "88.48", "88.49")
  cod_dopp   <- "88.77"
  dt[, `:=`(amp_mayor = FALSE, amp_menor = FALSE, amp_nos = FALSE, revasc = FALSE, arteriografia = FALSE, doppler = FALSE)]
  for (v in col_px) {
    p <- dt[[v]]
    dt[p %chin% cod_mayor,  amp_mayor := TRUE]
    dt[p %chin% cod_menor,  amp_menor := TRUE]
    dt[p %chin% cod_nos,    amp_nos := TRUE]
    dt[p %chin% cod_revasc, revasc := TRUE]
    dt[p %chin% cod_arteri, arteriografia := TRUE]
    dt[p %chin% cod_dopp,   doppler := TRUE]
  }
  dt[, estudio_vasc := arteriografia | doppler]

  # ---- grd_agr: hospital × Servicio de residencia × semestre
  agr <- dt[, .(egresos = .N, egresos_dm = sum(diabetes), egresos_covid = sum(covid),
                amp_mayor = sum(amp_mayor), amp_mayor_dm = sum(amp_mayor & diabetes)),
            by = .(anio, cod_hospital = COD_HOSPITAL, servicio_salud = SERVICIO_SALUD, semestre)]
  saveRDS(agr, file.path(salida, sprintf("grd_agr_%d.rds", anio)))

  # ---- grd_com: relación comuna–Servicio (años con COMUNA)
  if ("COMUNA" %in% names(dt)) {
    com <- dt[, .N, by = .(anio, provincia = PROVINCIA, comuna = COMUNA, servicio_salud = SERVICIO_SALUD)]
    saveRDS(com, file.path(salida, sprintf("grd_com_%d.rds", anio)))
  }

  # ---- grd_ep: episodios con amputación de extremidad inferior (84.10–84.19)
  ep <- dt[amp_mayor | amp_menor | amp_nos]
  pega <- function(d, cols) apply(d[, ..cols], 1, function(z) paste(z[!is.na(z)], collapse = ";"))
  ep[, dx_todos := pega(ep, col_dx)]
  ep[, px_todos := pega(ep, col_px)]
  ep[, dm_tipo := {
    m <- regmatches(dx_todos, regexpr("E1[0-4]", dx_todos)); r <- rep(NA_character_, .N)
    r[grepl("E1[0-4]", dx_todos)] <- m; r }]
  ep[, nivel_mayor := {   # nivel más proximal: el código más alto de 84.13–84.19
    r <- rep(NA_character_, .N)
    for (cc in cod_mayor) r[grepl(cc, px_todos, fixed = TRUE)] <- cc
    r }]
  if ("FECHA_NACIMIENTO" %in% names(ep)) {
    ep[, fecha_nac := lee_fecha(FECHA_NACIMIENTO)]
    # Edad a la fecha de ingreso; si el ingreso es DESCONOCIDO (2024), a la de alta
    ep[, fecha_ref := fifelse(is.na(fecha_ingreso), fecha_alta, fecha_ingreso)]
    ep[, edad := as.integer(floor(as.numeric(fecha_ref - fecha_nac) / 365.25))]
    ep[, tramo_edad := fifelse(is.na(edad), NA_character_,
                               sprintf("%d-%d", pmin(edad %/% 5 * 5, 80), pmin(edad %/% 5 * 5, 80) + 4))]
    ep[edad >= 80, tramo_edad := "80+"]
  } else {
    ep[, edad := NA_integer_]
    ep[, tramo_edad := TRAMO_EDAD]
  }
  ep_out <- ep[, .(
    anio, cod_hospital = COD_HOSPITAL, id_paciente = get(col_id),
    sexo = SEXO, edad, tramo_edad,
    comuna = if ("COMUNA" %in% names(ep)) COMUNA else NA_character_,
    servicio_salud = SERVICIO_SALUD, tipo_ingreso = TIPO_INGRESO,
    fecha_ingreso, fecha_alta, semestre,
    estadia = as.integer(fecha_alta - fecha_ingreso),
    tipo_alta = TIPOALTA, grd = IR_29301_COD_GRD,
    severidad = suppressWarnings(as.integer(IR_29301_SEVERIDAD)),   # «DESCONOCIDO» → NA
    diag1 = DIAGNOSTICO1, diabetes, dm_tipo, covid,
    amp_mayor, amp_menor, amp_nos, nivel_mayor,
    revasc, arteriografia, doppler, estudio_vasc,
    dx_todos, px_todos)]
  saveRDS(ep_out, file.path(salida, sprintf("grd_ep_%d.rds", anio)))
  cat(sprintf("Año %d | filas leídas %d | hospitales %d | amputaciones (cualquiera) %d | mayores %d | mayores en diabéticos %d | fechas de alta sin leer %d\n",
              anio, n_leidos, uniqueN(dt$COD_HOSPITAL), nrow(ep_out), sum(ep_out$amp_mayor),
              sum(ep_out$amp_mayor & ep_out$diabetes), sum(is.na(dt$fecha_alta))))
}

# =============================================================================
# Paso «ine»: relación comuna–Servicio y denominador INE × ENS (solo para 06c)
# =============================================================================
paso_ine <- function(f_ine, bases) {
  suppressPackageStartupMessages(library(readxl))
  norm <- function(x) {   # mayúsculas, sin tildes, sin signos
    x <- toupper(trimws(x)); x <- chartr("ÁÉÍÓÚÜÑ", "AEIOUUN", x)
    x <- gsub("[^A-Z ]", " ", x); gsub(" +", " ", trimws(x))
  }
  # Relación comuna–Servicio: el Servicio que concentra la mayor parte de los
  # egresos de cada comuna en GRD 2019–2020
  com <- rbindlist(lapply(c(2019, 2020), function(y) readRDS(file.path(bases, sprintf("grd_com_%d.rds", y)))))
  com <- com[!servicio_salud %chin% invalidos & !comuna %chin% invalidos & !is.na(comuna)]
  cs  <- com[, .(n = sum(N)), by = .(comuna, servicio_salud)]
  cs[, prop := n / sum(n), by = comuna]
  map <- cs[order(-n), .SD[1], by = comuna][, .(comuna_grd = comuna, servicio_salud, prop_modal = prop)]
  map[, clave := norm(comuna_grd)]
  # Población INE (estimaciones y proyecciones base 2017) ≥ 15 años por comuna, grupo y año
  ine <- as.data.table(read_excel(f_ine))
  setnames(ine, c("Comuna", "Nombre Comuna", "Grupo edad"), c("cod_comuna", "comuna_ine", "grupo"))
  ine <- melt(ine[, c("cod_comuna", "comuna_ine", "grupo", paste("Poblacion", anios)), with = FALSE],
              id.vars = c("cod_comuna", "comuna_ine", "grupo"), variable.name = "anio", value.name = "poblacion")
  ine[, anio := as.integer(sub("Poblacion ", "", anio))]
  ine[, edad_inf := as.integer(regmatches(grupo, regexpr("[0-9]+", grupo)))]
  ine[, grupo_ens := fcase(edad_inf >= 65, "65+", edad_inf >= 45, "45-64", edad_inf >= 25, "25-44",
                           edad_inf >= 15, "15-24", default = NA_character_)]
  ine <- ine[!is.na(grupo_ens), .(poblacion = sum(poblacion)), by = .(cod_comuna, comuna_ine, anio, grupo_ens)]
  ine[, clave := norm(comuna_ine)]
  equiv <- c("AYSEN" = "AISEN", "TREHUACO" = "TREGUACO", "PAIGUANO" = "PAIHUANO",
             "LLAILLAY" = "LLAY LLAY", "LLAY LLAY" = "LLAILLAY",
             "MARCHIHUE" = "MARCHIGUE", "COYHAIQUE" = "COIHAIQUE", "CONCON" = "CON CON",
             "CABO DE HORNOS" = "CABO DE HORNOS NAVARINO", "TILTIL" = "TIL TIL", "OHIGGINS" = "O HIGGINS")
  sin_par <- setdiff(unique(ine$clave), map$clave)
  for (k in sin_par) if (k %in% names(equiv) && equiv[[k]] %in% map$clave) ine[clave == k, clave := equiv[[k]]]
  sin_par <- setdiff(unique(ine$clave), map$clave)
  if (length(sin_par)) { print(sin_par); stop("Comunas INE sin par en GRD: completar la tabla de equivalencias.") }
  ine <- merge(ine, map[, .(clave, servicio_salud, prop_modal)], by = "clave")
  saveRDS(unique(ine[, .(cod_comuna, comuna_ine, servicio_salud, prop_modal)]), file.path(bases, "comuna_servicio.rds"))
  # Diabéticos estimados = población × prevalencia ENS 2016–17 por grupo de edad
  prev <- data.table(grupo_ens = c("15-24", "25-44", "45-64", "65+"), prev_dm = c(0.018, 0.063, 0.183, 0.306))
  ine <- merge(ine, prev, by = "grupo_ens")
  ine[, diab_est := poblacion * prev_dm]
  den <- ine[, .(pob_15mas = sum(poblacion), diab_est = sum(diab_est)), by = .(servicio_salud, anio)]
  den_edad <- dcast(ine[, .(pob = sum(poblacion)), by = .(servicio_salud, anio, grupo_ens)],
                    servicio_salud + anio ~ paste0("pob_", gsub("[-+]", "_", grupo_ens)), value.var = "pob")
  den <- merge(den, den_edad, by = c("servicio_salud", "anio"))
  saveRDS(den, file.path(bases, "denominador_servicio_anio.rds"))
  cat("Comunas INE:", uniqueN(ine$cod_comuna), "| Servicios:", uniqueN(den$servicio_salud), "\n")
}

# =============================================================================
# Paso «rembs»: amputaciones del REM serie BS (validación de cobertura)
# =============================================================================
paso_rembs <- function(anio, f_txt, f_dic, salida) {
  suppressPackageStartupMessages(library(readxl))
  codigos <- c("01012365" = "muslo", "01012387" = "pierna", "01012347" = "desart_cadera",
               "01012374" = "desart_rodilla", "01012396" = "desart_tobillo",
               "01012408" = "transmetatarsiana",
               "01012428" = "pd_amputaciones", "01012429" = "pd_ortejos", "01012430" = "pd_pie")
  # Control: descripción de los códigos en la hoja B del diccionario del año
  hojas <- excel_sheets(f_dic); hoja <- hojas[toupper(hojas) == "B"]
  if (length(hoja) == 1) {
    dic <- as.data.table(read_excel(f_dic, sheet = hoja, col_names = FALSE, col_types = "text", .name_repair = "minimal"))
    setnames(dic, paste0("c", seq_len(ncol(dic))))
    hit <- dic[c1 %chin% names(codigos)]
    desc <- apply(hit, 1, function(r) { r <- r[!is.na(r)]; r[which.max(nchar(r))] })
    cat(sprintf("Diccionario BS %d:\n", anio)); print(data.table(codigo = hit$c1, desc = substr(desc, 1, 60)))
  } else cat("ATENCIÓN: sin hoja B en el diccionario\n")
  bs <- fread(f_txt, sep = ";", select = c("Mes", "IdServicio", "IdEstablecimiento", "CodigoPrestacion", "Col01"),
              colClasses = list(character = c("IdEstablecimiento", "CodigoPrestacion")), showProgress = FALSE)
  bs[, CodigoPrestacion := sprintf("%08s", CodigoPrestacion)]
  bs[, CodigoPrestacion := gsub(" ", "0", CodigoPrestacion)]
  bs <- bs[CodigoPrestacion %chin% names(codigos)]
  bs <- bs[, .(valor = sum(as.numeric(Col01), na.rm = TRUE), meses = uniqueN(Mes)),
           by = .(id_servicio = IdServicio, id_establecimiento = IdEstablecimiento, codigo = CodigoPrestacion)]
  bs[, `:=`(anio = anio, variable = codigos[codigo])]
  saveRDS(bs, file.path(salida, sprintf("rem_bs_%d.rds", anio)))
  print(bs[, .(establecimientos = uniqueN(id_establecimiento), total = sum(valor)), by = .(codigo, variable)])
}

# =============================================================================
# Paso «final»: base de episodios y diagrama de flujo
# =============================================================================
paso_final <- function(bases, sal) {
  dir.create(sal, showWarnings = FALSE, recursive = TRUE)
  lee <- function(patron) rbindlist(lapply(anios, function(y) readRDS(file.path(bases, sprintf(patron, y)))), fill = TRUE)
  ep  <- lee("grd_ep_%d.rds")
  agr <- lee("grd_agr_%d.rds")
  den <- readRDS(file.path(bases, "denominador_servicio_anio.rds"))
  servicios <- sort(unique(den$servicio_salud))   # 29 Servicios válidos (los de la relación comuna–Servicio)
  stopifnot(length(servicios) == 29)
  # Control: son los Servicios de residencia del GRD sin DESCONOCIDO, IGNORADO ni NO APLICA
  serv_grd <- sort(setdiff(unique(agr$servicio_salud), c(invalidos, NA)))
  if (!identical(serv_grd, servicios)) { print(setdiff(serv_grd, servicios)); stop("Servicios válidos distintos entre GRD e INE") }
  hosp_comunes <- Reduce(intersect, split(agr$cod_hospital, agr$anio))
  cat("Hospitales presentes en los 7 años:", length(hosp_comunes), "\n")
  stopifnot(length(hosp_comunes) == 65)

  # ---- Base de episodios (sección 2 de 01f)
  ep[, hosp_comun := cod_hospital %chin% hosp_comunes]
  ep[, servicio_valido := servicio_salud %chin% servicios]
  ep[, incluido := amp_mayor & diabetes & hosp_comun & servicio_valido]
  ep[, solo_nos := amp_nos & !amp_mayor & !amp_menor]
  li <- as.integer(sub("^\\[?\\s*([0-9]+).*$", "\\1", ep$tramo_edad))   # 2025 trae solo tramos
  ep[, tramo5 := fifelse(is.na(li), NA_character_, fifelse(li >= 80, "80+", sprintf("%d-%d", li, li + 4)))]
  ep[, grupo_edad := fcase(li >= 75, "75+", li >= 65, "65-74", li >= 45, "45-64", !is.na(li), "<45", default = NA_character_)]
  ep[, periodo := sprintf("%d-S%d", anio, semestre)]
  ep[, t := (anio - 2019L) * 2L + semestre]
  ep[, fallecido := tipo_alta == "FALLECIDO"]
  ep[, urgencia := tipo_ingreso == "URGENCIA"]
  ep[, hombre := sexo == "HOMBRE"]
  ep[, categoria_vascular := fcase(revasc, "Revascularización", estudio_vasc, "Solo estudio vascular", default = "Ninguno")]
  setcolorder(ep, c("anio", "semestre", "periodo", "t", "cod_hospital", "hosp_comun", "id_paciente", "sexo", "hombre",
                    "edad", "tramo_edad", "tramo5", "grupo_edad", "comuna", "servicio_salud", "servicio_valido", "incluido"))
  saveRDS(ep, file.path(sal, "episodios_amputacion_2019_2025.rds"))
  cat("Episodios incluidos:", sum(ep$incluido), "\n")

  # ---- Diagrama de flujo (sección 4 de 01f)
  flujo <- agr[, .(egresos_totales = sum(egresos), hospitales = uniqueN(cod_hospital),
                   hospitales_nuevos = uniqueN(cod_hospital[!cod_hospital %chin% hosp_comunes]),
                   egresos_hosp_nuevos = sum(egresos[!cod_hospital %chin% hosp_comunes]),
                   egresos_65_hosp = sum(egresos[cod_hospital %chin% hosp_comunes]),
                   egresos_diabetes_65 = sum(egresos_dm[cod_hospital %chin% hosp_comunes])), by = anio]
  flujo <- merge(flujo, ep[, .(
    amp_mayor_todas_65 = sum(amp_mayor & hosp_comun),
    amp_mayor_dm_65 = sum(amp_mayor & diabetes & hosp_comun),
    amp_mayor_dm_hosp_nuevos = sum(amp_mayor & diabetes & !hosp_comun),
    excl_servicio_no_valido = sum(amp_mayor & diabetes & hosp_comun & !servicio_valido),
    incluidas = sum(incluido),
    info_solo_84_10_dm_65 = sum(solo_nos & diabetes & hosp_comun),
    info_amp_menor_dm_65 = sum(amp_menor & !amp_mayor & diabetes & hosp_comun)), by = anio], by = "anio")
  setorder(flujo, anio)
  fwrite(flujo, file.path(sal, "flujo_seleccion.csv"), sep = ";", bom = TRUE)
  print(flujo)
}

switch(paso,
  grd   = paso_grd(as.integer(args[2]), args[3], args[4]),
  ine   = paso_ine(args[2], args[3]),
  rembs = paso_rembs(as.integer(args[2]), args[3], args[4], args[5]),
  final = paso_final(args[2], args[3]),
  stop("Paso desconocido: use grd, ine, rembs o final"))
