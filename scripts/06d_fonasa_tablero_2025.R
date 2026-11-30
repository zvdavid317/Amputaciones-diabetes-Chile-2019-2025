# =============================================================================
# 06d_fonasa_tablero_2025.R
# Fase 5-B1, punto 1 — FONASA 2025 desde el tablero público (la base por
# beneficiario de 2025 no se pudo descargar).
# Fuente: FONASA, Datos Abiertos, «Estadísticas Interactivas – Caracterización de
# la Población Beneficiaria, a diciembre de 2025», Tableau Public
# (https://public.tableau.com/views/Beneficiarios_16704273822880/Reporte),
# consultado el 27-11-2026. Valores transcritos del gráfico de sexo filtrando
# cada tramo de edad (fonasa_tablero_2025_transcrito.csv). Total general del
# tablero: 17.132.611. Solo hay desagregación NACIONAL × sexo × quinquenio: no
# permite asignar a Servicio de Salud (2025 entra solo en las cifras nacionales).
# Uso: Rscript 06d_fonasa_tablero_2025.R <carpeta_fonasa>
# Salida: fonasa_agr_2025.csv y fonasa_cab_2025.txt, con el formato de 06b.
# =============================================================================
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages(library(data.table))
d <- commandArgs(trailingOnly = TRUE)[1]
t <- fread(file.path(d, "fonasa_tablero_2025_transcrito.csv"), sep = ";", encoding = "UTF-8")
stopifnot(all(t$hombre + t$mujer + t$sin_info == t$total_tablero))   # control de transcripción
total_tablero <- 17132611
largo <- melt(t[, .(edad_tramo, HOMBRE = hombre, MUJER = mujer, `SIN INFORMACION` = sin_info)],
              id.vars = "edad_tramo", variable.name = "sexo", value.name = "n")
resto <- total_tablero - sum(t$total_tablero)                          # 0–14 años y edad S.I.
out <- rbind(largo[, .(mes = "202512", cod_comuna = "", comuna = "NACIONAL (TABLERO)", servicio_salud = "",
                       sexo = as.character(sexo), edad_tramo, n)],
             data.table(mes = "202512", cod_comuna = "", comuna = "NACIONAL (TABLERO)", servicio_salud = "",
                        sexo = "SIN DESAGREGAR", edad_tramo = "0 a 14 años y S.I.", n = resto))
fwrite(out, file.path(d, "fonasa_agr_2025.csv"), sep = "|")
writeLines("Tablero Tableau FONASA diciembre 2025: nacional × sexo × tramo de edad (transcrito)", file.path(d, "fonasa_cab_2025.txt"))
cat("FONASA 2025 (tablero): ≥ 15 años", format(sum(t$total_tablero), big.mark = ".", decimal.mark = ","), "| total", format(total_tablero, big.mark = ".", decimal.mark = ","), "\n")
