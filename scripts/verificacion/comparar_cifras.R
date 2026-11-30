# =============================================================================
# comparar_cifras.R — Punto 5: compara las cifras de la B1, B2 y B2b obtenidas
# sobre la Fase 1 reconstruida con las entregadas.
# Uso: Rscript comparar_cifras.R <raiz_proyecto> <carpeta_verificacion> <informe.md>
# =============================================================================
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
suppressPackageStartupMessages({ library(data.table); library(openxlsx) })
a <- commandArgs(trailingOnly = TRUE); R <- a[1]; V <- a[2]; inf <- a[3]
out <- c("", "## 5. Scripts 06 y 07 sobre las bases reconstruidas", "")
cmp_cifras <- function(f_ori, f_nue, etq) {
  o <- fread(f_ori, encoding = "UTF-8"); n <- fread(f_nue, encoding = "UTF-8")
  m <- merge(o, n, by = c("seccion", "cifra"), all = TRUE, suffixes = c("_ori", "_nue"))
  dif <- m[is.na(texto_ori) | is.na(texto_nue) | texto_ori != texto_nue | valores_exactos_ori != valores_exactos_nue | celdas_ori != celdas_nue]
  c(sprintf("- %s: %d cifras en la entrega, %d en la nueva corrida; texto, celdas y valores exactos distintos en %d.",
            etq, nrow(o), nrow(n), nrow(dif)),
    if (nrow(dif)) sprintf("  - %s / %s: %s → %s", dif$seccion, dif$cifra, dif$texto_ori, dif$texto_nue) else NULL)
}
out <- c(out, cmp_cifras(file.path(R, "b2b/entrega/cifras_texto_B2.csv"), file.path(V, "entrega_b2b/cifras_texto_B2.csv"),
                         "cifras_texto_B2.csv vigente (B2 + B2b)"),
         cmp_cifras(file.path(R, "b2/entrega/cifras_texto_B2.csv"), file.path(V, "entrega/cifras_texto_B2.csv"),
                    "cifras_texto_B2.csv de la B2 (antes de la corrección B2b)"))
# B1: Resumen_B1.md y cifras_resumen_B1.csv
r1o <- readLines(file.path(R, "b1/salidas/Resumen_B1.md")); r1n <- readLines(file.path(V, "b1sal/Resumen_B1.md"))
r1o <- r1o[!grepl("^Generado|^Fecha|[0-9]{2}-[0-9]{2}-[0-9]{4}", r1o)]; r1n <- r1n[!grepl("^Generado|^Fecha|[0-9]{2}-[0-9]{2}-[0-9]{4}", r1n)]
out <- c(out, sprintf("- Resumen_B1.md (sin las líneas con fecha): %s.", if (identical(r1o, r1n)) "idéntico" else sprintf("%d líneas distintas", length(setdiff(r1n, r1o)))))
c1o <- fread(file.path(R, "b1/salidas/cifras_resumen_B1.csv")); c1n <- fread(file.path(V, "b1sal/cifras_resumen_B1.csv"))
out <- c(out, sprintf("- cifras_resumen_B1.csv: %s.", if (isTRUE(all.equal(c1o, c1n, check.attributes = FALSE))) "idéntico" else "**distinto**"))
# Resultados completos de la B2 (objetos R), a precisión completa
ro <- readRDS(file.path(R, "b2b/entrega/resultados_B2.rds")); rn <- readRDS(file.path(V, "entrega_b2b/resultados_B2.rds"))
partes <- c("objetivo1", "objetivo2", "perfil", "b2b")
for (p in partes) {
  ae <- all.equal(ro[[p]], rn[[p]], check.attributes = FALSE)
  out <- c(out, sprintf("- resultados_B2.rds, elemento «%s»: %s.", p, if (isTRUE(ae)) "idéntico a precisión completa" else paste("diferencias:", paste(head(ae, 5), collapse = "; "))))
}
cat(out, sep = "\n"); write(out, inf, append = TRUE)
