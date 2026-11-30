#!/usr/bin/env bash
# 00_instalar.sh — Instala R y los paquetes del proyecto desde los binarios de Ubuntu (apt).
# CRAN y Posit Package Manager no son accesibles desde el entorno; por eso se usa apt.
set -e
export DEBIAN_FRONTEND=noninteractive
sudo -E apt-get update -qq
sudo -E apt-get install -y -qq --no-install-recommends \
  r-base-core r-recommended \
  r-cran-data.table r-cran-mass r-cran-lme4 r-cran-sandwich r-cran-lmtest \
  r-cran-ggplot2 r-cran-flextable r-cran-officer r-cran-readxl r-cran-openxlsx \
  python3 python3-openpyxl python3-docx
Rscript -e 'pk <- c("data.table","MASS","lme4","sandwich","lmtest","ggplot2","flextable","officer","readxl","openxlsx"); ok <- sapply(pk, requireNamespace, quietly=TRUE); print(ok); cat(R.version.string, "\n"); stopifnot(all(ok))'
