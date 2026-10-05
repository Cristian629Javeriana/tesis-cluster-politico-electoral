if (require(pacman) == FALSE) {install.packages("pacman"); library(pacman)}
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "Spanish_Colombia.utf8"))

# Librería local del proyecto; versiones registradas por el ejecutor maestro.
dir.create("00_setup/library", recursive = TRUE, showWarnings = FALSE)
.libPaths(c(normalizePath("00_setup/library"), .libPaths()))
options(repos = c(CRAN = "https://cloud.r-project.org"), scipen = 999)
pacman::p_load(data.table, dplyr, tidyr, purrr, tibble, stringr, stringi, readxl, rio, janitor, lubridate, sf, ggplot2, ggrepel, factoextra, patchwork, scales, psych, cluster, fpc, NbClust, clValid, dunn.test)
data.table::setDTthreads(4)
select <- dplyr::select
`%no%` <- purrr::negate(`%in%`)
order <- base::order
