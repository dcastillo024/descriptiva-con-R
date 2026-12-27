suppressWarnings(try(Sys.setlocale("LC_CTYPE", "C.UTF-8"), silent = TRUE))
options(encoding = "UTF-8", OutDec = ".", digits = 5)
suppressPackageStartupMessages({ library(knitr); library(datasets) })
knitr::opts_chunk$set(
  echo = TRUE, message = FALSE, warning = FALSE,
  comment = "#>", collapse = TRUE,
  fig.width = 6.5, fig.height = 4, dpi = 144,
  out.width = "100%", dev = "png", dev.args = list(type = "cairo")
)
# Funciones auxiliares del libro (formato, paleta, lectura del registro, etc.)
source("R/funciones.R")
