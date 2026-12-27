# Capítulo 3 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
ent <- table(floor(nf$Nota))
n69 <- ent["69"]; n70 <- ent["70"]; n68 <- ent["68"]; n71 <- ent["71"]
lat <- round(rlnorm(40, log(180), 0.35))

v <- as.character(66:72)
knitr::kable(data.frame(Nota = v, Frecuencia = format(as.numeric(ent[v]), big.mark = " ")),
             align = c("c", "r"), caption = "Tabla 3.1. Número de notas finales del registro con cada valor entero entre 66 y 72 (las notas con decimales se cuentan en el entero inferior).")

reg <- cargar_registro()                       # registro con la depuración del capítulo 2
f_i <- sort(table(reg$EstadoNota), decreasing = TRUE)
h_i <- prop.table(f_i)
h_i <- h_i[f_i >= 5]; f_i <- f_i[f_i >= 5]      # se omiten los estados con menos de 5 notas
data.frame(estado = names(f_i), f = as.vector(f_i), porcentaje = round(100 * as.vector(h_i), 2))

nf <- notas_finales(reg)
d  <- nf$Descripción_Nivel
nf$nivel <- ifelse(grepl("^T[eé]cnico", d, ignore.case = TRUE), "Técnico",
            ifelse(grepl("^Bachiller", d), "Bachillerato",
            ifelse(grepl("^Licenciatura", d), "Licenciatura",
            ifelse(grepl("^Maestr", d, ignore.case = TRUE), "Maestría",
            ifelse(grepl("^Doctor", d, ignore.case = TRUE), "Doctorado", NA)))))
nf$nivel <- factor(nf$nivel, ordered = TRUE,
                   levels = c("Técnico", "Bachillerato", "Licenciatura", "Maestría", "Doctorado"))
f_i <- table(nf$nivel)
tab <- data.frame(nivel = names(f_i), f = as.vector(f_i), F = cumsum(as.vector(f_i)),
                  h = round(as.vector(prop.table(f_i)), 4), H = round(cumsum(as.vector(prop.table(f_i))), 4))
tab
sum(is.na(nf$nivel))                           # notas de componentes o cursos sin grado

Hb <- tab$H[tab$nivel == "Licenciatura"]

fallos <- c(0, 1, 0, 2, 0, 0, 1, 3, 0, 1, 0, 0, 2, 1, 0, 0, 0, 1, 5, 0, 1, 0, 2, 0, 0, 1, 0, 0, 1, 0)
tf <- table(fallos); tvals <- 0:5
fi <- as.numeric(table(factor(fallos, levels = tvals)))

fallos <- c(0, 1, 0, 2, 0, 0, 1, 3, 0, 1, 0, 0, 2, 1, 0, 0, 0, 1, 5, 0, 1, 0, 2, 0, 0, 1, 0, 0, 1, 0)
table(fallos)                                  # falta el 4
table(factor(fallos, levels = 0:5))            # incluye el 4 con frecuencia 0

n <- length(lat); R <- max(lat) - min(lat); k <- round(1 + 3.322 * log10(n))
A <- 50; L0 <- 60; br <- seq(L0, L0 + k * A, A)
fi2 <- as.numeric(table(cut(lat, br, right = FALSE, include.lowest = TRUE)))
mc2 <- (br[-1] + br[-length(br)]) / 2

set.seed(2026)
lat <- round(rlnorm(40, log(180), 0.35))           # los 40 tiempos del ejemplo
clases <- cut(lat, breaks = seq(60, 360, by = 50), right = FALSE, include.lowest = TRUE)
table(clases)

nota_ing <- nf$Nota[nf$carrera == "ING"]
length(nota_ing)
c(Sturges = nclass.Sturges(nota_ing), Raiz = ceiling(sqrt(length(nota_ing))),
  Scott = nclass.scott(nota_ing), FD = nclass.FD(nota_ing))

ni <- length(nf$Nota[nf$carrera == "ING"])

tabla_frec <- function(x, breaks = NULL, digits = 4) {
  if (!is.null(breaks)) x <- cut(x, breaks = breaks, right = FALSE, include.lowest = TRUE)
  f <- table(x, useNA = "ifany")
  data.frame(clase = names(f), f = as.vector(f), h = round(as.vector(f) / sum(f), digits),
             F = cumsum(as.vector(f)), H = round(cumsum(as.vector(f)) / sum(f), digits))
}
tabla_frec(nota_ing, breaks = seq(0, 100, 10))

ti <- tabla_frec(nf$Nota[nf$carrera == "ING"], breaks = seq(0, 100, 10))

cortes <- c(0, 60, 70, 80, 90, 100)
nombres <- c("Menos de 60", "60 a menos de 70", "70 a menos de 80", "80 a menos de 90", "90 a 100")
table(cut(nota_ing, breaks = cortes, labels = nombres, right = FALSE, include.lowest = TRUE))

f_carr <- sort(table(nf$carrera), decreasing = TRUE)
publicable <- ifelse(f_carr < 5, "< 5", format(as.vector(f_carr), big.mark = " "))
data.frame(carrera = names(f_carr), notas = publicable)

fc <- table(nf$carrera); pequenas <- names(fc)[fc < 5]
