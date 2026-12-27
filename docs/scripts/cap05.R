# Capítulo 5 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
reg$Curso   <- toupper(reg$Curso)
reg$carrera <- sub("[0-9]+$", "", reg$Codigo_carrera)
notas  <- subset(reg, EstadoNota %in% c("Aprobado", "Reprobado"))
is231  <- notas$Nota[notas$Curso == "IS231"]
n231   <- length(is231)
rep231 <- sum(is231 < 70)
moda_v <- function(x) { t <- table(x); as.numeric(names(t)[t == max(t)]) }
mo231  <- moda_v(is231); fmo231 <- max(table(is231))
q231   <- quantile(is231, c(0.10, 0.25, 0.50, 0.75, 0.90))
tr231  <- mean(is231, trim = 0.10)

# Datos de latencias (ejemplo 5.1)
lat <- c(112, 98, 105, 120, 101, 97, 115, 108, 1250, 104)

lat <- c(112, 98, 105, 120, 101, 97, 115, 108, 1250, 104)
mean(lat)
sum(lat - mean(lat))          # propiedad 1: prácticamente cero
mean(lat / 1000)              # propiedad 3: en segundos

x <- c(80, 75, NA, 92)
mean(x)
mean(x, na.rm = TRUE)

sort(lat)
median(lat)
median(c(lat[-9], 1250000))   # el valor extremo no mueve la mediana

reg <- read.csv("data/Record_Unificado_anonimo.csv", encoding = "UTF-8")
reg$Curso <- toupper(reg$Curso)
notas <- subset(reg, EstadoNota %in% c("Aprobado", "Reprobado"))
is231 <- notas$Nota[notas$Curso == "IS231"]
length(is231)
c(media = mean(is231), mediana = median(is231))

cortes <- c(0, 50, 70, 75, 80, 85, 90, 95, 100)
min(table(cut(is231, cortes, right = FALSE, include.lowest = TRUE)))  # ninguna clase con < 5
par_libro()
hist(is231, breaks = cortes, right = FALSE, freq = FALSE, col = "grey85", border = "white",
     main = "", xlab = "Nota final", ylab = "Densidad")
abline(v = mean(is231), col = COL["rojo"], lwd = 2.5)
abline(v = median(is231), col = COL["azul"], lwd = 2.5, lty = 2)
abline(v = 70, col = COL["oro"], lwd = 2.5, lty = 3)
legend("topleft", c("Media", "Mediana", "Moda"), col = COL[c("rojo", "azul", "oro")],
       lwd = 2.5, lty = c(1, 2, 3), bty = "n")

reg$carrera   <- sub("[0-9]+$", "", reg$Codigo_carrera)    # unifica variantes de código
notas$carrera <- sub("[0-9]+$", "", notas$Codigo_carrera)
head(sort(table(reg$carrera), decreasing = TRUE), 4)

moda <- function(x) {
  t <- table(x)
  names(t)[t == max(t)]       # devuelve todas las modas si hay empate
}
moda(is231)
max(table(is231))             # cuántas veces aparece

erup <- faithful$eruptions
par_libro()
hist(erup, breaks = 20, freq = FALSE, col = "grey85", border = "white",
     main = "", xlab = "Duración de la erupción (min)", ylab = "Densidad")
lines(density(erup), col = COL["azul"], lwd = 2)
abline(v = mean(erup), col = COL["rojo"], lwd = 2.5)
c(media = mean(erup), mediana = median(erup))

ing <- notas$Nota[notas$carrera == "ING"]
br  <- seq(0, 100, 10)
fi  <- as.numeric(table(cut(ing, br, right = FALSE, include.lowest = TRUE)))
mc  <- br[-1] - 5
Fi  <- cumsum(fi); N <- sum(fi)
tab <- data.frame(Clase = paste0("[", br[-11], ", ", br[-1], ifelse(br[-1] == 100, "]", ")")),
                  Marca = mc, f = fi, F = Fi, fx = mc * fi)
xg  <- sum(mc * fi) / N
k   <- which(Fi >= N / 2)[1]                     # clase mediana
Meg <- br[k] + (N / 2 - c(0, Fi)[k]) / fi[k] * 10
m   <- which.max(fi); d1 <- fi[m] - fi[m - 1]; d2 <- fi[m] - c(fi, 0)[m + 1]
Mog <- br[m] + d1 / (d1 + d2) * 10

tt <- tab; tt$f <- format(tt$f, big.mark = "\u00a0"); tt$F <- format(tt$F, big.mark = "\u00a0")
tt$fx <- format(tt$fx, big.mark = "\u00a0")
names(tt) <- c("Clase", "Marca $x_i$", "$f_i$", "$F_i$", "$x_i f_i$")
knitr::kable(tt, align = c("l", "r", "r", "r", "r"),
  caption = paste0("Tabla 5.1. Notas de los estudiantes de Ingeniería agrupadas en clases de 10 puntos (n = ", format(N, big.mark = "\u00a0"), ")."))

par_libro()
plot(br, c(0, Fi) / N * 100, type = "b", pch = 16, col = COL["azul"], lwd = 2,
     xlab = "Nota (límite superior de clase)", ylab = "Porcentaje acumulado", ylim = c(0, 100))
abline(h = c(25, 50, 75), lty = 3, col = "grey50")
segments(Meg, 0, Meg, 50, col = COL["rojo"], lwd = 2, lty = 2)
text(Meg, 5, "Me", pos = 2, col = COL["rojo"])

set.seed(2026)
datos <- list("Asimetría positiva" = rgamma(5000, 2, 0.5),
              "Simétrica" = rnorm(5000, 10, 2),
              "Asimetría negativa" = 20 - rgamma(5000, 2, 0.5))
op <- par(mfrow = c(1, 3), mar = c(3.5, 1, 2, 0.5), las = 1, cex.axis = 0.8)
for (nm in names(datos)) {
  x <- datos[[nm]]; d <- density(x)
  plot(d, main = nm, xlab = "", ylab = "", yaxt = "n", lwd = 2, cex.main = 0.95)
  abline(v = mean(x), col = COL["rojo"], lwd = 2)
  abline(v = median(x), col = COL["azul"], lwd = 2, lty = 2)
  abline(v = d$x[which.max(d$y)], col = COL["oro"], lwd = 2, lty = 3)
}
par(op)

mean(lat, trim = 0.10)         # recorta 1 dato de cada extremo (10 % de 10)
lat_w <- pmin(pmax(lat, sort(lat)[2]), sort(lat)[9])   # winsorizada al 10 %
lat_w
mean(lat_w)

comp <- c(parciales = 78, laboratorios = 92, proyecto = 88, cotidiano = 95)
peso <- c(30, 30, 25, 15)
nf <- weighted.mean(comp, peso)

comp <- c(parciales = 78, laboratorios = 92, proyecto = 88, cotidiano = 95)
weighted.mean(comp, w = c(30, 30, 25, 15))

medias <- tapply(notas$Nota, notas$carrera, mean)
tam    <- table(notas$carrera)
medias <- medias[tam >= 30]; tam <- tam[tam >= 30]     # carreras con al menos 30 notas
round(medias, 2)
mean(medias)                                  # promedio de promedios (incorrecto)
weighted.mean(medias, w = tam)                # ponderado por tamaño
mean(notas$Nota[notas$carrera %in% names(tam)])  # media de todas las notas

pp <- mean(medias); pw <- weighted.mean(medias, w = tam)

na <- table(notas$Ano)[as.character(2020:2025)]
g  <- as.numeric(na[-1]) / as.numeric(na[-6])
mg <- exp(mean(log(g)))

n_ano <- table(notas$Ano)[as.character(2020:2025)]
g <- as.numeric(n_ano[-1]) / as.numeric(n_ano[-6])   # factores de cambio anual
round(g, 3)
exp(mean(log(g)))     # media geométrica: exponencial de la media de los logaritmos

v <- c(50, 10)
1 / mean(1 / v)                 # media armónica
c(MA = mean(v), MG = exp(mean(log(v))), MH = 1 / mean(1 / v))

ls_ <- sort(lat); h1 <- 1 + 9 * 0.25; h3 <- 1 + 9 * 0.75; h9 <- 1 + 9 * 0.9

quantile(lat, probs = c(0.25, 0.50, 0.75, 0.90))
quantile(lat, probs = 0.25, type = 6)   # otra convención: posición (n + 1) p

set.seed(2026)
lat_sim <- rlnorm(100000, meanlog = log(100), sdlog = 0.5)   # latencias simuladas (ms)
round(c(media = mean(lat_sim), quantile(lat_sim, c(0.50, 0.95, 0.99))), 1)

quantile(is231, probs = c(0.10, 0.25, 0.50, 0.75, 0.90))
summary(is231)

Fn <- ecdf(is231)
Fn(c(70, 80, 85, 95))          # proporción de notas menores o iguales

par_libro()
plot(Fn, verticals = TRUE, do.points = FALSE, col = COL["azul"], lwd = 2,
     main = "", xlab = "Nota final", ylab = "Proporción acumulada")
q <- quantile(is231, c(0.25, 0.5, 0.75))
segments(q, 0, q, c(0.25, 0.5, 0.75), lty = 3); segments(0, c(0.25, 0.5, 0.75), q, c(0.25, 0.5, 0.75), lty = 3)

fivenum(is231)

cursos <- c("IS231", "IS241", "MATS321")
sub <- subset(notas, Curso %in% cursos)
res <- function(x) c(n = length(x), media = mean(x), mediana = median(x),
                     Q1 = quantile(x, 0.25, names = FALSE), Q3 = quantile(x, 0.75, names = FALSE))
round(t(sapply(split(sub$Nota, sub$Curso), res)), 1)
