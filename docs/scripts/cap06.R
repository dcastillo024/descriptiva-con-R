# Capítulo 6 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
srvA <- round(rnorm(500, 200, 8), 1)
srvB <- round(200 * rlnorm(500, -0.5 * 0.6^2, 0.6), 1)
nota <- nf$Nota
m_g <- mean(nota); s_g <- sd(nota)
secA <- c(74, 76, 78, 80, 80, 82, 84, 86)
secB <- c(62, 68, 74, 80, 80, 86, 92, 98)

set.seed(2026)
srvA <- round(rnorm(500, 200, 8), 1)                         # servidor estable
srvB <- round(200 * rlnorm(500, -0.5 * 0.6^2, 0.6), 1)       # servidor variable, misma media
op <- par(mfrow = c(1, 2), mar = c(4, 4, 2, 0.5), las = 1, cex.axis = 0.8)
for (s in list(A = srvA, B = srvB)) {
  hist(s, breaks = seq(0, 1500, 25), xlim = c(0, 800), col = "grey80", border = "white",
       main = "", xlab = "Tiempo de respuesta (ms)", ylab = "Frecuencia")
  abline(v = mean(s), col = COL["rojo"], lwd = 2.5)
}
mtext(c("Servidor A", "Servidor B"), side = 3, line = -1.5, outer = TRUE, at = c(0.3, 0.8), cex = 0.85)
par(op)
c(media_A = mean(srvA), media_B = mean(srvB))

qA <- quantile(secA, c(.25, .75)); qB <- quantile(secB, c(.25, .75))

secA <- c(74, 76, 78, 80, 80, 82, 84, 86)
secB <- c(62, 68, 74, 80, 80, 86, 92, 98)
c(rango_A = diff(range(secA)), rango_B = diff(range(secB)))
c(RIC_A = IQR(secA), RIC_B = IQR(secB))

mean(abs(secB - mean(secB)))          # desviación media
mad(secB, constant = 1)               # MAD sin escalar
mad(secB)                             # MAD escalada (comparable con s)

dA <- secA - 80; dB <- secB - 80

pob <- nf$Nota[nf$Curso == "IS231"]
sigma2 <- mean((pob - mean(pob))^2)                 # varianza de la población (divide entre N)
set.seed(2026)
v <- replicate(10000, {
  x <- sample(pob, 5, replace = TRUE)
  c(div_n = sum((x - mean(x))^2) / 5, div_n1 = var(x))
})
c(sigma2 = sigma2, rowMeans(v))

pob <- nf$Nota[nf$Curso == "IS231"]; sig2 <- mean((pob - mean(pob))^2)
set.seed(2026)
vv <- replicate(10000, { x <- sample(pob, 5, replace = TRUE); c(sum((x - mean(x))^2) / 5, var(x)) })
rm_ <- rowMeans(vv)

secA2 <- secA; secA2[1] <- 20

ing <- nf$Nota[nf$carrera == "ING"]
br <- seq(0, 100, 10); fi <- as.numeric(table(cut(ing, br, right = FALSE, include.lowest = TRUE)))
mc <- br[-1] - 5; N <- sum(fi); xg <- sum(fi * mc) / N
s2g <- (sum(fi * mc^2) - N * xg^2) / (N - 1)

nota <- notas_finales()$Nota
m <- mean(nota); s <- sd(nota)
c(media = m, s = s)
k <- 1:3
data.frame(k, observado = sapply(k, function(k) round(mean(abs(nota - m) < k * s), 4)),
           regla_empirica = c(0.6827, 0.9545, 0.9973), chebyshev = c(NA, 0.75, 0.8889))

p1 <- mean(abs(nota - m_g) < s_g); p2 <- mean(abs(nota - m_g) < 2 * s_g)

cand <- aggregate(Nota ~ Curso, data = nf, FUN = function(x) c(n = length(x), m = mean(x), s = sd(x)))
cand <- data.frame(Curso = cand$Curso, cand$Nota)
cand <- cand[cand$n >= 150 & cand$m > 90 & cand$s < 10, ]
cz <- cand$Curso[which.max(cand$n)]
xz <- nf$Nota[nf$Curso == cz]
m231 <- mean(pob); s231 <- sd(pob); mz <- mean(xz); sz <- sd(xz)
z1 <- (85 - m231) / s231; z2 <- (85 - mz) / sz

z <- as.numeric(scale(secB))
round(z, 2)
c(media = mean(z), s = sd(z))

cv <- function(x) 100 * sd(x) / mean(x)
c(CV_servidor_A = cv(srvA), CV_servidor_B = cv(srvB))
c(CV_potencia = cv(mtcars$hp), CV_peso = cv(mtcars$wt))   # variables con unidades distintas

nf <- notas_finales()
seis <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
resumen <- function(x) c(n = length(x), media = mean(x), s = sd(x), CV = cv(x),
                         mediana = median(x), RIC = IQR(x), MAD = mad(x, constant = 1))
round(t(sapply(split(seis$Nota, seis$carrera), resumen)), 2)

seis <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
cvs <- sort(tapply(seis$Nota, seis$carrera, function(x) 100 * sd(x) / mean(x)))
