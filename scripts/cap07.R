# Capítulo 7 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


suppressPackageStartupMessages(library(fBasics))
set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
nota <- nf$Nota
bs  <- boxplot.stats(nota)
keep <- !(nota %in% bs$out)
rep_all <- mean(nf$EstadoNota == "Reprobado"); rep_keep <- mean(nf$EstadoNota[keep] == "Reprobado")
g1f <- function(x) { d <- x - mean(x); mean(d^3) / mean(d^2)^1.5 }
g2f <- function(x) { d <- x - mean(x); mean(d^4) / mean(d^2)^2 - 3 }
x12 <- c(40, 62, 68, 70, 72, 74, 76, 78, 80, 80, 84, 92)

d12 <- x12 - mean(x12); m2 <- mean(d12^2); m3 <- mean(d12^3); m4 <- mean(d12^4)
q12 <- quantile(x12, c(.25, .5, .75))

g1 <- function(x) { d <- x - mean(x); mean(d^3) / mean(d^2)^1.5 }   # Fisher, por momentos
x12 <- c(40, 62, 68, 70, 72, 74, 76, 78, 80, 80, 84, 92)
library(fBasics)
c(momentos = g1(x12), fBasics = skewness(x12), ajustado = e1071::skewness(x12, type = 2))

op <- par(mfrow = c(1, 3), mar = c(4, 3, 2, 0.5), las = 1, cex.axis = 0.75)
datos <- list(waiting = faithful$waiting, precip = precip, notas = notas_finales()$Nota)
for (nm in names(datos)) {
  x <- datos[[nm]]
  hist(x, breaks = 20, col = "grey80", border = "white", main = paste0(nm, ": g1 = ", round(g1(x), 2)),
       cex.main = 0.9, xlab = "", ylab = "")
}
par(op)

set.seed(2026)
u  <- runif(1e5, -sqrt(3), sqrt(3))
z  <- rnorm(1e5)
t5 <- rt(1e5, 5) / sqrt(5 / 3)
g2 <- function(x) { d <- x - mean(x); mean(d^4) / mean(d^2)^2 - 3 }
round(c(uniforme = g2(u), normal = g2(z), t5 = g2(t5)), 2)
par_libro()
plot(density(t5), xlim = c(-5, 5), lwd = 2, col = COL["rojo"], main = "", xlab = "x", ylab = "Densidad")
lines(density(z), lwd = 2, col = COL["azul"])
lines(density(u), lwd = 2, col = COL["oro"])
legend("topright", c("t (leptocúrtica)", "normal (mesocúrtica)", "uniforme (platicúrtica)"),
       col = COL[c("rojo", "azul", "oro")], lwd = 2, bty = "n", cex = 0.85)

Q1 <- unname(q12[1]); Q3 <- unname(q12[3]); R <- Q3 - Q1
vi <- Q1 - 1.5 * R; vs <- Q3 + 1.5 * R
bi <- min(x12[x12 >= vi]); bsup <- max(x12[x12 <= vs])

boxplot.stats(x12)$stats          # bigote inf., bisagra inf., mediana, bisagra sup., bigote sup.
boxplot.stats(x12)$out            # atípicos

st <- boxplot.stats(x12)$stats
par(mar = c(4, 1, 0.5, 1), cex.axis = 0.85)
boxplot(x12, horizontal = TRUE, col = "grey85", ylim = c(30, 100), xlab = "Nota", boxwex = 0.6)
abline(v = c(st[2] - 1.5 * (st[4] - st[2]), st[4] + 1.5 * (st[4] - st[2])), lty = 3, col = COL["rojo"])
text(c(st[2], st[3], st[4], 40), 1.42, c("Q1", "Me", "Q3", "atípico"), cex = 0.8)
text(c(st[1], st[5]), 0.62, c("bigote", "bigote"), cex = 0.8)

nota <- notas_finales()$Nota
b <- boxplot.stats(nota)
b$stats                                       # bigotes y bisagras
length(b$out); range(b$out)                   # cuántos atípicos y entre qué valores
round(c(media = mean(nota), media_sin_atipicos = mean(nota[!(nota %in% b$out)])), 2)

nf <- notas_finales()
seis <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
seis$carrera <- reorder(factor(seis$carrera), seis$Nota, median)
par(mar = c(4, 4.2, 0.5, 0.5), las = 1, cex.axis = 0.85)
boxplot(Nota ~ carrera, data = seis, varwidth = TRUE, col = "grey85", outcex = 0.4,
        outcol = adjustcolor(COL["rojo"], 0.3), xlab = "", ylab = "Nota final")

forma <- function(x) c(mediana = median(x), RIC = IQR(x), g1 = g1(x), g2 = g2(x),
                       pct_atipicos = 100 * length(boxplot.stats(x)$out) / length(x))
round(t(sapply(split(seis$Nota, seis$carrera), forma)), 2)

seis <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
fg <- t(sapply(split(seis$Nota, seis$carrera), function(x) c(md = median(x), g1 = g1f(x), at = 100 * length(boxplot.stats(x)$out) / length(x))))

op <- par(mfrow = c(1, 2), mar = c(5, 4, 0.5, 0.5), las = 1, cex.axis = 0.75)
layout(matrix(1:2, 1), widths = c(1, 3))
boxplot(chickwts$weight, col = "grey85", ylab = "Peso (g)")
boxplot(weight ~ reorder(feed, weight, median), data = chickwts, col = "grey85", xlab = "", las = 2)
par(op)
boxplot.stats(chickwts$weight)$out
boxplot.stats(chickwts$weight[chickwts$feed == "sunflower"])$out

set.seed(2026)
bimodal <- c(rnorm(150, 60, 6), rnorm(150, 85, 6))
uni <- rnorm(300, 72, 10)
# transformamos 'uni' por tramos para que tenga los mismos cinco números que 'bimodal'
fb <- fivenum(bimodal); fu <- fivenum(uni)
unimodal <- approx(fu, fb, xout = uni)$y
rbind(bimodal = fivenum(bimodal), unimodal = fivenum(unimodal))
op <- par(mfrow = c(1, 2), mar = c(4, 4, 1, 0.5), las = 1, cex.axis = 0.8)
boxplot(list(Unimodal = unimodal, Bimodal = bimodal), col = "grey90", ylab = "Valor")
stripchart(list(unimodal, bimodal), vertical = TRUE, method = "jitter", add = TRUE,
           pch = 16, cex = 0.4, col = adjustcolor(COL["azul"], 0.5))
plot(density(bimodal), lwd = 2, col = COL["rojo"], main = "", xlab = "Valor", ylab = "Densidad")
lines(density(unimodal), lwd = 2, col = COL["azul"])
legend("topleft", c("bimodal", "unimodal"), col = COL[c("rojo", "azul")], lwd = 2, bty = "n", cex = 0.8)
par(op)

set.seed(2026)
srvB <- round(200 * rlnorm(500, -0.5 * 0.6^2, 0.6), 1)
is231 <- nf$Nota[nf$Curso == "IS231"]
op <- par(mfrow = c(1, 3), mar = c(4, 3.6, 2, 0.5), las = 1, cex.axis = 0.75)
for (d in list(list(iris$Sepal.Length, "Sépalo (iris)"), list(srvB, "Servidor B"), list(is231, "IS-231"))) {
  qqnorm(d[[1]], main = d[[2]], cex.main = 0.9, pch = 16, cex = 0.5, col = COL["azul"],
         xlab = "Cuantiles normales", ylab = "")
  qqline(d[[1]], col = COL["rojo"], lwd = 2)
}
par(op)

perfil <- function(x) {
  b <- boxplot.stats(x)
  c(n = length(x), media = mean(x), mediana = median(x),
    moda = as.numeric(names(which.max(table(x)))),
    s = sd(x), RIC = IQR(x), CV = 100 * sd(x) / mean(x),
    Q1 = quantile(x, 0.25, names = FALSE), Q3 = quantile(x, 0.75, names = FALSE),
    g1 = g1(x), g2 = g2(x), atipicos = length(b$out), pct_atipicos = 100 * length(b$out) / length(x))
}
ing <- nf$Nota[nf$carrera == "ING"]
round(perfil(ing), 2)

ing <- nf$Nota[nf$carrera == "ING"]; bi <- boxplot.stats(ing)

layout(matrix(1:2, 2), heights = c(3, 1.2))
par(mar = c(0.5, 4, 0.5, 0.5), las = 1, cex.axis = 0.8)
hist(ing, breaks = seq(0, 100, 5), right = FALSE, include.lowest = TRUE, col = "grey80",
     border = "white", main = "", xlab = "", ylab = "Frecuencia", xaxt = "n")
abline(v = c(mean(ing), median(ing)), col = COL[c("rojo", "azul")], lwd = 2, lty = c(1, 2))
par(mar = c(4, 4, 0, 0.5))
boxplot(ing, horizontal = TRUE, col = "grey85", ylim = c(0, 100), xlab = "Nota final", outcex = 0.5)
layout(1)
