# Capítulo 10 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
s6 <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
R <- s6$EstadoNota == "Reprobado"; I <- s6$carrera == "ING"
pR <- mean(R); pI <- mean(I); pIR <- mean(I & R)

circulo <- function(cx, cy, r = 1, n = 200) { t <- seq(0, 2 * pi, length.out = n); cbind(cx + r * cos(t), cy + r * sin(t)) }
A <- circulo(-0.5, 0); B <- circulo(0.5, 0)
xs <- seq(-2, 2, length.out = 800); ys <- seq(1.4, -1.4, length.out = 560)
gx <- matrix(xs, length(ys), length(xs), byrow = TRUE); gy <- matrix(ys, length(ys), length(xs))
inA <- (gx + 0.5)^2 + gy^2 <= 1; inB <- (gx - 0.5)^2 + gy^2 <= 1
op <- par(mfrow = c(1, 3), mar = c(0.5, 0.5, 2, 0.5))
titulos <- c("A ∪ B", "A ∩ B", "Aᶜ")
for (k in 1:3) {
  plot(NA, xlim = c(-2, 2), ylim = c(-1.4, 1.4), asp = 1, axes = FALSE, xlab = "", ylab = "", main = titulos[k])
  sel <- switch(k, inA | inB, inA & inB, !inA)
  m <- matrix(ifelse(sel, adjustcolor(COL["azul"], 0.4), "white"), nrow(sel))
  rasterImage(as.raster(m), -2, -1.4, 2, 1.4, interpolate = FALSE)
  rect(-2, -1.4, 2, 1.4); polygon(A, border = "black"); polygon(B, border = "black")
  text(c(-1.1, 1.1, 1.8), c(0.85, 0.85, 1.2), c("A", "B", "S"))
}
par(op)

nf <- notas_finales()
s6 <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
R <- s6$EstadoNota == "Reprobado"          # evento: la nota es una reprobación
I <- s6$carrera == "ING"                    # evento: la nota es de Ingeniería
c(R = mean(R), I = mean(I), R_y_I = mean(R & I), R_o_I = mean(R | I), no_R = mean(!R))

factorial(5)
choose(10, 3)
factorial(10) / factorial(7)            # permutaciones de 10 tomados de 3 en 3
combn(c("Ana", "Beto", "Caro", "Dani"), 2)   # las 6 parejas posibles de 4 personas

p_carrera <- prop.table(table(s6$carrera))
round(p_carrera, 4)
sum(p_carrera)                       # una partición: suman 1

dados <- expand.grid(d1 = 1:6, d2 = 1:6)          # los 36 resultados
A <- dados$d1 == 6; B <- dados$d1 + dados$d2 == 7; C <- dados$d1 + dados$d2 >= 10
c(P_AuB = mean(A | B), formula = mean(A) + mean(B) - mean(A & B), P_BuC = mean(B | C))

c(P_R = mean(R), P_I = mean(I), P_RyI = mean(R & I))
mean(R | I)                                  # conteo directo
mean(R) + mean(I) - mean(R & I)             # regla de la adición
mean(R) + mean(I)                           # sin restar la intersección: error

set.seed(2026)
lanzamientos <- sample(c("cara", "cruz"), size = 10, replace = TRUE)
lanzamientos
mean(lanzamientos == "cara")

set.seed(2026)
par_libro()
plot(NA, xlim = c(1, 5000), ylim = c(0.2, 0.8), log = "x", xlab = "Número de lanzamientos (escala logarítmica)",
     ylab = "Proporción de caras")
for (k in 1:3) {
  x <- sample(0:1, 5000, replace = TRUE)
  lines(cumsum(x) / seq_along(x), col = COL[c("azul", "rojo", "oro")][k], lwd = 1.5)
}
abline(h = 0.5, lty = 2)

set.seed(2026)
sapply(c(10, 100, 1000, 10000), function(n) mean(sample(R, n)))
set.seed(7)
props <- replicate(500, mean(sample(R, 10)))      # 500 grupos de 10 notas
mean(props == 0)                                   # proporción de grupos sin ninguna reprobación
(1 - mean(R))^10                                   # probabilidad teórica (aproximada)

set.seed(7); props <- replicate(500, mean(sample(R, 10)))

p_coincidir <- function(n, d = 365) 1 - prod((d - 0:(n - 1)) / d)
sapply(c(10, 23, 50), p_coincidir)
set.seed(2026)
mean(replicate(10000, any(duplicated(sample(365, 23, replace = TRUE)))))   # simulación
