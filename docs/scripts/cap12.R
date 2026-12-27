# Capítulo 12 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
y <- nf$Nota; mu_y <- mean(y); sg_y <- sqrt(mean((y - mu_y)^2))
pRep <- mean(nf$EstadoNota == "Reprobado")

x  <- 2:12
px <- (6 - abs(x - 7)) / 36
sum(px)                          # una función de probabilidad válida suma 1
sum(px[x >= 10])                 # P(X >= 10)
sum(px[x >= 5 & x <= 9])         # P(5 <= X <= 9)

f_par <- function(x) ifelse(x >= 0 & x <= 4, 3 / 32 * x * (4 - x), 0)
integrate(f_par, 0, 4)$value       # área total
integrate(f_par, 1, 2)$value       # P(1 <= X <= 2)

op <- par(mfrow = c(1, 2)); par_libro()
plot(x, px, type = "h", lwd = 6, col = COL["azul"], xlab = "Suma de dos dados", ylab = "p(x)", ylim = c(0, 0.18))
points(x, px, pch = 16, col = COL["azul"])
xs <- seq(0, 4, length.out = 300)
plot(xs, f_par(xs), type = "l", lwd = 2, col = COL["azul"], xlab = "Tiempo (horas)", ylab = "f(x)", ylim = c(0, 0.4))
xx <- seq(1, 2, length.out = 100); polygon(c(1, xx, 2), c(0, f_par(xx), 0), col = adjustcolor(COL["oro"], 0.5), border = NA)
par(op)

nf <- notas_finales()
y <- nf$Nota
c(P_menor_igual_90 = mean(y <= 90), P_menor_90 = mean(y < 90), P_igual_90 = mean(y == 90))

par_libro()
plot(ecdf(y), main = "", xlab = "Nota", ylab = "F(x)", col = COL["azul"], pch = NA, verticals = TRUE, lwd = 1.5)

p_y <- prop.table(table(y))                          # función de probabilidad de Y
vals <- as.numeric(names(p_y))
c(esperanza = sum(vals * p_y), media = mean(y))
c(E_indicadora = mean(nf$EstadoNota == "Reprobado"))

mu <- sum(x * px)
c(E = mu, Var_def = sum((x - mu)^2 * px), Var_abrev = sum(x^2 * px) - mu^2, sigma = sqrt(sum((x - mu)^2 * px)))

N <- length(y)
c(Var_Y = sum((vals - mean(y))^2 * p_y), var_R = var(y), var_R_por_N1_N = var(y) * (N - 1) / N)

costo <- c(0, 150, 600); prob <- c(0.80, 0.15, 0.05)
E_C <- sum(costo * prob); sd_C <- sqrt(sum(costo^2 * prob) - E_C^2)
c(E = E_C, sd = sd_C, sobrecosto_garantia = 120 - E_C)

set.seed(2026)
errores <- sample(0:4, size = 10000, replace = TRUE, prob = c(0.35, 0.30, 0.20, 0.10, 0.05))
c(media = mean(errores), varianza = var(errores))     # teóricos: 1,20 y 1,36
round(prop.table(table(errores)), 3)

set.seed(2026)
suma <- sample(1:6, 5000, replace = TRUE) + sample(1:6, 5000, replace = TRUE)
par_libro()
plot(cumsum(suma) / seq_along(suma), type = "l", log = "x", col = COL["azul"], lwd = 1.5,
     xlab = "Número de lanzamientos (escala logarítmica)", ylab = "Media acumulada", ylim = c(5, 9))
abline(h = 7, lty = 2)

set.seed(2026); suma <- sample(1:6, 5000, replace = TRUE) + sample(1:6, 5000, replace = TRUE)

set.seed(12)
medias30 <- replicate(2000, mean(sample(y, 30)))
c(media_medias = mean(medias30), mu = mean(y), sd_medias = sd(medias30), sigma_raiz_n = sd(y) / sqrt(30))
