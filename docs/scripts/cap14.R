# Capítulo 14 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
y <- nf$Nota; m_y <- mean(y); s_y <- sd(y)

punif(45, min = 0, max = 60, lower.tail = FALSE)     # P(X > 45)
qunif(0.9, 0, 60)                                     # el 90 % espera menos de esto

pexp(1000, rate = 1 / 800, lower.tail = FALSE)
pexp(200, rate = 1 / 800)
qexp(0.5, rate = 1 / 800)            # mediana

set.seed(2026)
r <- sample(nf$EstadoNota == "Reprobado")        # notas en orden aleatorio
brecha <- diff(which(r))                          # notas entre reprobaciones consecutivas
p <- mean(r)
c(media = mean(brecha), uno_sobre_p = 1 / p, sd = sd(brecha), mediana = median(brecha), ln2_sobre_p = log(2) / p)
c(observado = mean(brecha > 30), exponencial = exp(-30 * p), geometrica = (1 - p)^30)
c(P_mayor_40_dado_mayor_10 = mean(brecha[brecha > 10] > 40), P_mayor_30 = mean(brecha > 30))

set.seed(2026); r <- sample(nf$EstadoNota == "Reprobado"); brecha <- diff(which(r)); p <- mean(r)

xs <- seq(-6, 8, length.out = 400)
op <- par(mfrow = c(1, 2)); par_libro(); par(mar = c(4, 4, 1, 0.5))
plot(xs, dnorm(xs, 0, 1), type = "l", lwd = 2, col = COL["azul"], xlab = "x", ylab = "f(x)", ylim = c(0, 0.45))
lines(xs, dnorm(xs, 2, 1), lwd = 2, col = COL["rojo"]); lines(xs, dnorm(xs, 4, 1), lwd = 2, col = COL["oro"])
legend("topright", c("μ = 0", "μ = 2", "μ = 4"), col = COL[c("azul", "rojo", "oro")], lwd = 2, bty = "n", cex = 0.8)
plot(xs, dnorm(xs, 0, 0.7), type = "l", lwd = 2, col = COL["azul"], xlab = "x", ylab = "f(x)", ylim = c(0, 0.6), xlim = c(-6, 6))
lines(xs, dnorm(xs, 0, 1), lwd = 2, col = COL["rojo"]); lines(xs, dnorm(xs, 0, 2), lwd = 2, col = COL["oro"])
legend("topright", c("σ = 0,7", "σ = 1", "σ = 2"), col = COL[c("azul", "rojo", "oro")], lwd = 2, bty = "n", cex = 0.8)
par(op)

round(pnorm(1:3) - pnorm(-(1:3)), 4)

pnorm(3, mean = 2.4, sd = 0.5, lower.tail = FALSE)
pnorm(3, 2.4, 0.5) - pnorm(2, 2.4, 0.5)
qnorm(0.95, mean = 2.4, sd = 0.5)
3 - qnorm(0.95) * 0.5

ts <- seq(0.8, 4, length.out = 400)
par_libro()
plot(ts, dnorm(ts, 2.4, 0.5), type = "l", lwd = 2, col = COL["azul"], xlab = "Tiempo de carga (s)", ylab = "Densidad")
tt <- seq(3, 4, length.out = 100); polygon(c(3, tt, 4), c(0, dnorm(tt, 2.4, 0.5), 0), col = adjustcolor(COL["rojo"], 0.5), border = NA)
abline(v = qnorm(0.95, 2.4, 0.5), lty = 2)

m <- mean(y); s <- sd(y)
modelo <- c(menor_70 = pnorm(70, m, s), al_menos_90 = pnorm(89.5, m, s, lower.tail = FALSE),
            mayor_100 = pnorm(100, m, s, lower.tail = FALSE))
observado <- c(mean(y < 70), mean(y >= 90), mean(y > 100))
round(rbind(modelo, observado), 4)
round(sapply(1:3, function(k) mean(abs(y - m) <= k * s)), 4)     # regla empírica en los datos
c(P90_normal = qnorm(0.9, m, s), P90_datos = unname(quantile(y, 0.9)))

op <- par(mfrow = c(1, 2)); par_libro(); par(mar = c(4, 4, 1, 0.5))
hist(y, breaks = seq(0, 100, 5), freq = FALSE, col = adjustcolor(COL["azul"], 0.5), border = "white",
     main = "", xlab = "Nota", ylab = "Densidad", xlim = c(0, 140), ylim = c(0, 0.05))
curve(dnorm(x, m, s), add = TRUE, lwd = 2, col = COL["rojo"])
set.seed(1); ym <- sample(y, 2000)
qqnorm(ym, main = "", xlab = "Cuantiles normales", ylab = "Cuantiles de las notas", pch = 16, cex = 0.4, col = COL["azul"])
qqline(ym, col = COL["rojo"], lwd = 2)
par(op)

set.seed(2026)
asim <- function(v) mean((v - mean(v))^3) / sd(v)^3
res <- sapply(c(5, 30, 100), function(n) {
  medias <- replicate(1000, mean(sample(y, n)))
  z <- (medias - m) / (s / sqrt(n))
  c(n = n, sd_medias = sd(medias), sigma_raiz_n = s / sqrt(n), asimetria = asim(medias), dentro_2 = mean(abs(z) <= 2))
})
round(res, 3)

set.seed(2026); asim <- function(v) mean((v - mean(v))^3) / sd(v)^3
med_n <- lapply(c(5, 30, 100), function(n) replicate(1000, mean(sample(y, n))))

op <- par(mfrow = c(1, 3)); par_libro(); par(mar = c(4, 4, 2, 0.5))
nn <- c(5, 30, 100)
for (i in 1:3) {
  hist(med_n[[i]], breaks = 30, freq = FALSE, col = adjustcolor(COL["azul"], 0.5), border = "white",
       main = paste("n =", nn[i]), xlab = "Media de la muestra", ylab = "Densidad")
  curve(dnorm(x, m_y, s_y / sqrt(nn[i])), add = TRUE, lwd = 2, col = COL["rojo"])
}
par(op)

w <- iris$Sepal.Width
c(media = mean(w), sd = sd(w), obs_mayor_3.5 = mean(w > 3.5), normal = pnorm(3.5, mean(w), sd(w), lower.tail = FALSE))
