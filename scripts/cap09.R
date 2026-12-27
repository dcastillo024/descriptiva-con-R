# Capítulo 9 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
hx <- c(1, 3, 4, 6, 6, 8, 9, 11); hy <- c(62, 78, 70, 80, 90, 84, 86, 90)
m0 <- lm(hy ~ hx); b <- coef(m0)[2]; a <- coef(m0)[1]
cs <- do.call(rbind, lapply(split(nf, nf$Curso), function(d)
  data.frame(Curso = d$Curso[1], n = nrow(d), media = mean(d$Nota), s = sd(d$Nota))))
cs <- subset(cs, n >= 30 & media >= 50)

dx <- hx - mean(hx); dy <- hy - mean(hy)
yhat <- a + b * hx; e <- hy - yhat

horas <- c(1, 3, 4, 6, 6, 8, 9, 11)
nota  <- c(62, 78, 70, 80, 90, 84, 86, 90)
modelo <- lm(nota ~ horas)
coef(modelo)
par_libro()
plot(horas, nota, pch = 16, col = COL["azul"], xlab = "Horas de estudio", ylab = "Nota",
     xlim = c(0, 12), ylim = c(55, 95))
abline(modelo, col = COL["rojo"], lwd = 2)
segments(horas, nota, horas, fitted(modelo), lty = 2, col = "grey40")
points(mean(horas), mean(nota), pch = 4, cex = 1.5, lwd = 2)

m_car <- lm(mpg ~ wt, data = mtcars)
op <- par(mfrow = c(1, 2), mar = c(4, 4, 0.5, 0.5), las = 1, cex.axis = 0.8)
plot(mpg ~ wt, data = mtcars, pch = 16, col = COL["azul"], xlab = "Peso (miles de libras)", ylab = "Millas por galón")
abline(m_car, col = COL["rojo"], lwd = 2)
plot(fitted(m_car), residuals(m_car), pch = 16, col = COL["azul"], xlab = "Valores ajustados", ylab = "Residuos")
abline(h = 0, lty = 2); lines(lowess(fitted(m_car), residuals(m_car)), col = COL["rojo"], lwd = 2)
par(op)

SCT <- sum(dy^2); SCE <- sum(e^2); SCR <- SCT - SCE; se <- sqrt(SCE / 6)

summary(modelo)

predict(modelo, newdata = data.frame(horas = c(2, 7, 10)))      # dentro del rango
predict(modelo, newdata = data.frame(horas = c(0, 20)))         # fuera del rango

nf <- notas_finales()
cs <- do.call(rbind, lapply(split(nf, nf$Curso), function(d)
  data.frame(Curso = d$Curso[1], n = nrow(d), media = mean(d$Nota), s = sd(d$Nota))))
cs <- subset(cs, n >= 30 & media >= 50)
m_cs <- lm(s ~ media, data = cs)
coef(m_cs)
c(R2 = summary(m_cs)$r.squared, s_e = summary(m_cs)$sigma, s_y = sd(cs$s))
range(cs$media)                                       # dominio de validez en x

m_cs <- lm(s ~ media, data = cs); bc <- coef(m_cs); r2c <- summary(m_cs)$r.squared
pr <- predict(m_cs, data.frame(media = c(75, 95, 40, 110)))

a <- subset(nf, Ano >= 1990 & Ano <= 2025)
m_ind <- lm(Nota ~ Ano, data = a)                                   # notas individuales
prom  <- aggregate(Nota ~ Ano, data = a, FUN = mean)
prom$n <- as.vector(table(a$Ano))
m_agr <- lm(Nota ~ Ano, data = prom)                                # promedios anuales
m_pon <- lm(Nota ~ Ano, data = prom, weights = n)                   # promedios ponderados por n
rbind(individual = c(coef(m_ind), R2 = summary(m_ind)$r.squared),
      promedios  = c(coef(m_agr), R2 = summary(m_agr)$r.squared),
      ponderada  = c(coef(m_pon), R2 = summary(m_pon)$r.squared))

a <- subset(nf, Ano >= 1990 & Ano <= 2025); m_ind <- lm(Nota ~ Ano, data = a)
prom <- aggregate(Nota ~ Ano, data = a, FUN = mean); prom$n <- as.vector(table(a$Ano))
m_agr <- lm(Nota ~ Ano, data = prom); m_pon <- lm(Nota ~ Ano, data = prom, weights = n)

frec <- as.numeric(sort(table(nf$Curso), decreasing = TRUE))
rango <- seq_along(frec)
m_lin <- lm(frec ~ rango)
m_log <- lm(log(frec) ~ log(rango))
c(R2_lineal = summary(m_lin)$r.squared, R2_loglog = summary(m_log)$r.squared, pendiente = coef(m_log)[2])
op <- par(mfrow = c(1, 2), mar = c(4, 4.4, 0.5, 0.5), las = 1, cex.axis = 0.8)
plot(rango, frec, pch = 16, cex = 0.4, col = COL["azul"], xlab = "Posición del curso", ylab = "Notas finales")
plot(log(rango), log(frec), pch = 16, cex = 0.4, col = COL["azul"], xlab = "ln(posición)", ylab = "ln(notas)")
abline(m_log, col = COL["rojo"], lwd = 2)
par(op)

frec <- as.numeric(sort(table(nf$Curso), decreasing = TRUE)); rango <- seq_along(frec)
m_lin <- lm(frec ~ rango); m_log <- lm(log(frec) ~ log(rango))

horas9 <- c(horas, 25); nota9 <- c(nota, 60)
m9 <- lm(nota9 ~ horas9)
rbind(sin_punto = coef(modelo), con_punto = coef(m9))
par_libro()
plot(horas9, nota9, pch = 16, col = c(rep(COL["azul"], 8), COL["rojo"]), xlab = "Horas de estudio", ylab = "Nota")
abline(modelo, col = COL["azul"], lty = 2, lwd = 2); abline(m9, col = COL["rojo"], lwd = 2)

m9 <- lm(c(hy, 60) ~ c(hx, 25))

s6 <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
s6$reprobo <- s6$EstadoNota == "Reprobado"
set.seed(2026)
idx <- sample(nrow(s6), round(0.7 * nrow(s6)))
hist_ <- s6[idx, ]; nuevo <- s6[-idx, ]                       # datos históricos y matrículas «nuevas»
tasa_curso <- tapply(hist_$reprobo, hist_$Curso, mean)
pocos <- names(which(table(hist_$Curso) < 30))
tasa_curso[pocos] <- mean(hist_$reprobo)                       # cursos con pocos datos: tasa global
tasa_carrera <- tapply(hist_$reprobo, hist_$carrera, mean)
nuevo$riesgoA <- tasa_curso[nuevo$Curso]
nuevo$riesgoA[is.na(nuevo$riesgoA)] <- mean(hist_$reprobo)
nuevo$riesgoB <- tasa_carrera[nuevo$carrera]
evaluar <- function(alerta, y) c(alertadas = 100 * mean(alerta),
  aciertos = 100 * mean(y[alerta]),                              # % de alertas que reprobaron
  detectados = 100 * mean(alerta[y]),                            # % de reprobados alertados
  falsas_por_acierto = sum(alerta & !y) / sum(alerta & y))
round(rbind(A = evaluar(nuevo$riesgoA >= 0.10, nuevo$reprobo),
            B = evaluar(nuevo$riesgoB >= 0.10, nuevo$reprobo)), 2)
round(100 * rbind(A = tapply(nuevo$riesgoA >= 0.10, nuevo$carrera, mean),
                  B = tapply(nuevo$riesgoB >= 0.10, nuevo$carrera, mean)), 1)   # % alertado por carrera

s6 <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO")); s6$reprobo <- s6$EstadoNota == "Reprobado"
set.seed(2026); idx <- sample(nrow(s6), round(0.7 * nrow(s6))); hist_ <- s6[idx, ]; nuevo <- s6[-idx, ]
tasa_curso <- tapply(hist_$reprobo, hist_$Curso, mean); tasa_curso[names(which(table(hist_$Curso) < 30))] <- mean(hist_$reprobo)
tasa_carrera <- tapply(hist_$reprobo, hist_$carrera, mean)
nuevo$riesgoA <- tasa_curso[nuevo$Curso]; nuevo$riesgoA[is.na(nuevo$riesgoA)] <- mean(hist_$reprobo); nuevo$riesgoB <- tasa_carrera[nuevo$carrera]
alA <- nuevo$riesgoA >= 0.10; alB <- nuevo$riesgoB >= 0.10; y <- nuevo$reprobo
ev <- function(al) c(al = mean(al), vpp = mean(y[al]), sens = mean(al[y]), fp = sum(al & !y) / sum(al & y))
eA <- ev(alA); eB <- ev(alB); pcA <- tapply(alA, nuevo$carrera, mean)
