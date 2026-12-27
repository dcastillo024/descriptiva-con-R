# Capítulo 13 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
p_rep <- mean(nf$EstadoNota == "Reprobado")

dbinom(c(0, 2), size = 20, prob = 0.05)        # P(X = 0) y P(X = 2)
pbinom(3, size = 20, prob = 0.05)               # P(X <= 3)
1 - pbinom(3, size = 20, prob = 0.05)           # P(X > 3)
pbinom(3, 20, 0.05, lower.tail = FALSE)         # lo mismo

op <- par(mfrow = c(1, 3)); par_libro(); par(mar = c(4, 4, 2, 0.5))
for (pp in c(0.05, 0.3, 0.5)) {
  plot(0:20, dbinom(0:20, 20, pp), type = "h", lwd = 4, col = COL["azul"], xlab = "k", ylab = "P(X = k)",
       main = paste0("p = ", gsub(".", ",", pp, fixed = TRUE)), ylim = c(0, 0.4))
}
par(op)

dpois(0, lambda = 3.5)
ppois(6, lambda = 3.5, lower.tail = FALSE)       # P(X > 6)
qpois(0.999, lambda = 3.5)                        # capacidad que cubre el 99,9 % de los segundos

k <- 0:6
round(rbind(binomial = dbinom(k, 500, 0.004), poisson = dpois(k, 500 * 0.004)), 4)
round(rbind(binomial = dbinom(k, 25, 0.3), poisson = dpois(k, 25 * 0.3)), 4)

# Lote de 20 discos con 4 defectuosos; se inspeccionan 3 (ejemplo 10.2)
dhyper(0:3, m = 4, n = 16, k = 3)          # m éxitos, n fracasos, k extraídos
dbinom(0:3, size = 3, prob = 4 / 20)       # la binomial, para comparar

c(P_mayor_igual_4 = pbinom(3, 20, 0.05, lower.tail = FALSE), suma = sum(dbinom(4:20, 20, 0.05)))
qbinom(0.95, 20, 0.05)                  # 95 % de los bloques tienen como máximo este número de errores
set.seed(2026)
sim <- rbinom(10000, 20, 0.05)
c(media = mean(sim), var = var(sim), teorica_media = 20 * 0.05, teorica_var = 20 * 0.05 * 0.95)

p <- mean(nf$EstadoNota == "Reprobado")
clave <- with(nf, paste(Curso, Ano, Periodo, Grupo))
n_g <- tapply(rep(1, nrow(nf)), clave, sum)
r_g <- tapply(nf$EstadoNota == "Reprobado", clave, sum)
sel <- n_g >= 20 & n_g <= 30
r_sel <- r_g[sel]; n_sel <- n_g[sel]
c(grupos = sum(sel), media_obs = mean(r_sel), media_binom = mean(n_sel * p),
  var_obs = var(r_sel), var_binom = mean(n_sel * p * (1 - p)))
obs <- prop.table(table(factor(pmin(r_sel, 6), levels = 0:6)))
esp <- sapply(0:6, function(j) mean(if (j < 6) dbinom(j, n_sel, p) else pbinom(5, n_sel, p, lower.tail = FALSE)))
round(rbind(observado = obs, binomial = esp), 3)       # la última columna es "6 o más"

p <- mean(nf$EstadoNota == "Reprobado"); clave <- with(nf, paste(Curso, Ano, Periodo, Grupo))
n_g <- tapply(rep(1, nrow(nf)), clave, sum); r_g <- tapply(nf$EstadoNota == "Reprobado", clave, sum)
sel <- n_g >= 20 & n_g <= 30; r_sel <- r_g[sel]; n_sel <- n_g[sel]
obs <- prop.table(table(factor(pmin(r_sel, 6), levels = 0:6)))
esp <- sapply(0:6, function(j) mean(if (j < 6) dbinom(j, n_sel, p) else pbinom(5, n_sel, p, lower.tail = FALSE)))

par_libro()
b <- barplot(obs, col = adjustcolor(COL["azul"], 0.6), border = NA, ylim = c(0, 0.5), names.arg = c(0:5, "6+"),
             xlab = "Reprobaciones en el grupo", ylab = "Proporción de grupos")
points(b, esp, pch = 19, col = COL["rojo"], cex = 1.3); lines(b, esp, col = COL["rojo"], lty = 2)
legend("topright", c("Observado", "Binomial"), fill = c(adjustcolor(COL["azul"], 0.6), NA), border = NA,
       pch = c(NA, 19), col = c(NA, COL["rojo"]), bty = "n")

ing <- subset(nf, carrera == "ING")
c(notas = nrow(ing), tasa = mean(ing$EstadoNota == "Reprobado"))

tasa_ing <- function(d, ponderada) {
  r <- d$EstadoNota == "Reprobado"
  if (ponderada) mean(r) else mean(tapply(r, d$Curso, mean))
}
menu <- expand.grid(ceros = 0:1, recientes = 0:1, atipicos = 0:1, promedio = 0:1, pequenos = 0:1, nivel1 = 0:1)
tasas <- apply(menu, 1, function(o) {
  d <- ing
  if (o["ceros"]) d <- d[d$Nota > 0, ]
  if (o["recientes"]) d <- d[!is.na(d$Ano) & d$Ano >= 2015, ]
  if (o["pequenos"]) { t <- table(d$Curso); d <- d[d$Curso %in% names(t)[t >= 10], ] }
  if (o["atipicos"]) { tc <- tapply(d$EstadoNota == "Reprobado", d$Curso, mean); d <- d[d$Curso %in% names(tc)[tc <= 0.40], ] }
  if (o["nivel1"]) { niv <- as.integer(sub("^[A-Z]+", "", d$Curso)) %/% 100; d <- d[!is.na(niv) & niv >= 2, ] }
  tasa_ing(d, ponderada = (o["promedio"] == 0))
})
round(100 * range(tasas), 2)
sum(tasas < 0.10)                   # análisis que «aprueban» la acreditación

par_libro()
stripchart(100 * tasas, method = "jitter", jitter = 0.15, pch = 19, col = adjustcolor(COL["azul"], 0.6),
           xlab = "Tasa de reprobación (%)", xlim = c(6, 14))
abline(v = 10, lty = 2); abline(v = 100 * mean(ing$EstadoNota == "Reprobado"), col = COL["rojo"], lwd = 2)

cursos <- names(which(table(ing$Curso) >= 60))
dif_azar <- function() {
  sapply(cursos, function(cu) {
    r <- ing$EstadoNota[ing$Curso == cu] == "Reprobado"
    g <- sample(rep(1:2, length.out = length(r)))
    abs(mean(r[g == 1]) - mean(r[g == 2]))
  })
}
set.seed(2026)
sims <- replicate(200, dif_azar())
c(cursos = length(cursos), promedio_hallazgos = mean(colSums(sims >= 0.05)),
  prop_sims_con_hallazgo = mean(colSums(sims >= 0.05) > 0), max_dif = max(sims))
