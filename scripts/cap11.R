# Capítulo 11 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
s6 <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
R <- s6$EstadoNota == "Reprobado"; I <- s6$carrera == "ING"; Z <- s6$Nota == 0
pR <- mean(R); pI <- mean(I); pRI <- mean(R[I]); pIR <- mean(I[R])
prior <- prop.table(table(s6$carrera)); tasa <- tapply(R, s6$carrera, mean)
post <- prior * tasa / sum(prior * tasa)

nf <- notas_finales()
s6 <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
R <- s6$EstadoNota == "Reprobado"; I <- s6$carrera == "ING"
mean(R & I) / mean(I)          # P(R | ING) con la definición
mean(R[I])                     # lo mismo: proporción de reprobadas dentro de ING
mean(I[R])                     # P(ING | R): el orden importa

tab <- table(Ingenieria = ifelse(I, "ING", "Otras"), Estado = s6$EstadoNota)
addmargins(tab)
round(prop.table(tab), 4)                       # conjuntas
round(prop.table(tab, margin = 1), 4)           # P(estado | carrera)
round(prop.table(tab, margin = 2), 4)           # P(carrera | estado)

pI_  <- mean(I); pRI_ <- mean(R[I]); pRO_ <- mean(R[!I])
op <- par(mar = c(0.5, 0.5, 0.5, 0.5))
plot(NA, xlim = c(0, 10), ylim = c(0, 10), axes = FALSE, xlab = "", ylab = "")
y1 <- c(7.5, 2.5); y2 <- c(9, 6, 4, 1)
segments(0.5, 5, 3.5, y1, col = COL["azul"], lwd = 2)
segments(4.5, rep(y1, each = 2), 7, y2, col = COL["azul"], lwd = 1.5)
text(0.3, 5, "Inicio", adj = 1, cex = 0.8)
text(4, y1, c("ING", "Otras"), font = 2)
text(c(1.8, 1.8), c(6.6, 3.4), f(c(pI_, 1 - pI_), 4), cex = 0.8, col = COL["oro"])
text(7.4, y2, c("Reprobada", "Aprobada", "Reprobada", "Aprobada"), adj = 0, cex = 0.85)
text(c(5.6, 5.6, 5.6, 5.6), c(8.6, 6.4, 3.6, 1.4), f(c(pRI_, 1 - pRI_, pRO_, 1 - pRO_), 4), cex = 0.8, col = COL["oro"])
text(9.9, y2, f(c(pI_ * pRI_, pI_ * (1 - pRI_), (1 - pI_) * pRO_, (1 - pI_) * (1 - pRO_)), 4), adj = 1, cex = 0.8, font = 2)
par(op)

s3 <- subset(s6, Periodo %in% 1:3)
round(tapply(s3$EstadoNota == "Reprobado", s3$Periodo, mean), 4)
round(mean(s3$EstadoNota == "Reprobado"), 4)

prior <- prop.table(table(s6$carrera))           # P(carrera)
tasa  <- tapply(R, s6$carrera, mean)              # P(R | carrera)
round(rbind(P_carrera = prior, P_R_dado = tasa), 4)
sum(prior * tasa)                                 # ley de la probabilidad total
mean(R)                                           # comprobación directa
mean(tasa)                                        # promedio simple: incorrecto

bayes <- function(priori, verosim) {
  conj <- priori * verosim
  conj / sum(conj)
}
bayes(c(M1 = 0.30, M2 = 0.45, M3 = 0.25), c(0.02, 0.03, 0.02))

post <- bayes(prior, tasa)
round(cbind(priori = prior, tasa = tasa, posteriori = post, razon = post / prior), 4)

vpp <- function(prev, sens, esp) prev * sens / (prev * sens + (1 - prev) * (1 - esp))
prev <- seq(0.001, 0.5, length.out = 400)
par_libro()
plot(prev, vpp(prev, 0.95, 0.97), type = "l", lwd = 2, col = COL["azul"], log = "x", ylim = c(0, 1),
     xlab = "Prevalencia (escala logarítmica)", ylab = "VPP")
abline(h = 0.5, lty = 3, col = COL["gris"]); abline(v = 0.005, lty = 2, col = COL["rojo"])
text(0.0055, 0.9, "phishing\n(0,5 %)", adj = 0, cex = 0.8, col = COL["rojo"])

tam_clase <- function(datos, vars) {
  clave <- do.call(paste, c(datos[vars], sep = "|"))
  as.vector(table(clave)[clave])
}
riesgo <- function(datos, vars) {
  k <- tam_clase(datos, vars)
  c(unicos = mean(k == 1), menos_de_5 = mean(k < 5))
}
combos <- list(c("Curso"), c("Curso", "Ano"), c("Curso", "Ano", "Periodo"),
               c("Curso", "Ano", "Periodo", "Grupo"), c("Curso", "Ano", "Periodo", "Grupo", "carrera"))
tabla_riesgo <- t(sapply(combos, function(v) riesgo(nf, v)))
rownames(tabla_riesgo) <- c("Curso", "+ Año", "+ Periodo", "+ Grupo", "+ Carrera")
round(100 * tabla_riesgo, 2)

par_libro(); par(mar = c(4.2, 7, 1, 1))
barplot(rev(100 * tabla_riesgo[, 2]), horiz = TRUE, col = COL["azul"], border = NA,
        xlab = "% de notas en clases de menos de 5", xlim = c(0, 30))

clave <- with(nf, paste(Curso, Ano, Periodo, Grupo))
k <- table(clave)
homog <- tapply(nf$EstadoNota, clave, function(x) length(unique(x)) == 1)
mean(homog[names(k)[k >= 5]])          # clases de 5 o más con un único estado

n_k5 <- sum(k >= 5); p_hom <- mean(homog[names(k)[k >= 5]])

nf$decada <- paste0(10 * (nf$Ano %/% 10), "s")
round(100 * riesgo(nf, c("Curso", "decada")), 2)
round(100 * riesgo(nf, c("Curso", "Ano")), 2)
