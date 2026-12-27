# Capítulo 8 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
seis <- c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO")
s6 <- subset(nf, carrera %in% seis)
s6$estado <- factor(s6$EstadoNota, levels = c("Aprobado", "Reprobado"))
tab <- table(s6$carrera, s6$estado)
pr  <- prop.table(tab, 1)
pR_ing <- pr["ING", "Reprobado"]
pING_R <- prop.table(tab, 2)["ING", "Reprobado"]
# estadísticas por curso (cursos con al menos 30 notas y media de al menos 50)
cs <- do.call(rbind, lapply(split(nf, nf$Curso), function(d)
  data.frame(Curso = d$Curso[1], n = nrow(d), media = mean(d$Nota), s = sd(d$Nota),
             rep = 100 * mean(d$EstadoNota == "Reprobado"))))
cs <- subset(cs, n >= 30 & media >= 50)
hx <- c(1, 3, 4, 6, 6, 8, 9, 11); hy <- c(62, 78, 70, 80, 90, 84, 86, 90)

nf <- notas_finales()
s6 <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
tab <- table(carrera = s6$carrera, estado = s6$EstadoNota)
addmargins(tab)

round(100 * prop.table(tab, margin = 1), 2)     # por fila: % de reprobación de cada carrera
round(100 * prop.table(tab, margin = 2), 2)     # por columna: de qué carrera son los reprobados

esp <- outer(rowSums(tab), colSums(tab)) / sum(tab)
round(esp)
round((tab - esp) / sqrt(esp), 1)                # residuos estandarizados

esp <- outer(rowSums(tab), colSums(tab)) / sum(tab); res <- (tab - esp) / sqrt(esp)

pf <- 100 * prop.table(tab, 1)[, "Reprobado"]
pc_ <- 100 * prop.table(tab, 2)[, "Reprobado"]
op <- par(mfrow = c(1, 2), mar = c(4, 4.2, 2, 0.5), las = 1, cex.axis = 0.75)
barplot(sort(pf), col = COL["azul"], border = NA, ylab = "% de notas reprobadas",
        main = "Reprobación dentro de cada carrera", cex.main = 0.85)
abline(h = 100 * mean(s6$EstadoNota == "Reprobado"), lty = 3)
barplot(sort(pc_), col = COL["oro"], border = NA, ylab = "% de las reprobaciones",
        main = "Carrera de los reprobados", cex.main = 0.85)
par(op)

ucb <- margin.table(UCBAdmissions, c(2, 1))            # género x admisión, todos los departamentos
round(100 * prop.table(ucb, 1), 1)
dep <- apply(UCBAdmissions, c(2, 3), function(x) 100 * x["Admitted"] / sum(x))
round(dep, 1)                                          # % de admitidos por género en cada departamento

ucb <- margin.table(UCBAdmissions, c(2, 1)); pu <- 100 * prop.table(ucb, 1)
dep <- apply(UCBAdmissions, c(2, 3), function(x) 100 * x["Admitted"] / sum(x))
napl <- apply(UCBAdmissions, c(2, 3), sum)

s6$periodo2010 <- ifelse(s6$Ano < 2010, "antes de 2010", "2010 o después")
tasa <- function(d) round(100 * mean(d$EstadoNota == "Reprobado"), 2)
sapply(split(s6, s6$periodo2010), tasa)                                  # global
round(100 * tapply(s6$EstadoNota == "Reprobado", list(s6$carrera, s6$periodo2010), mean), 2)
round(100 * prop.table(table(s6$periodo2010, s6$carrera), 1), 1)          # composición

s6$periodo2010 <- ifelse(s6$Ano < 2010, "antes", "despues")
g <- tapply(s6$EstadoNota == "Reprobado", s6$periodo2010, mean)
cc <- tapply(s6$EstadoNota == "Reprobado", list(s6$carrera, s6$periodo2010), mean)
comp <- prop.table(table(s6$periodo2010, s6$carrera), 1)
baja <- rownames(cc)[cc[, "despues"] < cc[, "antes"]]

cs <- do.call(rbind, lapply(split(nf, nf$Curso), function(d)
  data.frame(Curso = d$Curso[1], n = nrow(d), media = mean(d$Nota), s = sd(d$Nota),
             rep = 100 * mean(d$EstadoNota == "Reprobado"))))
cs <- subset(cs, n >= 30 & media >= 50)
op <- par(mfrow = c(1, 2), mar = c(4, 4.2, 0.5, 0.5), las = 1, cex.axis = 0.8)
plot(cs$media, cs$rep, pch = 16, cex = 0.6, col = adjustcolor(COL["azul"], 0.6),
     xlab = "Nota media del curso", ylab = "% de reprobación")
plot(cs$media, cs$s, pch = 16, cex = 0.6, col = adjustcolor(COL["azul"], 0.6),
     xlab = "Nota media del curso", ylab = "Desviación estándar")
par(op)

dx <- hx - mean(hx); dy <- hy - mean(hy)

horas <- c(1, 3, 4, 6, 6, 8, 9, 11)
nota  <- c(62, 78, 70, 80, 90, 84, 86, 90)
cov(horas, nota)
cor(horas, nota)
cor(horas * 60, nota)              # en minutos: r no cambia

rank(horas); rank(nota)
cor(horas, nota, method = "spearman")
x <- 1:10; y <- exp(x)                               # relación monótona pero muy curva
c(pearson = cor(x, y), spearman = cor(x, y, method = "spearman"))

rp <- cor(cs$media, cs$rep); rs <- cor(cs$media, cs$s)
rp_s <- cor(cs$media, cs$rep, method = "spearman"); rs_s <- cor(cs$media, cs$s, method = "spearman")

round(cor(mtcars[, c("mpg", "wt", "hp", "qsec")]), 2)

op <- par(mfrow = c(2, 2), mar = c(3.5, 3.5, 1.5, 0.5), las = 1, cex.axis = 0.75, mgp = c(2.2, 0.7, 0))
for (k in 1:4) {
  x <- anscombe[[paste0("x", k)]]; y <- anscombe[[paste0("y", k)]]
  plot(x, y, pch = 16, col = COL["azul"], xlim = c(3, 20), ylim = c(3, 13),
       main = paste0("Conjunto ", k, ": r = ", round(cor(x, y), 2)), cex.main = 0.85)
  abline(lm(y ~ x), col = COL["rojo"])
}
par(op)

a <- subset(nf, Ano >= 1990 & Ano <= 2025)
cor(a$Ano, a$Nota)                                 # con las notas individuales
m_ano <- tapply(a$Nota, a$Ano, mean)
cor(as.numeric(names(m_ano)), m_ano)               # con el promedio de cada año

a <- subset(nf, Ano >= 1990 & Ano <= 2025); ri <- cor(a$Ano, a$Nota)
m_ano <- tapply(a$Nota, a$Ano, mean); ra <- cor(as.numeric(names(m_ano)), m_ano)
