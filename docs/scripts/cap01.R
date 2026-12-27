# Capítulo 1 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
ing <- subset(reg, carrera == "ING")
n_rep <- sum(ing$EstadoNota == "Reprobado")
n_apr <- sum(ing$EstadoNota == "Aprobado")
n_ret <- sum(ing$EstadoNota == "Retirado")
t1 <- n_rep / (n_rep + n_apr)
t2 <- (n_rep + n_ret) / (n_rep + n_apr + n_ret)
t3 <- n_rep / nrow(ing)
is231 <- nf$Nota[nf$Curso == "IS231"]

reg <- read.csv("data/Record_Unificado_anonimo.csv", encoding = "UTF-8")
dim(reg)
head(reg[, c("Ano", "Codigo_carrera", "Curso", "EstadoNota", "Nota", "Periodo")], 5)

set.seed(2026)
mu231 <- mean(is231)
xb5   <- replicate(5, mean(sample(is231, 30)))

notas <- subset(reg, toupper(Curso) == "IS231" & EstadoNota %in% c("Aprobado", "Reprobado"))
mean(notas$Nota)                                   # parámetro: media de la población
set.seed(2026)
replicate(5, mean(sample(notas$Nota, 30)))         # cinco estadísticos

set.seed(2026)
sample(1:180, 10)                 # 10 números distintos entre 1 y 180
set.seed(2026)
sample(1:180, 10)                 # misma semilla, mismo resultado

nf2 <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
prop_c <- prop.table(table(nf2$carrera))

nf <- subset(reg, EstadoNota %in% c("Aprobado", "Reprobado"))
nf$carrera <- sub("[0-9]+$", "", nf$Codigo_carrera)       # unifica variantes del código
nf <- subset(nf, carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
cuota <- round(500 * prop.table(table(nf$carrera)))
cuota
set.seed(2026)
filas <- unlist(lapply(names(cuota), function(cc) sample(which(nf$carrera == cc), cuota[cc])))
table(nf$carrera[filas])                                   # la muestra respeta las cuotas

str(reg[, c("Ano", "Curso", "EstadoNota", "Grupo", "Nota", "Periodo")])

periodo <- factor(reg$Periodo)
class(periodo)
levels(periodo)

te <- sort(table(reg$EstadoNota), decreasing = TRUE)
te[te >= 5]                      # se omiten los estados con menos de 5 notas

te <- table(reg$EstadoNota)
p_apr <- (te["Aprobado"]) / sum(te)

n_grupo <- table(paste(toupper(reg$Curso), reg$Ano))  # notas por curso y año
mean(n_grupo < 5)                       # proporción de combinaciones con < 5

ng <- table(paste(toupper(reg$Curso), reg$Ano))
