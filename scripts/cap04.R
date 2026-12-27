# Capítulo 4 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)
seis <- c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO")
nf6 <- subset(nf, carrera %in% seis)
apr <- sort(tapply(nf6$EstadoNota == "Aprobado", nf6$carrera, mean))
rep <- 1 - apr

nf6 <- subset(notas_finales(), carrera %in% c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO"))
apr <- sort(tapply(nf6$EstadoNota == "Aprobado", nf6$carrera, mean))   # tasa de aprobación
op <- par(mfrow = c(1, 2), mar = c(4, 4.2, 2.2, 0.5), las = 1, cex.axis = 0.8)
col_b <- ifelse(names(apr) == "ING", COL["rojo"], COL["azul"])
barplot(100 * apr, ylim = c(86, 96), xpd = FALSE, col = col_b, border = NA,
        ylab = "Aprobación (%)", main = "Eje desde 86 %", cex.main = 0.95); box(bty = "l")
barplot(100 * apr, ylim = c(0, 100), col = col_b, border = NA,
        ylab = "Aprobación (%)", main = "Eje desde 0 %", cex.main = 0.95)
par(op)

reg <- cargar_registro()
nf  <- notas_finales(reg)
f_c <- sort(table(nf$carrera))
f_c <- f_c[f_c >= 100]
par(mar = c(4.2, 5, 1, 1), las = 1, cex.axis = 0.85)
barplot(f_c / 1000, horiz = TRUE, col = COL["azul"], border = NA,
        xlab = "Notas finales (miles)")

cuota <- c(Navegador_A = 27, Navegador_B = 25, Navegador_C = 24.5, Navegador_D = 23.5)
op <- par(mfrow = c(1, 2), mar = c(1, 1, 1, 1), cex = 0.8)
pie(cuota, labels = c("A", "B", "C", "D"), col = c(COL["azul"], COL["oro"], COL["verde"], COL["gris"]),
    border = "white")
par(mar = c(4, 3.5, 1, 1), las = 1)
barplot(cuota, names.arg = c("A", "B", "C", "D"), col = COL["azul"], border = NA, ylab = "%")
par(op)

tk <- c(Red = 48, Acceso = 31, Correo = 22, Impresoras = 9, Hardware = 6, Otros = 4)
ac <- cumsum(tk) / sum(tk)

tk <- c(Red = 48, Acceso = 31, Correo = 22, Impresoras = 9, Hardware = 6, Otros = 4)
par(mar = c(4, 4.2, 1, 4.2), las = 1, cex.axis = 0.85)
x <- barplot(tk, col = COL["azul"], border = NA, ylim = c(0, sum(tk)), ylab = "Tickets")
lines(x, cumsum(tk), type = "b", pch = 16, col = COL["rojo"], lwd = 2)
axis(4, at = seq(0, sum(tk), length.out = 5), labels = paste0(seq(0, 100, 25), " %"))
abline(h = 0.8 * sum(tk), lty = 3, col = "grey50")

set.seed(2026)
lat <- round(rlnorm(40, log(180), 0.35))
br  <- seq(60, 360, by = 50)
op <- par(mfrow = c(1, 2), mar = c(4, 4, 1, 1), las = 1, cex.axis = 0.8)
h <- hist(lat, breaks = br, right = FALSE, col = "grey85", border = "white",
          main = "", xlab = "Tiempo de respuesta (ms)", ylab = "Frecuencia")
mc <- c(br[1] - 25, h$mids, br[length(br)] + 25)          # marcas con clases vacías en los extremos
lines(mc, c(0, h$counts, 0), type = "b", pch = 16, col = COL["rojo"], lwd = 2)
plot(br, c(0, cumsum(h$counts)) / 40, type = "b", pch = 16, col = COL["azul"], lwd = 2,
     xlab = "Tiempo de respuesta (ms)", ylab = "Frecuencia relativa acumulada", ylim = c(0, 1))
abline(h = 0.5, lty = 3);
par(op)

nota_ing <- nf$Nota[nf$carrera == "ING"]
op <- par(mfrow = c(1, 3), mar = c(4, 3.6, 2, 0.5), las = 1, cex.axis = 0.75)
for (a in c(10, 5, 1))
  hist(nota_ing, breaks = seq(0, 100, a), right = FALSE, include.lowest = TRUE,
       col = COL["azul"], border = NA, main = paste("Clases de", a), cex.main = 0.9,
       xlab = "Nota", ylab = "")
par(op)

cortes <- c(0, 60, 70, 80, 90, 100)
fi <- table(cut(nota_ing, cortes, right = FALSE, include.lowest = TRUE))
op <- par(mfrow = c(1, 2), mar = c(4, 4.4, 2, 0.5), las = 1, cex.axis = 0.8)
plot(NA, xlim = c(0, 100), ylim = c(0, max(fi)), xlab = "Nota", ylab = "Frecuencia",
     main = "Incorrecto", cex.main = 0.9)
rect(cortes[-6], 0, cortes[-1], fi, col = COL["rojo"], border = "white")
hist(nota_ing, breaks = cortes, right = FALSE, include.lowest = TRUE, freq = FALSE,
     col = COL["azul"], border = "white", main = "Correcto", cex.main = 0.9,
     xlab = "Nota", ylab = "Densidad")
par(op)

fi7 <- as.numeric(table(cut(nf$Nota[nf$carrera == "ING"], c(0, 60, 70, 80, 90, 100), right = FALSE, include.lowest = TRUE)))

stem(lat)

fallos <- c(0, 1, 0, 2, 0, 0, 1, 3, 0, 1, 0, 0, 2, 1, 0, 0, 0, 1, 5, 0, 1, 0, 2, 0, 0, 1, 0, 0, 1, 0)
par(mar = c(4, 1, 0.5, 1), cex.axis = 0.85)
stripchart(fallos, method = "stack", pch = 16, col = COL["azul"], offset = 0.6, at = 0.1,
           xlab = "Pruebas fallidas en la noche", xlim = c(0, 5))

anual <- subset(nf, Ano >= 1990 & Ano <= 2025)
n_ano <- table(anual$Ano)
r_ano <- tapply(anual$EstadoNota == "Reprobado", anual$Ano, mean)
op <- par(mfrow = c(2, 1), mar = c(2.5, 4.4, 1, 1), las = 1, cex.axis = 0.8)
plot(as.numeric(names(n_ano)), as.numeric(n_ano) / 1000, type = "o", pch = 16, cex = 0.6,
     col = COL["azul"], lwd = 2, xlab = "", ylab = "Notas (miles)", ylim = c(0, 6.5))
plot(as.numeric(names(r_ano)), 100 * r_ano, type = "o", pch = 16, cex = 0.6,
     col = COL["rojo"], lwd = 2, xlab = "", ylab = "Reprobación (%)", ylim = c(0, 15))
par(op)

an <- subset(nf, Ano >= 1990 & Ano <= 2025); na_ <- table(an$Ano); ra <- tapply(an$EstadoNota == "Reprobado", an$Ano, mean)

op <- par(mfrow = c(1, 2), mar = c(3, 4.2, 1, 0.5), las = 1, cex.axis = 0.75)
sel <- names(n_ano) %in% as.character(2013:2016)
plot(2013:2016, as.numeric(n_ano[sel]), type = "o", pch = 16, col = COL["rojo"], lwd = 2.5,
     xlab = "", ylab = "Notas", xaxt = "n"); axis(1, at = 2013:2016)
plot(as.numeric(names(n_ano)), as.numeric(n_ano), type = "l", col = COL["azul"], lwd = 1.5,
     ylim = c(0, 40000), xlab = "", ylab = "Notas")
par(op)

library(ggplot2)
seis <- c("ADMN", "EDUC", "ENFE", "ING", "PSIC", "TEO")
tasas <- aggregate(reprobo ~ carrera,
                   data = transform(subset(nf, carrera %in% seis), reprobo = EstadoNota == "Reprobado"),
                   FUN = mean)
ggplot(tasas, aes(x = reorder(carrera, reprobo), y = 100 * reprobo)) +
  geom_col(fill = "#1F3864") +
  coord_flip() +
  labs(x = NULL, y = "Notas finales reprobadas (%)") +
  theme_minimal(base_size = 11)
