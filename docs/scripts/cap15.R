# Capítulo 15 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg <- cargar_registro()
nf  <- notas_finales(reg)

op <- par(mar = c(0, 0, 0, 0))
plot(NA, xlim = c(0, 16), ylim = c(0, 4), axes = FALSE, xlab = "", ylab = "")
et <- c("Pregunta", "Datos", "Plan", "Depuración", "Exploración", "Modelo", "Comunicación", "Decisión")
xc <- seq(1, 15, length.out = 8)
for (i in 1:8) {
  rect(xc[i] - 0.85, 1.6, xc[i] + 0.85, 2.4, col = adjustcolor(if (i %in% c(1, 8)) COL["oro"] else COL["azul"], 0.25), border = COL["azul"])
  text(xc[i], 2, et[i], cex = 0.68)
  if (i < 8) arrows(xc[i] + 0.88, 2, xc[i + 1] - 0.88, 2, length = 0.06, col = COL["azul"])
}
arrows(xc[5], 1.55, xc[1], 1.55, length = 0.06, lty = 3, col = COL["gris"], code = 2)
arrows(xc[5], 2.45, xc[4], 2.9, length = 0.06, lty = 3, col = COL["gris"])
text(xc[3], 1.1, "volver a la pregunta (declarado)", cex = 0.65, col = COL["gris"])
par(op)

## library(shiny)
## N_MIN <- 5
## ui <- fluidPage(
##   selectInput("carrera", "Carrera", choices = sort(unique(nf$carrera))),
##   selectInput("periodo", "Periodo", choices = 1:3),
##   plotOutput("histo"), textOutput("aviso")
## )
## server <- function(input, output) {
##   datos <- reactive(subset(nf, carrera == input$carrera & Periodo == input$periodo))
##   output$histo <- renderPlot({
##     d <- datos()
##     validate(need(nrow(d) >= N_MIN, "Vista suprimida: menos de 5 registros."))
##     hist(d$Nota, main = "", xlab = "Nota")
##   })
## }
## shinyApp(ui, server)

ed <- subset(nf, carrera == "EDUC" & !is.na(Ano))
n_ano <- table(ed$Ano)
tasa_ano <- tapply(ed$EstadoNota == "Reprobado", ed$Ano, mean)
anos_ok <- as.numeric(names(n_ano)[n_ano >= 100])
serie <- data.frame(ano = anos_ok, n = as.vector(n_ano[as.character(anos_ok)]), tasa = as.vector(tasa_ano[as.character(anos_ok)]))
range(serie$ano); nrow(serie)
round(head(serie, 14), 3)

par_libro()
plot(serie$ano, 100 * serie$tasa, type = "b", pch = 19, col = COL["azul"], xlab = "Año", ylab = "Reprobación (%)")
abline(v = 2000.5, lty = 2, col = COL["gris"])

m_todo <- lm(tasa ~ ano, data = serie)
round(c(pendiente_por_decada = 10 * unname(coef(m_todo)[2]), r = cor(serie$ano, serie$tasa)), 4)

ed_todo <- subset(reg, carrera == "EDUC" & !is.na(Ano))
epoca <- ifelse(ed_todo$Ano <= 2000, "hasta 2000", "desde 2001")
estados <- c("Aprobado", "Reprobado", "Retirado", "Tutoría", "Suficiencia")
table(epoca, ed_todo$EstadoNota)[, estados]   # celdas en 0 o con al menos 5 casos

ep_rep <- tapply(ed_todo$EstadoNota %in% c("Reprobado", "Retirado", "Tutoría"), epoca, sum)
ep_n <- table(epoca)

s01 <- subset(serie, ano >= 2001)
m01 <- lm(tasa ~ ano, data = s01)
round(c(pendiente_por_decada = 10 * unname(coef(m01)[2]), r = cor(s01$ano, s01$tasa), R2 = summary(m01)$r.squared), 4)
dec <- cut(ed$Ano, c(2000, 2010, 2020, 2026), labels = c("2001-2010", "2011-2020", "2021-2025"), right = TRUE)
round(tapply(ed$EstadoNota == "Reprobado", dec, mean), 4)

s01 <- subset(serie, ano >= 2001); m01 <- lm(tasa ~ ano, data = s01)
dec <- cut(ed$Ano, c(2000, 2010, 2020, 2026), labels = c("2001-2010", "2011-2020", "2021-2025"), right = TRUE)
t_dec <- tapply(ed$EstadoNota == "Reprobado", dec, mean)
m_todo <- lm(tasa ~ ano, data = serie)

y <- nf$Nota; mu <- mean(y)
set.seed(2026)
cubre <- replicate(2000, {
  x <- sample(y, 50)
  ee <- sd(x) / sqrt(50)
  (mean(x) - 2 * ee <= mu) & (mu <= mean(x) + 2 * ee)
})
mean(cubre)                     # proporción de intervalos que contienen la media real

y <- nf$Nota; mu <- mean(y); set.seed(2026)
cubre <- replicate(2000, { x <- sample(y, 50); ee <- sd(x) / sqrt(50); (mean(x) - 2 * ee <= mu) & (mu <= mean(x) + 2 * ee) })
