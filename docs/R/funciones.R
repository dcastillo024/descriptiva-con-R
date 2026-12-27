# Funciones auxiliares del libro «Estadística descriptiva y probabilidad con R»
# (IS-231 Estadística Descriptiva, edición 2027). Solo usan R base.
# Cárguelas desde la carpeta del proyecto con:  source("R/funciones.R")

# ---------------------------------------------------------------------------
# Rutas y lectura del registro de notas
# ---------------------------------------------------------------------------

# Resolvedor de rutas: funciona desde la carpeta del proyecto o desde una subcarpeta
.p <- function(x) {
  base <- if (file.exists(file.path(".", x))) "." else ".."
  normalizePath(file.path(base, x), mustWork = FALSE)
}

# Registro de notas con las decisiones de depuración del capítulo 2.
# El archivo data/Record_Unificado_anonimo.csv se descarga de Moodle (no se publica).
cargar_registro <- function() {
  if (exists(".REG", envir = globalenv())) return(get(".REG", envir = globalenv()))
  ruta <- .p("data/Record_Unificado_anonimo.csv")
  if (!file.exists(ruta))
    stop("No se encontró data/Record_Unificado_anonimo.csv. Descárguelo de Moodle y guárdelo en la carpeta data/.")
  reg <- read.csv(ruta, encoding = "UTF-8")
  names(reg)[names(reg) == "Decripción_Carrera"] <- "Descripción_Carrera"   # nombre mal escrito en el original
  reg$Curso       <- toupper(trimws(reg$Curso))                             # códigos en mayúscula y sin espacios
  reg$carrera     <- sub("[0-9]+$", "", reg$Codigo_carrera)                 # TEO y TEOL01 -> TEO, TEOL
  reg$TipoPeriodo <- tolower(reg$TipoPeriodo)                               # variantes de escritura
  reg$EstadoNota[reg$EstadoNota == "Tutoria"] <- "Tutoría"
  reg$Ano[reg$Ano < 1985 | reg$Ano > 2026] <- NA                            # años imposibles
  assign(".REG", reg, envir = globalenv())
  reg
}

# Notas finales: aprobadas o reprobadas, con nota registrada
notas_finales <- function(reg = cargar_registro())
  subset(reg, EstadoNota %in% c("Aprobado", "Reprobado") & !is.na(Nota))

# ---------------------------------------------------------------------------
# Formato de números con coma decimal (para el texto de los informes)
# ---------------------------------------------------------------------------
f  <- function(x, d = 2) formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = "\u00a0")
pc <- function(x, d = 1) paste0(f(100 * x, d), " %")                    # porcentaje
fm <- function(x, d = 2) gsub(",", "{,}", f(x, d), fixed = TRUE)        # número dentro de una ecuación
ic <- function(a, b, d = 2) paste0("(", f(a, d), "; ", f(b, d), ")")    # intervalo

# ---------------------------------------------------------------------------
# Estilo de los gráficos del libro
# ---------------------------------------------------------------------------
COL <- c(azul = "#1F3864", oro = "#B58B2A", rojo = "#C0392B", verde = "#2E7D4F", gris = "#7F7F7F")
par_libro <- function() par(mar = c(4.2, 4.2, 2.2, 1), cex.axis = 0.9, las = 1, family = "sans")

# ---------------------------------------------------------------------------
# Privacidad (capítulos 1, 11 y 15)
# ---------------------------------------------------------------------------

# Oculta los conteos entre 1 y n_min - 1 antes de publicar una tabla
suprimir <- function(tabla, n_min = 5) {
  tabla[tabla > 0 & tabla < n_min] <- NA
  tabla
}

# Tamaño de la clase de equivalencia de cada registro según unos cuasi-identificadores
tam_clase <- function(datos, vars) {
  clave <- do.call(paste, c(datos[vars], sep = "|"))
  as.vector(table(clave)[clave])
}

# Proporción de registros únicos y en clases de menos de 5 (riesgo de reidentificación)
riesgo <- function(datos, vars) {
  k <- tam_clase(datos, vars)
  c(unicos = mean(k == 1), menos_de_5 = mean(k < 5))
}

# ---------------------------------------------------------------------------
# Medidas descriptivas (capítulos 3 a 7)
# ---------------------------------------------------------------------------

# Tabla de frecuencias absolutas, relativas y acumuladas
tabla_frec <- function(x, breaks = NULL, digits = 4) {
  if (!is.null(breaks)) x <- cut(x, breaks = breaks, right = FALSE, include.lowest = TRUE)
  f <- table(x, useNA = "ifany")
  data.frame(clase = names(f), f = as.vector(f), h = round(as.vector(f) / sum(f), digits),
             F = cumsum(as.vector(f)), H = round(cumsum(as.vector(f)) / sum(f), digits))
}

# Moda (todas, si hay empate)
moda <- function(x) {
  t <- table(x)
  names(t)[t == max(t)]       # devuelve todas las modas si hay empate (como texto)
}

# Coeficiente de variación (en %)
cv <- function(x) 100 * sd(x) / mean(x)

# Asimetría y curtosis en exceso por momentos (definición del capítulo 7)
g1 <- function(x) { d <- x - mean(x); mean(d^3) / mean(d^2)^1.5 }
g2 <- function(x) { d <- x - mean(x); mean(d^4) / mean(d^2)^2 - 3 }

# Ficha descriptiva completa de una variable cuantitativa (capítulo 7)
perfil <- function(x) {
  b <- boxplot.stats(x)
  c(n = length(x), media = mean(x), mediana = median(x), moda = as.numeric(moda(x)[1]),
    s = sd(x), RIC = IQR(x), CV = cv(x),
    Q1 = quantile(x, 0.25, names = FALSE), Q3 = quantile(x, 0.75, names = FALSE),
    g1 = g1(x), g2 = g2(x), atipicos = length(b$out), pct_atipicos = 100 * length(b$out) / length(x))
}

# ---------------------------------------------------------------------------
# Probabilidad (capítulos 10 a 14)
# ---------------------------------------------------------------------------

# Probabilidad de que al menos dos de n coincidan entre d valores (paradoja del cumpleaños)
p_coincidir <- function(n, d = 365) 1 - prod((d - 0:(n - 1)) / d)

# Teorema de Bayes: probabilidades a posteriori a partir de las a priori y las verosimilitudes
bayes <- function(priori, verosim) {
  conj <- priori * verosim
  conj / sum(conj)
}

# Valor predictivo positivo de una prueba o un clasificador
vpp <- function(prev, sens, esp) prev * sens / (prev * sens + (1 - prev) * (1 - esp))
