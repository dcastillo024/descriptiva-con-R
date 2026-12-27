# Capítulo 2 · Estadística descriptiva y probabilidad con R (IS-231, edición 2027)
# Código del capítulo, en el orden del libro. Ejecútelo desde la carpeta del proyecto,
# con R/funciones.R y data/Record_Unificado_anonimo.csv (descargado de Moodle).

source("R/funciones.R")


set.seed(2026)
reg0 <- read.csv(.p("data/Record_Unificado_anonimo.csv"), encoding = "UTF-8")
n_exacto <- sum(reg0$Curso == "IS231" & reg0$EstadoNota %in% c("Aprobado", "Reprobado"))
n_todos  <- sum(toupper(reg0$Curso) == "IS231" & reg0$EstadoNota %in% c("Aprobado", "Reprobado"))
n_minus  <- sum(reg0$Curso != toupper(reg0$Curso))

## install.packages("readxl")     # una sola vez (requiere Internet)
## library(readxl)                # en cada sesión en que se use

## install.packages("Rcmdr")
## library(Rcmdr)                 # abre la ventana de R Commander
## Commander()                    # la reabre si se cerró sin cerrar R

## getwd()                        # ¿dónde estoy?
## list.files("data")             # ¿qué archivos hay en la carpeta data?

n_estudiantes <- 180
curso <- "IS231"
n_estudiantes * 2

latencia <- c(112, 98, 105, 120, 101)       # milisegundos
length(latencia)
latencia / 1000                             # operación sobre cada elemento
latencia[2]                                 # segundo elemento
latencia[c(1, 3)]                           # primero y tercero
latencia[-1]                                # todos menos el primero

x <- c(80, 75, "sin nota", 92)
class(x)
as.numeric(x)                               # el texto se convierte en NA

notas <- c(85, 62, 90, 70, 45, 78)
notas < 70
sum(notas < 70)                             # cuántas son menores que 70
mean(notas < 70)                            # qué proporción

notas >= 70 & notas < 80                    # entre 70 y 79,99
estado <- c("Aprobado", "Retirado", "Reprobado", "Tutoría")
estado %in% c("Aprobado", "Reprobado")

## ?mean                          # ayuda de la función mean
## help.search("quantile")        # buscar funciones por tema

tickets <- data.frame(
  id        = 101:106,
  prioridad = c("alta", "baja", "media", "alta", "media", "baja"),
  categoria = c("red", "correo", "red", "acceso", "correo", "red"),
  horas     = c(5.5, 26, 3, 8.25, 4, 2.5)
)
tickets
str(tickets)

tickets$horas
mean(tickets$horas)
summary(tickets$horas)

tickets$categoria <- factor(tickets$categoria)
levels(tickets$categoria)                  # orden alfabético por defecto
table(tickets$categoria)

tickets$prioridad <- factor(tickets$prioridad, levels = c("baja", "media", "alta"), ordered = TRUE)
tickets$prioridad
table(tickets$prioridad)
tickets$prioridad >= "media"                # tiene sentido porque es ordinal

reg <- read.csv("data/Record_Unificado_anonimo.csv", encoding = "UTF-8")
dim(reg)
names(reg)

## library(readxl)
## reg_x <- read_excel("data/Record_Unificado_anonimo.xlsx", sheet = 1)

str(reg[, 1:6], vec.len = 1, nchar.max = 40)

names(reg)[names(reg) == "Decripción_Carrera"] <- "Descripción_Carrera"

reg[1, "Curso"]                                     # fila 1, columna Curso
reg[1:3, c("Curso", "EstadoNota", "Nota")]          # filas 1 a 3, tres columnas
nrow(reg[reg$Nota == 100 & !is.na(reg$Nota), ])     # filas con nota 100

is231 <- subset(reg, toupper(Curso) == "IS231" & EstadoNota %in% c("Aprobado", "Reprobado"))
nrow(is231)

head(is231[order(-is231$Nota), c("Ano", "Curso", "Nota")], 3)

reg$Curso   <- toupper(trimws(reg$Curso))
reg$carrera <- sub("[0-9]+$", "", reg$Codigo_carrera)    # quita sufijos numéricos: TEO2 -> TEO
reg$aprobo  <- ifelse(reg$Nota >= 70, "sí", "no")
table(reg$aprobo, useNA = "ifany")

colSums(is.na(reg))[colSums(is.na(reg)) > 0]       # columnas con NA
table(reg$EstadoNota[is.na(reg$Nota)])             # ¿qué notas faltan?

na_nota <- sum(is.na(reg$Nota)); na_ext <- sum(is.na(reg$NotaExt))

sapply(reg[, c("Descripción_curso", "TipoPeriodo", "CursoOptativo")], function(x) sum(x == ""))

v_desc <- sum(reg$Descripción_curso == ""); v_tp <- sum(reg$TipoPeriodo == "")
ambos <- sum(reg$Descripción_curso == "" & reg$TipoPeriodo == "")

table(reg$TipoPeriodo)
grep("Tutor", unique(reg$EstadoNota), value = TRUE)

reg$TipoPeriodo <- tolower(reg$TipoPeriodo)
reg$EstadoNota[reg$EstadoNota == "Tutoria"] <- "Tutoría"
table(reg$TipoPeriodo)

range(reg$Nota, na.rm = TRUE)
sort(unique(reg$Ano))[1:8]
reg$Ano[reg$Ano < 1985 | reg$Ano > 2026]

reg$Ano[reg$Ano < 1985 | reg$Ano > 2026] <- NA

fin <- subset(reg, EstadoNota %in% c("Aprobado", "Reprobado"))
table(nota_70_o_mas = fin$Nota >= 70, estado = fin$EstadoNota)

a_bajo <- sum(fin$EstadoNota == "Aprobado" & fin$Nota < 70)
r_alto <- sum(fin$EstadoNota == "Reprobado" & fin$Nota >= 70)
a_cero <- sum(fin$EstadoNota == "Aprobado" & fin$Nota == 0)

sum(duplicated(reg))

bit <- data.frame(
  Problema = c("Errata en el nombre de una columna", "Códigos de curso en minúsculas",
               "Tipo de período escrito de dos formas", "Estado «Tutoria» sin tilde",
               "Años imposibles", "Nombre de curso vacío", "Estado y nota contradictorios",
               "Filas idénticas", "Notas iguales a 0"),
  Regla = c("Renombrar a Descripción_Carrera", "Convertir a mayúsculas (toupper)",
            "Convertir a minúsculas (tolower)", "Unificar como «Tutoría»", "Marcar como NA",
            "Conservar; recuperar el nombre por código si se necesita",
            "Usar el estado para tasas y la nota para medidas; informar",
            "Conservar (no hay identificador)", "Conservar; analizar con y sin ceros si procede"),
  Filas = format(c(NA, n_minus, sum(reg0$TipoPeriodo == "CUATRIMESTRAL"), sum(reg0$EstadoNota == "Tutoria"),
                   sum(reg0$Ano < 1985 | reg0$Ano > 2026), v_desc, a_bajo + r_alto,
                   sum(duplicated(reg0)), sum(fin$Nota == 0)), big.mark = "\u00a0"))
bit$Filas[1] <- "—"
knitr::kable(bit, align = c("l", "l", "r"),
             caption = "Tabla 2.2. Bitácora de depuración del registro de notas. «Filas» indica cuántas filas afecta cada problema.")

## # ===========================================================
## # Análisis de notas de IS-231
## # Autor: ...   Fecha: ...
## # Datos: data/Record_Unificado_anonimo.csv (registro anonimizado)
## # ===========================================================
## 
## # 1. Paquetes y opciones -------------------------------------
## library(readxl)
## set.seed(2026)
## 
## # 2. Importación ---------------------------------------------
## reg <- read.csv("data/Record_Unificado_anonimo.csv", encoding = "UTF-8")
## 
## # 3. Depuración (ver bitácora) --------------------------------
## reg$Curso <- toupper(trimws(reg$Curso))
## 
## # 4. Análisis -------------------------------------------------
## # 5. Gráficos y tablas ----------------------------------------

reg <- read.csv("data/Record_Unificado_anonimo.csv", encoding = "UTF-8")

# Nombres y textos
names(reg)[names(reg) == "Decripción_Carrera"] <- "Descripción_Carrera"
reg$Curso       <- toupper(trimws(reg$Curso))
reg$carrera     <- sub("[0-9]+$", "", reg$Codigo_carrera)
reg$TipoPeriodo <- tolower(reg$TipoPeriodo)
reg$EstadoNota[reg$EstadoNota == "Tutoria"] <- "Tutoría"

# Valores imposibles
reg$Ano[reg$Ano < 1985 | reg$Ano > 2026] <- NA

# Notas finales: aprobadas y reprobadas con nota registrada
notas <- subset(reg, EstadoNota %in% c("Aprobado", "Reprobado") & !is.na(Nota))
dim(notas)
summary(notas$Nota)

nn <- nrow(notas)
