# =============================================================================
# Examen E3 (Parte B) - Herramienta de riesgo de una cartera
# Nombre: Martina Hernández   RUT: 21007567-4
#
# Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
#
# Une las piezas de los desafíos (en piezas/): desafio4.R (riesgo y backtest del VaR),
# desafio5.R (cobertura con opciones y riesgo de tasas) y desafio6.R (habilidad o suerte
# con Newey–West y GARCH). Cada pieza se ejecuta sin cambios en una carpeta de trabajo
# temporal con una copia de los datos y la cartera del RUT pedido.
# Escribe: <carpeta_salida>/resultados_E3.csv (30 métricas) y, en
# <carpeta_salida>/detalle/, las salidas completas de cada pieza y sus registros.
# No modifica la carpeta de datos. Requiere R y el paquete data.table.
# =============================================================================

# -----------------------------------------------------------------------------
# PASO 1. Argumentos y rutas ----
# -----------------------------------------------------------------------------
# Carpeta donde está este archivo (las piezas están en piezas/ junto a él).
# Con Rscript viene en --file=; con Source en RStudio, en la variable ofile de source().
arg_file <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
ofile <- NULL
for (f in rev(sys.frames())) if (!is.null(f$ofile)) { ofile <- f$ofile; break }
raiz <- if (length(arg_file)) dirname(normalizePath(sub("^--file=", "", arg_file[1]))) else
        if (!is.null(ofile)) dirname(normalizePath(ofile)) else getwd()

args <- commandArgs(trailingOnly = TRUE)
# Con Source en RStudio (sin argumentos): base_E3 junto al repositorio, mi RUT y salida/
if (length(args) == 0 && interactive()) {
  args <- c(file.path(raiz, "..", "base_E3"), "21007567-4", file.path(raiz, "salida"))
}
if (length(args) != 3) {
  stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>", call. = FALSE)
}
datos  <- normalizePath(args[1], mustWork = TRUE)
rut    <- args[2]
salida <- args[3]
dir.create(salida, showWarnings = FALSE, recursive = TRUE)
salida <- normalizePath(salida, mustWork = TRUE)
piezas <- file.path(raiz, "piezas")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")

ver <- function(...) cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")
ver("Datos:", datos, "| RUT:", rut, "| Salida:", salida)

# -----------------------------------------------------------------------------
# PASO 2. Cartera del RUT ----
# El RUT se compara sin puntos, sin espacios y con la K en mayúscula, para aceptar
# 21.007.567-4 o 21007567-4.
# -----------------------------------------------------------------------------
limpiar_rut <- function(x) toupper(gsub("[. ]", "", x))
cart_todas <- read.csv(file.path(datos, "carteras_E3.csv"), colClasses = "character")
cart <- cart_todas[limpiar_rut(cart_todas$rut) == limpiar_rut(rut), c("id", "peso")]
if (nrow(cart) == 0) stop("El RUT ", rut, " no está en carteras_E3.csv", call. = FALSE)
ver("Cartera:", nrow(cart), "emisores | suma de pesos =", sum(as.numeric(cart$peso)))

# -----------------------------------------------------------------------------
# PASO 3. Carpeta de trabajo temporal: copia de los datos + cartera.csv ----
# Las piezas leen y escriben en su carpeta actual; así la carpeta de datos queda intacta.
# -----------------------------------------------------------------------------
trabajo <- file.path(tempdir(), paste0("E3_", format(Sys.time(), "%Y%m%d%H%M%S")))
dir.create(trabajo, recursive = TRUE)
archivos <- list.files(datos, pattern = "\\.csv$", full.names = TRUE)
archivos <- archivos[basename(archivos) != "cartera.csv"]
stopifnot(all(file.copy(archivos, trabajo)))
write.csv(cart, file.path(trabajo, "cartera.csv"), row.names = FALSE, quote = FALSE)

# -----------------------------------------------------------------------------
# PASO 4. Ejecutar las tres piezas ----
# -----------------------------------------------------------------------------
detalle <- file.path(salida, "detalle")
dir.create(detalle, showWarnings = FALSE)
correr <- function(pieza) {
  ver("Ejecutando", pieza, "...")
  log <- file.path(detalle, sub("\\.R$", ".log", pieza))
  dir_ant <- setwd(trabajo); on.exit(setwd(dir_ant))
  st <- system2(rscript, shQuote(file.path(piezas, pieza)), stdout = log, stderr = log)
  if (st != 0) stop(pieza, " terminó con error; ver ", log, call. = FALSE)
}
for (p in c("desafio4.R", "desafio5.R", "desafio6.R")) correr(p)

salidas <- c("riesgo.csv", "calidad_datos.csv", "backtest.csv",
             "resultados_D5.csv", "calidad_tasas.csv", "resultados_D6.csv", "calidad_D6.csv")
invisible(file.copy(file.path(trabajo, salidas), detalle, overwrite = TRUE))

# -----------------------------------------------------------------------------
# PASO 5. Las 30 métricas del examen, en el orden de metricas_E3.csv ----
# -----------------------------------------------------------------------------
leer <- function(a) { x <- read.csv(file.path(trabajo, a)); setNames(as.numeric(x$valor), x$metrica) }
d4 <- leer("riesgo.csv"); d5 <- leer("resultados_D5.csv"); d6 <- leer("resultados_D6.csv")

m4 <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL",
        "BT_INCUMPL_HIST", "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO")
m5 <- c("R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
        "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL")
m6 <- c("T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA",
        "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
res <- data.frame(metrica = c(m4, m5, m6), valor = c(d4[m4], d5[m5], d6[m6]))
if (anyNA(res$valor)) stop("Faltan métricas: ", paste(res$metrica[is.na(res$valor)], collapse = ", "), call. = FALSE)

write.csv(res, file.path(salida, "resultados_E3.csv"), row.names = FALSE, quote = FALSE)
unlink(trabajo, recursive = TRUE)

print(res, digits = 6, row.names = FALSE)
ver("Listo:", file.path(salida, "resultados_E3.csv"))
