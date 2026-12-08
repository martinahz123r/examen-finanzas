# =============================================================================
# Desafío 6 - Pieza 5 de la maqueta: ¿habilidad o suerte? ¿Qué modelo de riesgo
# pronostica mejor?
# Nombre: Martina Hernández   RUT: 21007567-4
#
# Uso: Rscript desafio6.R   (en la carpeta con las seis bases del D4, cartera.csv,
#                            tbill_3m.csv y parametros_D6.csv)
# Escribe: resultados_D6.csv (25 métricas) y calidad_D6.csv (4 indicadores)
# =============================================================================

suppressPackageStartupMessages(library(data.table))

# -----------------------------------------------------------------------------
# PASO 1. Funciones de lectura robustas (las del D4 y D5) ----
# Los archivos pueden venir con ";"+coma decimal o con ","+punto, y las fechas
# en dd/mm/aaaa, dd-mm-aaaa o aaaa-mm-dd.
# -----------------------------------------------------------------------------
leer <- function(archivo) {
  cabecera <- readLines(archivo, n = 1, warn = FALSE)
  if (grepl(";", cabecera)) {
    fread(archivo, sep = ";", dec = ",", colClasses = "character")
  } else {
    fread(archivo, sep = ",", dec = ".", colClasses = "character")
  }
}

# Para archivos chicos: ignora líneas vacías y comentarios antes de leer
leer_limpio <- function(archivo) {
  lineas <- readLines(archivo, warn = FALSE, encoding = "UTF-8")
  lineas <- sub("^\ufeff", "", lineas)
  lineas <- lineas[!grepl("^\\s*#", lineas) & nzchar(trimws(lineas))]
  if (grepl(";", lineas[1])) {
    fread(text = lineas, sep = ";", dec = ",", colClasses = "character", header = TRUE)
  } else {
    fread(text = lineas, sep = ",", dec = ".", colClasses = "character", header = TRUE)
  }
}

a_numero <- function(x) suppressWarnings(as.numeric(gsub(",", ".", trimws(x), fixed = TRUE)))

a_fecha <- function(x) {
  x <- trimws(x)
  out <- as.IDate(rep(NA_integer_))[seq_along(x)]
  iso <- grepl("^\\d{4}-\\d{2}-\\d{2}$", x)
  barra <- grepl("^\\d{2}/\\d{2}/\\d{4}$", x)
  guion <- grepl("^\\d{2}-\\d{2}-\\d{4}$", x)
  out[iso] <- as.IDate(x[iso], format = "%Y-%m-%d")
  out[barra] <- as.IDate(x[barra], format = "%d/%m/%Y")
  out[guion] <- as.IDate(x[guion], format = "%d-%m-%Y")
  out
}

a_fecha_rapida <- function(x) { u <- unique(x); a_fecha(u)[match(x, u)] }

# Fechas del proveedor de EE.UU.: vienen como mm/dd/aaaa (FRED), no dd/mm/aaaa.
# Se decide el orden mirando todo el archivo: si algún primer número pasa de 12,
# el orden es día/mes; si no, mes/día. También acepta aaaa-mm-dd, aaaa/mm/dd y aaaammdd.
a_fecha_proveedor <- function(x) {
  x <- trimws(gsub('"', "", x))
  out <- as.IDate(rep(NA_integer_))[seq_along(x)]
  iso <- grepl("^\\d{4}[-/]\\d{1,2}[-/]\\d{1,2}$", x)
  out[iso] <- as.IDate(gsub("/", "-", x[iso]), format = "%Y-%m-%d")
  compacta <- grepl("^\\d{8}$", x)
  out[compacta] <- as.IDate(x[compacta], format = "%Y%m%d")
  us <- grepl("^\\d{1,2}[-/.]\\d{1,2}[-/.]\\d{4}$", x)
  if (any(us)) {
    p <- tstrsplit(x[us], "[-/.]")
    a <- as.integer(p[[1]]); b <- as.integer(p[[2]]); y <- as.integer(p[[3]])
    dia_primero <- any(a > 12) && !any(b > 12)
    mes <- if (dia_primero) b else a
    dia <- if (dia_primero) a else b
    out[us] <- as.IDate(sprintf("%04d-%02d-%02d", y, mes, dia), format = "%Y-%m-%d")
  }
  out
}

# Muestra en la consola lo que calculó cada paso
ver <- function(...) cat(">>", ..., "\n")

# -----------------------------------------------------------------------------
# PASO 2. Parámetros ----
# -----------------------------------------------------------------------------
par <- leer_limpio("parametros_D6.csv")
setnames(par, tolower(trimws(names(par))))
inicio   <- a_fecha(par$inicio)
fin_est  <- a_fecha(par$fin_estimacion)
alfa     <- a_numero(par$alfa)
v        <- as.integer(a_numero(par$ventana))
lambda   <- a_numero(par$lambda)
a_d4     <- a_numero(par$garch_alfa_d4)
b_d4     <- a_numero(par$garch_beta_d4)

ver("PASO 2 | inicio =", format(inicio), "| fin_estimacion =", format(fin_est), "| alfa =", alfa,
    "| ventana =", v, "| lambda =", lambda, "| GARCH D4 a =", a_d4, "b =", b_d4)

# -----------------------------------------------------------------------------
# PASO 3. Bases del D4 y lector del D4 (reglas 1 a 7) ----
# -----------------------------------------------------------------------------
maestro <- leer("maestro_emisores.csv")
maestro[, `:=`(desde = a_fecha(desde), hasta = a_fecha(hasta))]

scl <- leer("precios_SCL.csv")
setnames(scl, c("fecha", "ticker", "cierre", "volumen", "version"))
nyc <- leer("precios_NYC.csv")
setnames(nyc, c("fecha", "ticker", "cierre", "volumen", "version"))

tc <- leer("tipo_cambio.csv")
setnames(tc, c("fecha", "clp_por_usd"))
tc[, `:=`(fecha = a_fecha(fecha), clp_por_usd = a_numero(clp_por_usd))]

eventos <- leer("eventos_corporativos.csv")
eventos[, `:=`(fecha = a_fecha(fecha), valor = a_numero(valor), tipo = toupper(trimws(tipo)))]

salidas <- leer("salidas_de_bolsa.csv")
salidas[, `:=`(ultimo_dia = a_fecha(ultimo_dia), retorno_final = a_numero(retorno_final))]

cartera <- leer("cartera.csv")
cartera[, peso := a_numero(peso)]

# Regla 1: días del fondo = toda fecha que aparece en cualquiera de las dos bolsas
precios <- rbind(scl[, bolsa := "SCL"], nyc[, bolsa := "NYC"])
rm(scl, nyc); invisible(gc())
precios[, `:=`(fecha = a_fecha_rapida(fecha), cierre = a_numero(cierre),
               version = as.integer(version), volumen = NULL)]
dias_fondo <- sort(unique(precios$fecha))

# Regla 2: si un par fecha-ticker se repite, vale la versión más alta
setorder(precios, ticker, fecha, -version)
precios <- unique(precios, by = c("ticker", "fecha"))

# Regla 3: ticker -> id según la vigencia del maestro
precios[, fecha2 := fecha]
precios <- maestro[, .(ticker, id, desde, hasta)][
  precios, on = .(ticker, desde <= fecha, hasta >= fecha2), nomatch = NULL,
  .(id, ticker = i.ticker, fecha = i.fecha, cierre, bolsa)]

# Regla 4: salidas de bolsa
precios <- salidas[, .(id, ultimo_dia)][precios, on = "id"]
precios <- precios[is.na(ultimo_dia) | fecha <= ultimo_dia][, ultimo_dia := NULL]
idx <- findInterval(as.integer(salidas$ultimo_dia), as.integer(dias_fondo)) + 1L
salidas[, fecha_salida := dias_fondo[ifelse(idx <= length(dias_fondo), idx, NA)]]

# Regla 5: tipo de cambio, último valor anterior
setkey(tc, fecha)
tc_fondo <- tc[J(dias_fondo), roll = TRUE, .(fecha = dias_fondo, X = clp_por_usd)]

# Eventos corporativos al id vigente en su fecha
eventos[, fecha2 := fecha]
eventos <- maestro[, .(ticker, id, desde, hasta)][
  eventos, on = .(ticker, desde <= fecha, hasta >= fecha2), nomatch = NULL,
  .(id, fecha = i.fecha, tipo, valor)]
ev_dia <- eventos[, .(k = prod(valor[tipo == "SPLIT"]),
                      D = sum(valor[tipo == "DIVIDENDO"])), by = .(id, fecha)]

# Regla 6: retorno total en USD de cada emisor
precios <- ev_dia[precios, on = .(id, fecha)]
precios[is.na(k), k := 1]
precios[is.na(D), D := 0]
precios <- tc_fondo[precios, on = "fecha"]
precios[bolsa == "NYC", X := 1]
setorder(precios, id, fecha)
precios[, r := ((cierre * k + D) / X) / (shift(cierre) / shift(X)) - 1, by = id]
ret <- precios[!is.na(r), .(id, fecha, r)]
ret <- rbind(ret, salidas[!is.na(fecha_salida), .(id, fecha = fecha_salida, r = retorno_final)])
rm(precios); invisible(gc())

# Regla 7: cartera; índice de mercado equiponderado con todos los emisores
base <- data.table(fecha = dias_fondo)
rp <- ret[cartera, on = "id", nomatch = NULL][, .(rp = sum(peso * r)), by = fecha]
rm_dia <- ret[, .(rm = mean(r)), by = fecha]
serie <- rp[rm_dia[base, on = "fecha"], on = "fecha"]
serie[is.na(rp), rp := 0]
serie[is.na(rm), rm := 0]
serie <- serie[fecha >= inicio]
setorder(serie, fecha)

ver("PASO 3 | días desde inicio =", nrow(serie), "| desde", format(min(serie$fecha)),
    "hasta", format(max(serie$fecha)), "| retorno medio cartera =", round(mean(serie$rp), 6),
    "| mercado =", round(mean(serie$rm), 6))

# -----------------------------------------------------------------------------
# PASO 4. Archivo nuevo: tbill_3m.csv tal como lo publica el proveedor (regla B) ----
# Problemas que se revisan: fechas mm/dd/aaaa, "." como dato faltante, tasa anual
# en %, filas vacías, fechas desordenadas o repetidas, y días sin cotización.
# -----------------------------------------------------------------------------
lineas_tb <- sub("^\ufeff", "", readLines("tbill_3m.csv", warn = FALSE, encoding = "UTF-8"))
# Filas de datos = todas las líneas menos el encabezado (como cuenta probar_mi_entrega6.R);
# una línea vacía cuenta como fila sin dato
FILAS_TBILL <- length(lineas_tb) - 1L
LINEAS_VACIAS_TBILL <- sum(!nzchar(trimws(lineas_tb[-1])))
lineas_tb <- lineas_tb[nzchar(trimws(lineas_tb))]
sep_tb <- if (grepl(";", lineas_tb[1])) ";" else ","
tb <- fread(text = lineas_tb, sep = sep_tb, colClasses = "character", header = TRUE)
# Por posición: 1.a columna = fecha, 2.a = tasa (FRED a veces la llama observation_date)
setnames(tb, 1:2, c("DATE", "DTB3"))

tb[, fecha := a_fecha_proveedor(DATE)]
valor_txt <- trimws(gsub('["%]', "", tb$DTB3))
if (sep_tb == ";") valor_txt <- gsub(",", ".", valor_txt, fixed = TRUE)
tb[, tasa := suppressWarnings(as.numeric(valor_txt))]
TBILL_FALTANTES <- tb[is.na(tasa), .N] + LINEAS_VACIAS_TBILL

# Cotizaciones válidas; si una fecha se repite, vale la última fila del archivo
tb_ok <- tb[!is.na(tasa) & !is.na(fecha), .(fila = .I, fecha, tasa)]
tb_ok <- tb_ok[order(fecha, -fila)][!duplicated(fecha)][, fila := NULL]
setkey(tb_ok, fecha)

FECHAS_TBILL_ILEGIBLES <- tb[is.na(fecha), .N]
FECHAS_TBILL_REPETIDAS <- tb[!is.na(tasa) & !is.na(fecha), sum(duplicated(fecha))]

# Para cada día del fondo: última cotización válida en o antes de esa fecha
serie[, tbill_pct := tb_ok[J(serie$fecha), roll = TRUE]$tasa]
DIAS_FONDO_SIN_TBILL <- sum(!(serie$fecha %in% tb_ok$fecha))
DIAS_SIN_TBILL_PREVIA <- sum(is.na(serie$tbill_pct))
if (DIAS_SIN_TBILL_PREVIA > 0) {
  # Solo si el archivo empieza después del fondo: se usa la primera cotización disponible
  serie[is.na(tbill_pct), tbill_pct := tb_ok$tasa[1]]
}
serie[, rf := tbill_pct / 100 / 252]
serie[, `:=`(e = rp - rf, em = rm - rf)]

ver("PASO 4 | FILAS_TBILL =", FILAS_TBILL, "| TBILL_FALTANTES =", TBILL_FALTANTES,
    "| fechas ilegibles =", FECHAS_TBILL_ILEGIBLES, "| fechas repetidas =", FECHAS_TBILL_REPETIDAS,
    "| DIAS_FONDO_SIN_TBILL =", DIAS_FONDO_SIN_TBILL, "| días sin cotización previa =", DIAS_SIN_TBILL_PREVIA,
    "| tasa mín/máx (%) =", min(tb_ok$tasa), "/", max(tb_ok$tasa))

# -----------------------------------------------------------------------------
# PASO 5. Muestras: dentro (DM) y fuera de muestra (FM) (regla A) ----
# -----------------------------------------------------------------------------
dm <- serie$fecha <= fin_est
fm <- serie$fecha > fin_est
n  <- sum(dm)
RF_PROMEDIO_PCT <- mean(serie$tbill_pct[dm])

ver("PASO 5 | N_IS =", n, "| N_OOS =", sum(fm), "| RF_PROMEDIO_PCT =", round(RF_PROMEDIO_PCT, 4))

# -----------------------------------------------------------------------------
# PASO 6. ¿Habilidad o suerte? Media del exceso con t clásico y Newey–West (regla C) ----
# -----------------------------------------------------------------------------
L_nw <- function(n) floor(4 * (n / 100)^(2 / 9))

# Varianza de largo plazo de Newey–West (pesos de Bartlett, 1/n en las autocovarianzas)
var_nw <- function(x, L) {
  n <- length(x); d <- x - mean(x)
  V <- sum(d^2) / n
  if (L > 0) for (j in 1:L) V <- V + 2 * (1 - j / (L + 1)) * sum(d[(j + 1):n] * d[1:(n - j)]) / n
  V
}

e_dm  <- serie$e[dm]
em_dm <- serie$em[dm]
L <- L_nw(n)

MEDIA_EXCESO <- mean(e_dm)
T_CLASICO    <- MEDIA_EXCESO / (sd(e_dm) / sqrt(n))
T_NW         <- MEDIA_EXCESO / sqrt(var_nw(e_dm, L) / n)

ver("PASO 6 | MEDIA_EXCESO =", signif(MEDIA_EXCESO, 6), "| T_CLASICO =", round(T_CLASICO, 3),
    "| L =", L, "| T_NW =", round(T_NW, 3))

# -----------------------------------------------------------------------------
# PASO 7. Alfa y beta por MCO con errores estándar clásico y Newey–West (regla C) ----
# -----------------------------------------------------------------------------
X   <- cbind(1, em_dm)
XtX_inv <- solve(crossprod(X))
coef <- drop(XtX_inv %*% crossprod(X, e_dm))
u   <- drop(e_dm - X %*% coef)

se_clasico <- sqrt(diag(sum(u^2) / (n - 2) * XtX_inv))

S <- crossprod(X * u)                                  # sum u_t^2 x_t x_t'
if (L > 0) for (j in 1:L) {
  G <- crossprod(X[(j + 1):n, , drop = FALSE] * u[(j + 1):n],
                 X[1:(n - j), , drop = FALSE] * u[1:(n - j)])   # sum u_t u_{t-j} x_t x_{t-j}'
  S <- S + (1 - j / (L + 1)) * (G + t(G))
}
se_nw <- sqrt(diag(XtX_inv %*% S %*% XtX_inv))

ALFA_ANUAL     <- 252 * coef[1]
BETA           <- coef[2]
T_ALFA_CLASICO <- coef[1] / se_clasico[1]
T_ALFA_NW      <- coef[1] / se_nw[1]
T_BETA_NW      <- coef[2] / se_nw[2]

ver("PASO 7 | ALFA_ANUAL =", round(ALFA_ANUAL, 5), "| BETA =", round(BETA, 4),
    "| t alfa clásico =", round(T_ALFA_CLASICO, 3), "| t alfa NW =", round(T_ALFA_NW, 3),
    "| t beta clásico =", round(coef[2] / se_clasico[2], 3), "| t beta NW =", round(T_BETA_NW, 3))

# -----------------------------------------------------------------------------
# PASO 8. GARCH(1,1) por grilla dentro de muestra, sobre r_t (regla D) ----
# sigma2_1 = s0 y sigma2_t = omega + a r_{t-1}^2 + b sigma2_{t-1}, omega = (1-a-b) s0
# -----------------------------------------------------------------------------
r    <- serie$rp
N    <- length(r)
r_dm <- r[dm]
s0   <- var(r_dm)

# Varianzas condicionales para varios pares (a, b) a la vez, días 1..m (m+1 = mañana)
varianzas <- function(r, a, b, s0, m = length(r)) {
  s2 <- matrix(NA_real_, m, length(a))
  s2[1, ] <- s0
  w <- (1 - a - b) * s0
  if (m >= 2) for (t in 2:m) s2[t, ] <- w + a * r[t - 1]^2 + b * s2[t - 1, ]
  s2
}
logver <- function(r, s2) -0.5 * colSums(log(2 * pi) + log(s2) + r^2 / s2)

grilla <- CJ(a = round(seq(0.01, 0.30, by = 0.01), 2), b = round(seq(0.50, 0.98, by = 0.01), 2))
grilla <- grilla[round(a + b, 10) < 0.995]
setorder(grilla, a, b)
grilla[, ll := logver(r_dm, varianzas(r_dm, a, b, s0))]
mejor <- grilla[which.max(ll)]               # which.max se queda con el primero si empatan

GARCH_ALFA         <- mejor$a
GARCH_BETA         <- mejor$b
GARCH_PERSISTENCIA <- GARCH_ALFA + GARCH_BETA
GARCH_VIDA_MEDIA   <- log(0.5) / log(GARCH_PERSISTENCIA)
GARCH_LOGVER       <- mejor$ll
LOGVER_D4          <- logver(r_dm, varianzas(r_dm, a_d4, b_d4, s0))

s2_rm <- function(r, lambda, s0, m = length(r)) {
  s2 <- numeric(m); s2[1] <- s0
  if (m >= 2) for (t in 2:m) s2[t] <- lambda * s2[t - 1] + (1 - lambda) * r[t - 1]^2
  s2
}
LOGVER_RM <- logver(r_dm, matrix(s2_rm(r_dm, lambda, s0)))

borde <- c(GARCH_ALFA %in% c(0.01, 0.30), GARCH_BETA %in% c(0.50, 0.98),
           round(GARCH_PERSISTENCIA, 10) >= 0.99 - 1e-9)
ver("PASO 8 | s0 =", signif(s0, 6), "| a =", GARCH_ALFA, "| b =", GARCH_BETA,
    "| persistencia =", GARCH_PERSISTENCIA, "| vida media =", round(GARCH_VIDA_MEDIA, 2), "días")
ver("PASO 8 | logver: estimado =", round(GARCH_LOGVER, 2), "| D4 =", round(LOGVER_D4, 2),
    "| RiskMetrics =", round(LOGVER_RM, 2),
    "| ¿borde de la grilla? (a, b, a+b>=0,99):", paste(borde, collapse = ", "))

# -----------------------------------------------------------------------------
# PASO 9. Validación fuera de muestra: QLIKE y Kupiec (regla E) ----
# Pronóstico del día t solo con información hasta t-1. Las recursiones parten el
# primer día de la muestra con s0 (de DM) y los parámetros quedan fijos.
# -----------------------------------------------------------------------------
h_garch <- drop(varianzas(r, GARCH_ALFA, GARCH_BETA, s0, N + 1))   # incluye el día N+1
h_rm    <- s2_rm(r, lambda, s0)
h_hist  <- rep(NA_real_, N)
for (t in which(fm)) h_hist[t] <- var(r[max(1, t - v):(t - 1)])

qlike <- function(h, r) mean(log(h) + r^2 / h)
QLIKE_HIST  <- qlike(h_hist[fm], r[fm])
QLIKE_EWMA  <- qlike(h_rm[fm], r[fm])
QLIKE_GARCH <- qlike(h_garch[1:N][fm], r[fm])
MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))

xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))
kupiec <- function(I, p) {
  T1 <- length(I); x <- sum(I); pi_hat <- x / T1
  lr <- -2 * (xlogy(T1 - x, 1 - p) + xlogy(x, p) -
              xlogy(T1 - x, 1 - pi_hat) - xlogy(x, pi_hat))
  c(lr = lr, p = pchisq(lr, 1, lower.tail = FALSE))
}

z <- qnorm(alfa)
I_garch <- as.integer(-r[fm] > z * sqrt(h_garch[1:N][fm]))
INCUMPL_GARCH_OOS       <- sum(I_garch)
KUPIEC_PVALOR_GARCH_OOS <- unname(kupiec(I_garch, 1 - alfa)["p"])
VOL_GARCH_SIGUIENTE     <- sqrt(252 * h_garch[N + 1])

ver("PASO 9 | QLIKE: hist =", round(QLIKE_HIST, 4), "| RiskMetrics =", round(QLIKE_EWMA, 4),
    "| GARCH =", round(QLIKE_GARCH, 4), "| MEJOR_MODELO =", MEJOR_MODELO)
ver("PASO 9 | incumplimientos GARCH =", INCUMPL_GARCH_OOS, "(esperados ~", round(sum(fm) * (1 - alfa), 1),
    ") | p-valor Kupiec =", round(KUPIEC_PVALOR_GARCH_OOS, 4),
    "| VOL_GARCH_SIGUIENTE =", round(VOL_GARCH_SIGUIENTE, 4))

# -----------------------------------------------------------------------------
# PASO 10. Escribir los dos archivos de salida (punto decimal) ----
# -----------------------------------------------------------------------------
resultados <- data.table(
  metrica = c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW",
              "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO", "T_ALFA_NW", "T_BETA_NW",
              "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA", "GARCH_LOGVER",
              "LOGVER_D4", "LOGVER_RM", "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH",
              "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS", "VOL_GARCH_SIGUIENTE"),
  valor = unname(c(n, MEDIA_EXCESO, T_CLASICO, L, T_NW,
            ALFA_ANUAL, BETA, T_ALFA_CLASICO, T_ALFA_NW, T_BETA_NW,
            GARCH_ALFA, GARCH_BETA, GARCH_PERSISTENCIA, GARCH_VIDA_MEDIA, GARCH_LOGVER,
            LOGVER_D4, LOGVER_RM, sum(fm), QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH,
            MEJOR_MODELO, INCUMPL_GARCH_OOS, KUPIEC_PVALOR_GARCH_OOS, VOL_GARCH_SIGUIENTE)))
fwrite(resultados, "resultados_D6.csv")

calidad <- data.table(
  indicador = c("FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL", "RF_PROMEDIO_PCT"),
  valor = c(FILAS_TBILL, TBILL_FALTANTES, DIAS_FONDO_SIN_TBILL, RF_PROMEDIO_PCT))
fwrite(calidad, "calidad_D6.csv")

ver("PASO 10 | escritos resultados_D6.csv y calidad_D6.csv")
print(calidad)
print(resultados[, .(metrica, valor = format(valor, scientific = FALSE, digits = 6))])
