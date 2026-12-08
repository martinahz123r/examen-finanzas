# =============================================================================
# Desafío 4 - Pieza 3 de la maqueta: riesgo de una cartera regional con datos crudos
# Nombre: Martina Hernández   RUT: 21007567-4
#
# Uso: Rscript desafio4.R   (en la carpeta con los 7 archivos de datos y cartera.csv)
# Escribe: riesgo.csv, calidad_datos.csv, backtest.csv
# =============================================================================

suppressPackageStartupMessages(library(data.table))

# -----------------------------------------------------------------------------
# PASO 1. Funciones de lectura robustas ----
# Los archivos ocultos pueden venir con ";"+coma decimal o con ","+punto, y las
# fechas en dd/mm/aaaa, dd-mm-aaaa o aaaa-mm-dd. Se detecta el formato mirando
# la primera línea, en vez de suponerlo.
# -----------------------------------------------------------------------------
leer <- function(archivo) {
  cabecera <- readLines(archivo, n = 1, warn = FALSE)
  if (grepl(";", cabecera)) {
    fread(archivo, sep = ";", dec = ",", colClasses = "character")
  } else {
    fread(archivo, sep = ",", dec = ".", colClasses = "character")
  }
}

a_numero <- function(x) as.numeric(gsub(",", ".", x, fixed = TRUE))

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

# Las fechas se repiten muchísimo: se convierte cada texto distinto una sola vez.
a_fecha_rapida <- function(x) {
  u <- unique(x)
  a_fecha(u)[match(x, u)]
}

# Muestra en la consola lo que calculó cada paso
ver <- function(...) cat(">>", ..., "\n")

# -----------------------------------------------------------------------------
# PASO 2. Leer los siete archivos y la cartera ----
# -----------------------------------------------------------------------------
par <- leer("parametros_riesgo.csv")
alfa      <- a_numero(par$alfa)
v         <- as.integer(a_numero(par$ventana))
inicio    <- a_fecha(par$inicio)
lambda    <- a_numero(par$lambda)
garch_a   <- a_numero(par$garch_alfa)
garch_b   <- a_numero(par$garch_beta)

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

ver("PASO 2 | alfa =", alfa, "| ventana =", v, "| inicio =", format(inicio),
    "| lambda =", lambda, "| GARCH a =", garch_a, "b =", garch_b)
ver("PASO 2 | filas SCL =", nrow(scl), "| NYC =", nrow(nyc), "| emisores maestro =",
    uniqueN(maestro$id), "| cartera:", nrow(cartera), "emisores, suma pesos =", sum(cartera$peso))

# -----------------------------------------------------------------------------
# PASO 3. Precios: formato, filas corregidas (regla 2) y días del fondo (regla 1) ----
# -----------------------------------------------------------------------------
FILAS_SCL <- nrow(scl)
FILAS_NYC <- nrow(nyc)

precios <- rbind(scl[, bolsa := "SCL"], nyc[, bolsa := "NYC"])
rm(scl, nyc); invisible(gc())
precios[, `:=`(fecha = a_fecha_rapida(fecha), cierre = a_numero(cierre),
               version = as.integer(version), volumen = NULL)]

# Regla 1: días hábiles del fondo = toda fecha que aparece en cualquiera de las dos bolsas
dias_fondo <- sort(unique(precios$fecha))
DIAS_FONDO <- length(dias_fondo)

# Regla 2: si un par fecha-ticker se repite, vale la versión más alta
setorder(precios, ticker, fecha, -version)
PARES_DUPLICADOS <- sum(duplicated(precios, by = c("ticker", "fecha")))
precios <- unique(precios, by = c("ticker", "fecha"))

ver("PASO 3 | FILAS_SCL =", FILAS_SCL, "| FILAS_NYC =", FILAS_NYC, "| DIAS_FONDO =", DIAS_FONDO,
    "| PARES_DUPLICADOS =", PARES_DUPLICADOS, "| filas que quedan =", nrow(precios))

# -----------------------------------------------------------------------------
# PASO 4. Ticker -> id según la vigencia del maestro (regla 3) ----
# Join por rango: la fecha debe caer entre desde y hasta.
# -----------------------------------------------------------------------------
EMISORES_CON_CAMBIO_TICKER <- maestro[, .N, by = id][N > 1, .N]

precios[, fecha2 := fecha]
precios <- maestro[, .(ticker, id, desde, hasta)][
  precios, on = .(ticker, desde <= fecha, hasta >= fecha2), nomatch = NULL,
  .(id, ticker = i.ticker, fecha = i.fecha, cierre, bolsa)]

ver("PASO 4 | EMISORES_CON_CAMBIO_TICKER =", EMISORES_CON_CAMBIO_TICKER,
    "| de tu cartera:", maestro[id %in% cartera$id, .N, by = id][N > 1, .N])

# -----------------------------------------------------------------------------
# PASO 5. Salidas de bolsa (regla 4): las filas después de ultimo_dia no cuentan ----
# -----------------------------------------------------------------------------
precios <- salidas[, .(id, ultimo_dia)][precios, on = "id"]
post <- precios[!is.na(ultimo_dia) & fecha > ultimo_dia]
FILAS_POST_SALIDA <- uniqueN(post, by = c("fecha", "ticker"))
precios <- precios[is.na(ultimo_dia) | fecha <= ultimo_dia][, ultimo_dia := NULL]

# Día en que cada emisor entrega su retorno_final: primer día del fondo después de ultimo_dia
idx <- findInterval(as.integer(salidas$ultimo_dia), as.integer(dias_fondo)) + 1L
salidas[, fecha_salida := dias_fondo[ifelse(idx <= DIAS_FONDO, idx, NA)]]

ver("PASO 5 | FILAS_POST_SALIDA =", FILAS_POST_SALIDA, "| salidas de bolsa =", nrow(salidas),
    "| de tu cartera:", salidas[id %in% cartera$id, .N])

# -----------------------------------------------------------------------------
# PASO 6. Tipo de cambio (regla 5): para una fecha sin dato, último valor anterior ----
# -----------------------------------------------------------------------------
DIAS_FONDO_SIN_TC <- sum(!(dias_fondo %in% tc$fecha))
setkey(tc, fecha)
tc_fondo <- tc[J(dias_fondo), roll = TRUE, .(fecha = dias_fondo, X = clp_por_usd)]

ver("PASO 6 | DIAS_FONDO_SIN_TC =", DIAS_FONDO_SIN_TC, "| ej. primer día sin TC:",
    format(dias_fondo[!dias_fondo %in% tc$fecha][1]))

# -----------------------------------------------------------------------------
# PASO 7. Eventos corporativos: se asignan al id del ticker vigente en su fecha ----
# -----------------------------------------------------------------------------
eventos[, fecha2 := fecha]
eventos <- maestro[, .(ticker, id, desde, hasta)][
  eventos, on = .(ticker, desde <= fecha, hasta >= fecha2), nomatch = NULL,
  .(id, fecha = i.fecha, tipo, valor)]

SPLITS_CARTERA     <- eventos[id %in% cartera$id & tipo == "SPLIT", .N]
DIVIDENDOS_CARTERA <- eventos[id %in% cartera$id & tipo == "DIVIDENDO", .N]

ev_dia <- eventos[, .(k = prod(valor[tipo == "SPLIT"]),
                      D = sum(valor[tipo == "DIVIDENDO"])), by = .(id, fecha)]

ver("PASO 7 | SPLITS_CARTERA =", SPLITS_CARTERA, "| DIVIDENDOS_CARTERA =", DIVIDENDOS_CARTERA,
    "| eventos totales =", nrow(eventos))

# -----------------------------------------------------------------------------
# PASO 8. Retorno total en USD de cada emisor (regla 6) ----
# r_t = ((P_t * k_t + D_t) / X_t) / (P_t' / X_t') - 1, entre filas consecutivas
# -----------------------------------------------------------------------------
precios <- ev_dia[precios, on = .(id, fecha)]
precios[is.na(k), k := 1]
precios[is.na(D), D := 0]
precios <- tc_fondo[precios, on = "fecha"]
precios[bolsa == "NYC", X := 1]

setorder(precios, id, fecha)
precios[, r := ((cierre * k + D) / X) / (shift(cierre) / shift(X)) - 1, by = id]
ret <- precios[!is.na(r), .(id, fecha, r)]

# El retorno_final de las salidas se suma como un retorno más ese día
ret_salida <- salidas[!is.na(fecha_salida), .(id, fecha = fecha_salida, r = retorno_final)]
ret <- rbind(ret, ret_salida)

ver("PASO 8 | retornos calculados =", nrow(ret), "| retorno diario medio =",
    round(mean(ret$r), 6), "| mín =", round(min(ret$r), 4), "| máx =", round(max(ret$r), 4))

# -----------------------------------------------------------------------------
# PASO 9. Cartera (regla 7) e índice de mercado (regla 8) ----
# -----------------------------------------------------------------------------
base <- data.table(fecha = dias_fondo)

rp <- ret[cartera, on = "id", nomatch = NULL][, .(rp = sum(peso * r)), by = fecha]
rm_dia <- ret[, .(rm = mean(r)), by = fecha]

serie <- rp[rm_dia[base, on = "fecha"], on = "fecha"]
serie[is.na(rp), rp := 0]
serie[is.na(rm), rm := 0]
serie <- serie[fecha >= inicio]
setorder(serie, fecha)

r <- serie$rp
L <- -r
n <- length(L)
z <- qnorm(alfa)

ver("PASO 9 | N_DIAS =", n, "| desde", format(min(serie$fecha)), "hasta", format(max(serie$fecha)),
    "| retorno medio cartera =", round(mean(r), 6), "| mercado =", round(mean(serie$rm), 6))

# -----------------------------------------------------------------------------
# PASO 10. Riesgo en toda la muestra (regla de riesgo 1) ----
# -----------------------------------------------------------------------------
VAR_HIST   <- unname(quantile(L, alfa, type = 7))
ES_HIST    <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- -mean(r) + sd(r) * z
ES_NORMAL  <- -mean(r) + sd(r) * dnorm(z) / (1 - alfa)
RET_ACUM   <- prod(1 + r) - 1

ver("PASO 10 | VAR_HIST =", round(VAR_HIST, 5), "| ES_HIST =", round(ES_HIST, 5),
    "| VAR_NORMAL =", round(VAR_NORMAL, 5), "| ES_NORMAL =", round(ES_NORMAL, 5),
    "| RET_ACUM =", round(RET_ACUM, 4))

# -----------------------------------------------------------------------------
# PASO 11. Backtest: histórico, normal, RiskMetrics, GARCH y FHS (reglas 2 a 5) ----
# -----------------------------------------------------------------------------
var_hist <- es_hist <- var_norm <- rep(NA_real_, n)
for (t in (v + 1):n) {
  w <- L[(t - v):(t - 1)]
  var_hist[t] <- quantile(w, alfa, type = 7)
  es_hist[t]  <- mean(w[w >= var_hist[t]])
  var_norm[t] <- mean(w) + sd(w) * z           # -mean(r) = mean(L)
}

s2_rm <- s2_g <- rep(NA_real_, n)
s2_ini <- var(r[1:v])
omega  <- (1 - garch_a - garch_b) * s2_ini
s2_rm[v + 1] <- s2_ini
s2_g[v + 1]  <- s2_ini
if (n >= v + 2) for (t in (v + 2):n) {
  s2_rm[t] <- lambda * s2_rm[t - 1] + (1 - lambda) * r[t - 1]^2
  s2_g[t]  <- omega + garch_a * r[t - 1]^2 + garch_b * s2_g[t - 1]
}
var_rm    <- z * sqrt(s2_rm)
var_garch <- z * sqrt(s2_g)

# FHS: pérdidas estandarizadas con la sigma de RiskMetrics
e <- L / sqrt(s2_rm)
var_fhs <- rep(NA_real_, n)
if (n >= 2 * v + 1) for (t in (2 * v + 1):n) {
  var_fhs[t] <- sqrt(s2_rm[t]) * quantile(e[(t - v):(t - 1)], alfa, type = 7)
}

ver("PASO 11 | VaR promedio del backtest: hist =", round(mean(var_hist, na.rm = TRUE), 5),
    "| normal =", round(mean(var_norm, na.rm = TRUE), 5), "| RM =", round(mean(var_rm, na.rm = TRUE), 5),
    "| GARCH =", round(mean(var_garch, na.rm = TRUE), 5), "| FHS =", round(mean(var_fhs, na.rm = TRUE), 5))

# -----------------------------------------------------------------------------
# PASO 12. VaR del día siguiente (n + 1) (regla 6) ----
# -----------------------------------------------------------------------------
s2_rm_sig <- lambda * s2_rm[n] + (1 - lambda) * r[n]^2
VAR_RM_SIGUIENTE    <- z * sqrt(s2_rm_sig)
VAR_GARCH_SIGUIENTE <- z * sqrt(omega + garch_a * r[n]^2 + garch_b * s2_g[n])
VAR_FHS_SIGUIENTE   <- sqrt(s2_rm_sig) * unname(quantile(e[(n - v + 1):n], alfa, type = 7))

ver("PASO 12 | VaR mañana: RM =", round(VAR_RM_SIGUIENTE, 5), "| GARCH =",
    round(VAR_GARCH_SIGUIENTE, 5), "| FHS =", round(VAR_FHS_SIGUIENTE, 5))

# -----------------------------------------------------------------------------
# PASO 13. Kupiec y Christoffersen (regla 7), con 0*ln(0) = 0 ----
# -----------------------------------------------------------------------------
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))

kupiec <- function(I, p) {
  T1 <- length(I); x <- sum(I); pi_hat <- x / T1
  lr <- -2 * (xlogy(T1 - x, 1 - p) + xlogy(x, p) -
              xlogy(T1 - x, 1 - pi_hat) - xlogy(x, pi_hat))
  c(lr = lr, p = pchisq(lr, 1, lower.tail = FALSE))
}

christoffersen <- function(I, p) {
  a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1)
  n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  pi01 <- ifelse(n00 + n01 > 0, n01 / (n00 + n01), 0)
  pi11 <- ifelse(n10 + n11 > 0, n11 / (n10 + n11), 0)
  pi1  <- (n01 + n11) / (n00 + n01 + n10 + n11)
  lr_ind <- -2 * (xlogy(n00 + n10, 1 - pi1) + xlogy(n01 + n11, pi1) -
                  xlogy(n00, 1 - pi01) - xlogy(n01, pi01) -
                  xlogy(n10, 1 - pi11) - xlogy(n11, pi11))
  lr_cc <- unname(kupiec(I, p)["lr"]) + lr_ind
  c(lr_ind = lr_ind, p_ind = pchisq(lr_ind, 1, lower.tail = FALSE),
    lr_cc = lr_cc, p_cc = pchisq(lr_cc, 2, lower.tail = FALSE))
}

bt <- (v + 1):n
p  <- 1 - alfa
I_hist  <- as.integer(L[bt] > var_hist[bt])
I_norm  <- as.integer(L[bt] > var_norm[bt])
I_rm    <- as.integer(L[bt] > var_rm[bt])
I_garch <- as.integer(L[bt] > var_garch[bt])
bt_fhs  <- if (n >= 2 * v + 1) (2 * v + 1):n else integer(0)
I_fhs   <- as.integer(L[bt_fhs] > var_fhs[bt_fhs])

k_hist <- kupiec(I_hist, p);  c_hist <- christoffersen(I_hist, p)
k_rm   <- kupiec(I_rm, p);    c_rm   <- christoffersen(I_rm, p)
k_g    <- kupiec(I_garch, p); c_g    <- christoffersen(I_garch, p)
k_fhs  <- kupiec(I_fhs, p)

ver("PASO 13 | incumplimientos (esperados ~", round(length(bt) * p, 1), "): hist =", sum(I_hist),
    "| normal =", sum(I_norm), "| RM =", sum(I_rm), "| GARCH =", sum(I_garch),
    "| FHS =", sum(I_fhs), "de", length(bt_fhs), "días")
ver("PASO 13 | p-valor Kupiec: hist =", round(k_hist["p"], 4), "| RM =", round(k_rm["p"], 4),
    "| GARCH =", round(k_g["p"], 4), "| FHS =", round(k_fhs["p"], 4),
    "| Christoffersen CC hist =", round(c_hist["p_cc"], 4))

# -----------------------------------------------------------------------------
# PASO 14. Backtest del ES (Acerbi y Székely, 2014): Z2 > 0 => ES subestima ----
# -----------------------------------------------------------------------------
ES_BT_Z2 <- sum(L[bt] * I_hist / es_hist[bt]) / (length(bt) * (1 - alfa)) - 1

ver("PASO 14 | ES_BT_Z2 =", round(ES_BT_Z2, 4),
    ifelse(ES_BT_Z2 > 0, "(> 0: el ES subestima el riesgo)", "(<= 0: el ES no subestima)"))

# -----------------------------------------------------------------------------
# PASO 15. Contra el mercado (regla 9) ----
# -----------------------------------------------------------------------------
rm_s <- serie$rm
RET_ACUM_MERCADO <- prod(1 + rm_s) - 1
BETA_MERCADO     <- cov(r, rm_s) / var(rm_s)
VAR_HIST_ACTIVO  <- unname(quantile(rm_s - r, alfa, type = 7))

ver("PASO 15 | RET_ACUM_MERCADO =", round(RET_ACUM_MERCADO, 4), "| BETA_MERCADO =",
    round(BETA_MERCADO, 4), "| VAR_HIST_ACTIVO =", round(VAR_HIST_ACTIVO, 5))

# -----------------------------------------------------------------------------
# PASO 16. Escribir los tres archivos de salida (punto decimal) ----
# -----------------------------------------------------------------------------
riesgo <- data.table(
  metrica = c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL",
              "VAR_RM_SIGUIENTE", "VAR_GARCH_SIGUIENTE", "VAR_FHS_SIGUIENTE",
              "N_DIAS", "RET_ACUM", "BT_N_OBS",
              "BT_INCUMPL_HIST", "BT_INCUMPL_NORMAL", "BT_INCUMPL_RM", "BT_INCUMPL_GARCH",
              "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND", "CHRIST_PVALOR_IND",
              "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM",
              "KUPIEC_PVALOR_GARCH", "CHRIST_PVALOR_CC_GARCH",
              "BT_N_OBS_FHS", "BT_INCUMPL_FHS", "KUPIEC_PVALOR_FHS",
              "ES_BT_Z2", "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO"),
  valor = c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL,
            VAR_RM_SIGUIENTE, VAR_GARCH_SIGUIENTE, VAR_FHS_SIGUIENTE,
            n, RET_ACUM, length(bt),
            sum(I_hist), sum(I_norm), sum(I_rm), sum(I_garch),
            k_hist["lr"], k_hist["p"], c_hist["lr_ind"], c_hist["p_ind"],
            c_hist["lr_cc"], c_hist["p_cc"], k_rm["p"], c_rm["p_cc"],
            k_g["p"], c_g["p_cc"],
            length(bt_fhs), sum(I_fhs), k_fhs["p"],
            ES_BT_Z2, RET_ACUM_MERCADO, BETA_MERCADO, VAR_HIST_ACTIVO))
fwrite(riesgo, "riesgo.csv")

calidad <- data.table(
  indicador = c("FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS",
                "EMISORES_CON_CAMBIO_TICKER", "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA",
                "SPLITS_CARTERA", "DIVIDENDOS_CARTERA"),
  valor = c(FILAS_SCL, FILAS_NYC, DIAS_FONDO, PARES_DUPLICADOS,
            EMISORES_CON_CAMBIO_TICKER, DIAS_FONDO_SIN_TC, FILAS_POST_SALIDA,
            SPLITS_CARTERA, DIVIDENDOS_CARTERA))
fwrite(calidad, "calidad_datos.csv")

backtest <- data.table(
  fecha = serie$fecha[bt], perdida = L[bt],
  var_hist = var_hist[bt], es_hist = es_hist[bt], var_normal = var_norm[bt],
  var_rm = var_rm[bt], var_garch = var_garch[bt], var_fhs = var_fhs[bt],
  incumpl_hist = I_hist, incumpl_normal = I_norm, incumpl_rm = I_rm,
  incumpl_garch = I_garch,
  incumpl_fhs = ifelse(is.na(var_fhs[bt]), NA_integer_, as.integer(L[bt] > var_fhs[bt])))
fwrite(backtest, "backtest.csv", na = "")

# Mostrar los resultados en la consola
ver("PASO 16 | escritos riesgo.csv, calidad_datos.csv y backtest.csv")
print(calidad)
print(riesgo[, .(metrica, valor = format(valor, scientific = FALSE, digits = 6))])
rm(list = ls())