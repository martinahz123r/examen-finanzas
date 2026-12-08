# =============================================================================
# Desafío 5 - Pieza 4 de la maqueta: ¿cubrimos el fondo? Opciones, curva y riesgo de tasas
# Nombre: Martina Hernández   RUT: 21007567-4
#
# Uso: Rscript desafio5.R   (en la carpeta con las seis bases del D4, cartera.csv,
#                            tasas_mercado.csv, bonos_fondo.csv y parametros_D5.csv)
# Escribe: resultados_D5.csv (35 métricas) y calidad_tasas.csv (11 indicadores)
# =============================================================================

suppressPackageStartupMessages(library(data.table))

# -----------------------------------------------------------------------------
# PASO 1. Funciones de lectura robustas (las mismas del D4) ----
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

# Para los archivos chicos del proveedor: se botan las líneas de comentario ("# ...")
# y las vacías antes de leer (tasas_mercado.csv trae una "nota del proveedor").
leer_limpio <- function(archivo) {
  lineas <- readLines(archivo, warn = FALSE, encoding = "UTF-8")
  lineas <- lineas[!grepl("^\\s*#", lineas) & nzchar(trimws(lineas))]
  if (grepl(";", lineas[1])) {
    fread(text = lineas, sep = ";", dec = ",", colClasses = "character")
  } else {
    fread(text = lineas, sep = ",", dec = ".", colClasses = "character")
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

a_fecha_rapida <- function(x) { u <- unique(x); a_fecha(u)[match(x, u)] }

# Texto en minúsculas, sin tildes ni espacios (para "años", "Meses", " OK ", etc.)
normalizar <- function(x) {
  x <- tolower(trimws(x))
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^a-z_]", "", x)
}

# Muestra en la consola lo que calculó cada paso
ver <- function(...) cat(">>", ..., "\n")

# -----------------------------------------------------------------------------
# PASO 2. Parámetros del desafío ----
# -----------------------------------------------------------------------------
par <- leer_limpio("parametros_D5.csv")
valoracion <- a_fecha(par$fecha_valoracion)
inicio     <- a_fecha(par$inicio)
v          <- as.integer(a_numero(par$ventana))
lambda     <- a_numero(par$lambda)
garch_a    <- a_numero(par$garch_alfa)
garch_b    <- a_numero(par$garch_beta)
S0         <- a_numero(par$S0)
k_put      <- a_numero(par$k_put)
T_op       <- a_numero(par$T)
H          <- as.integer(a_numero(par$horizonte_dias))
N_bin      <- as.integer(a_numero(par$N_binomial))
n_mc       <- as.integer(a_numero(par$n_mc))
semilla    <- as.integer(a_numero(par$semilla_mc))
shock_pb   <- a_numero(par$shock_pb)

ver("PASO 2 | valoración =", format(valoracion), "| inicio =", format(inicio), "| ventana =", v,
    "| lambda =", lambda, "| GARCH a =", garch_a, "b =", garch_b)
ver("PASO 2 | S0 =", S0, "| k_put =", k_put, "| T =", T_op, "| H =", H, "| N =", N_bin,
    "| n_mc =", n_mc, "| semilla =", semilla, "| shock =", shock_pb, "pb")

# -----------------------------------------------------------------------------
# PASO 3. Tasas de mercado: versiones, estado, escala, plazo y convención (regla A) ----
# -----------------------------------------------------------------------------
tasas <- leer_limpio("tasas_mercado.csv")
tasas[, `:=`(instrumento = trimws(instrumento), plazo = a_numero(plazo), unidad = normalizar(unidad),
             tasa = a_numero(tasa), convencion = normalizar(convencion),
             estado = normalizar(estado), version = a_numero(version))]
FILAS_TASAS <- nrow(tasas)

# Si un instrumento aparece más de una vez, vale la versión más alta
setorder(tasas, instrumento, -version)
FILAS_VERSION_ANTIGUA <- sum(duplicated(tasas, by = "instrumento"))
tasas <- unique(tasas, by = "instrumento")

# Las cotizaciones que no están en estado ok no se usan
FILAS_STALE <- tasas[estado != "ok", .N]
tasas <- tasas[estado == "ok"]
TASAS_USADAS <- nrow(tasas)

# Escala: las tasas en % son ~100 veces las en decimal. Se ordenan los log10 de las
# tasas y se busca el mayor salto; si es de más de 1.3 (factor ~20), las de arriba
# del salto están en %. Si no hay salto, todas están en la misma escala: en % si
# la mediana pasa de 1. (Las tasas 0 no se cuentan para el salto.)
lg <- log10(abs(tasas$tasa))
ok <- is.finite(lg)
es_pct <- rep(FALSE, nrow(tasas))
if (sum(ok) >= 2) {
  orden <- sort(lg[ok])
  saltos <- diff(orden)
  g <- which.max(saltos)
  if (saltos[g] > 1.3) {
    es_pct[ok] <- lg[ok] > orden[g]
  } else {
    es_pct[ok] <- median(abs(tasas$tasa[ok])) > 1
  }
}
tasas[, en_pct := es_pct]
tasas[en_pct == TRUE, tasa := tasa / 100]
TASAS_EN_PORCENTAJE <- sum(es_pct)

# Plazo en años: días/365, meses/12, semanas/52, años tal cual
tasas[, m := fcase(unidad %in% c("dias", "dia", "d"), plazo / 365,
                   unidad %in% c("meses", "mes", "m"), plazo / 12,
                   unidad %in% c("semanas", "semana"), plazo / 52,
                   unidad %in% c("anos", "ano", "a", "years", "year"), plazo,
                   default = NA_real_)]
PLAZOS_EN_DIAS  <- tasas[unidad %in% c("dias", "dia", "d"), .N]
PLAZOS_EN_MESES <- tasas[unidad %in% c("meses", "mes", "m"), .N]

# Convención -> tasa cero continua z. La nota del proveedor dice "todo es continuo",
# pero la columna convencion dice otra cosa: se usa la columna.
frec_nominal <- c(nominal_anual = 1, nominal_semestral = 2, nominal_trimestral = 4,
                  nominal_mensual = 12)
tasas[, z := fcase(convencion == "continua", tasa,
                   convencion %in% c("efectiva_anual", "efectiva"), log(1 + tasa),
                   convencion %in% names(frec_nominal),
                   frec_nominal[convencion] * log(1 + tasa / frec_nominal[convencion]),
                   default = NA_real_)]
TASAS_CONTINUAS         <- tasas[convencion == "continua", .N]
TASAS_EFECTIVAS         <- tasas[convencion %in% c("efectiva_anual", "efectiva"), .N]
TASAS_NOMINAL_SEMESTRAL <- tasas[convencion == "nominal_semestral", .N]

if (anyNA(tasas$m) || anyNA(tasas$z)) stop("Hay unidades o convenciones que no se reconocen")
setorder(tasas, m)

ver("PASO 3 | FILAS_TASAS =", FILAS_TASAS, "| versión antigua =", FILAS_VERSION_ANTIGUA,
    "| stale =", FILAS_STALE, "| usadas =", TASAS_USADAS, "| en % =", TASAS_EN_PORCENTAJE)
ver("PASO 3 | plazos en días =", PLAZOS_EN_DIAS, "| en meses =", PLAZOS_EN_MESES,
    "| continuas =", TASAS_CONTINUAS, "| efectivas =", TASAS_EFECTIVAS,
    "| nominal semestral =", TASAS_NOMINAL_SEMESTRAL)
print(tasas[, .(instrumento, m = round(m, 4), tasa, convencion, z = round(z, 6))])

# -----------------------------------------------------------------------------
# PASO 4. Curva Nelson-Siegel-Svensson (regla A) ----
# Para cada par (tau1, tau2) los beta salen por MCO; gana la menor suma de cuadrados
# (empate: el primero con tau1 y luego tau2 crecientes).
# -----------------------------------------------------------------------------
f1 <- function(m, tau) ifelse(m == 0, 1, (1 - exp(-m / tau)) / (m / tau))

base_nss <- function(m, tau1, tau2) {
  cbind(1, f1(m, tau1), f1(m, tau1) - exp(-m / tau1), f1(m, tau2) - exp(-m / tau2))
}

z_nss <- function(m, b, tau1, tau2) as.vector(base_nss(m, tau1, tau2) %*% b)

grilla_tau1 <- seq(0.25, 5, by = 0.25)
grilla_tau2 <- seq(5.5, 20, by = 0.5)
mejor <- list(ssr = Inf)
for (t1 in grilla_tau1) for (t2 in grilla_tau2) {
  X <- base_nss(tasas$m, t1, t2)
  ajuste <- lm.fit(X, tasas$z)
  ssr <- sum(ajuste$residuals^2)
  if (ssr < mejor$ssr) mejor <- list(ssr = ssr, b = unname(ajuste$coefficients), tau1 = t1, tau2 = t2)
}
B    <- mejor$b
TAU1 <- mejor$tau1
TAU2 <- mejor$tau2
curva <- function(m) z_nss(m, B, TAU1, TAU2)

NSS_RMSE_PB <- sqrt(mejor$ssr / nrow(tasas)) * 1e4
R_T <- curva(T_op)

ver("PASO 4 | beta =", paste(round(B, 6), collapse = ", "), "| tau1 =", TAU1, "| tau2 =", TAU2,
    "| RMSE =", round(NSS_RMSE_PB, 3), "pb | r = z(T) =", round(R_T, 6))
ver("VERIFICA | z(0) = b0 + b1 =", round(curva(0), 6), "=", round(B[1] + B[2], 6),
    "| z(1e6) -> b0 =", round(curva(1e6), 6), "=", round(B[1], 6))

# -----------------------------------------------------------------------------
# PASO 5. Bases del D4 cortadas en la fecha de valoración (reglas 1 a 7 del D4) ----
# Solo información disponible a la fecha de valoración.
# -----------------------------------------------------------------------------
maestro <- leer("maestro_emisores.csv")
maestro[, `:=`(desde = a_fecha(desde), hasta = a_fecha(hasta))]

scl <- leer("precios_SCL.csv"); setnames(scl, c("fecha", "ticker", "cierre", "volumen", "version"))
nyc <- leer("precios_NYC.csv"); setnames(nyc, c("fecha", "ticker", "cierre", "volumen", "version"))
precios <- rbind(scl[, bolsa := "SCL"], nyc[, bolsa := "NYC"])
rm(scl, nyc); invisible(gc())
precios[, `:=`(fecha = a_fecha_rapida(fecha), cierre = a_numero(cierre),
               version = as.integer(version), volumen = NULL)]
precios <- precios[fecha <= valoracion]

tc <- leer("tipo_cambio.csv"); setnames(tc, c("fecha", "clp_por_usd"))
tc[, `:=`(fecha = a_fecha(fecha), clp_por_usd = a_numero(clp_por_usd))]
tc <- tc[fecha <= valoracion]

eventos <- leer("eventos_corporativos.csv")
eventos[, `:=`(fecha = a_fecha(fecha), valor = a_numero(valor), tipo = toupper(trimws(tipo)))]
eventos <- eventos[fecha <= valoracion]

salidas <- leer("salidas_de_bolsa.csv")
salidas[, `:=`(ultimo_dia = a_fecha(ultimo_dia), retorno_final = a_numero(retorno_final))]

cartera <- leer("cartera.csv")
cartera[, peso := a_numero(peso)]

# Regla 1: días del fondo = toda fecha que aparece en cualquiera de las dos bolsas
dias_fondo <- sort(unique(precios$fecha))

# Regla 2: si un par fecha-ticker se repite, vale la versión más alta
setorder(precios, ticker, fecha, -version)
precios <- unique(precios, by = c("ticker", "fecha"))

# Regla 3: ticker -> id según la vigencia del maestro
precios[, fecha2 := fecha]
precios <- maestro[, .(ticker, id, desde, hasta)][
  precios, on = .(ticker, desde <= fecha, hasta >= fecha2), nomatch = NULL,
  .(id, fecha = i.fecha, cierre, bolsa)]
precios <- precios[id %in% cartera$id]

# Regla 4: salidas de bolsa (filas después de ultimo_dia no cuentan; retorno_final el día siguiente)
precios <- salidas[, .(id, ultimo_dia)][precios, on = "id"]
precios <- precios[is.na(ultimo_dia) | fecha <= ultimo_dia][, ultimo_dia := NULL]
idx <- findInterval(as.integer(salidas$ultimo_dia), as.integer(dias_fondo)) + 1L
salidas[, fecha_salida := dias_fondo[ifelse(idx <= length(dias_fondo), idx, NA)]]

# Regla 5: tipo de cambio, último valor anterior si falta
setkey(tc, fecha)
tc_fondo <- tc[J(dias_fondo), roll = TRUE, .(fecha = dias_fondo, X = clp_por_usd)]

# Eventos al id del ticker vigente en su fecha
eventos[, fecha2 := fecha]
eventos <- maestro[, .(ticker, id, desde, hasta)][
  eventos, on = .(ticker, desde <= fecha, hasta >= fecha2), nomatch = NULL,
  .(id, fecha = i.fecha, tipo, valor)]
ev_dia <- eventos[, .(k = prod(valor[tipo == "SPLIT"]),
                      D = sum(valor[tipo == "DIVIDENDO"])), by = .(id, fecha)]

ver("PASO 5 | filas de precios de la cartera hasta", format(valoracion), "=", nrow(precios),
    "| cartera:", nrow(cartera), "emisores, suma pesos =", sum(cartera$peso))

# -----------------------------------------------------------------------------
# PASO 6. Retornos en USD (regla 6): total (con dividendo) y de precio (la cuota) ----
# -----------------------------------------------------------------------------
precios <- ev_dia[precios, on = .(id, fecha)]
precios[is.na(k), k := 1]
precios[is.na(D), D := 0]
precios <- tc_fondo[precios, on = "fecha"]
precios[bolsa == "NYC", X := 1]

setorder(precios, id, fecha)
precios[, `:=`(r_tot = ((cierre * k + D) / X) / (shift(cierre) / shift(X)) - 1,
               r_pre = ((cierre * k)     / X) / (shift(cierre) / shift(X)) - 1), by = id]
ret <- precios[!is.na(r_tot), .(id, fecha, r_tot, r_pre)]

ret_salida <- salidas[!is.na(fecha_salida) & id %in% cartera$id,
                      .(id, fecha = fecha_salida, r_tot = retorno_final, r_pre = retorno_final)]
ret <- rbind(ret, ret_salida)

# Regla 7: retorno de la cartera = suma de pesos x retornos (0 si no hubo retornos ese día)
rp <- ret[cartera, on = "id", nomatch = NULL][
  , .(r_tot = sum(peso * r_tot), r_pre = sum(peso * r_pre)), by = fecha]
serie <- rp[data.table(fecha = dias_fondo), on = "fecha"]
serie[is.na(r_tot), r_tot := 0]
serie[is.na(r_pre), r_pre := 0]
serie <- serie[fecha >= inicio]
setorder(serie, fecha)

N_DIAS_HIST <- nrow(serie)
n <- N_DIAS_HIST
r <- serie$r_pre

ver("PASO 6 | N_DIAS_HIST =", n, "| desde", format(min(serie$fecha)), "hasta", format(max(serie$fecha)),
    "| retorno de precio medio =", round(mean(r), 6))

# -----------------------------------------------------------------------------
# PASO 7. q y las tres sigmas (regla B) ----
# -----------------------------------------------------------------------------
# q: parte del retorno diario que viene de dividendos, sumada en los últimos 252 días
d <- serie$r_tot - serie$r_pre
Q_DIVIDENDOS <- log(1 + sum(tail(d, 252)))

# Sigma histórica: últimos 'ventana' retornos de precio x raíz(252)
SIGMA_HIST <- sd(tail(r, v)) * sqrt(252)

# EWMA (RiskMetrics del D4) y GARCH(1,1) del D4: mismo arranque var(r[1:v]) en t = v + 1
s2_ini <- var(r[1:v])
omega  <- (1 - garch_a - garch_b) * s2_ini
s2_rm <- s2_g <- rep(NA_real_, n + 1)
s2_rm[v + 1] <- s2_ini
s2_g[v + 1]  <- s2_ini
for (t in (v + 2):(n + 1)) {
  s2_rm[t] <- lambda * s2_rm[t - 1] + (1 - lambda) * r[t - 1]^2
  s2_g[t]  <- omega + garch_a * r[t - 1]^2 + garch_b * s2_g[t - 1]
}
SIGMA_EWMA <- sqrt(252 * s2_rm[n + 1])

# GARCH del horizonte: varianza diaria promedio pronosticada para n+1 ... n+H
pron <- numeric(H)
pron[1] <- s2_g[n + 1]
if (H >= 2) for (h in 2:H) pron[h] <- omega + (garch_a + garch_b) * pron[h - 1]
SIGMA_GARCH_T <- sqrt(252 * mean(pron))

ver("PASO 7 | q =", round(Q_DIVIDENDOS, 6), "| sigma hist =", round(SIGMA_HIST, 6),
    "| sigma EWMA =", round(SIGMA_EWMA, 6), "| sigma GARCH horizonte =", round(SIGMA_GARCH_T, 6))
ver("VERIFICA | sigma GARCH mañana =", round(sqrt(252 * s2_g[n + 1]), 6), "| de largo plazo =",
    round(sqrt(252 * omega / (1 - garch_a - garch_b)), 6), "| la del horizonte queda entre ambas")

# -----------------------------------------------------------------------------
# PASO 8. Opciones europeas: Black-Scholes-Merton, binomial CRR y Monte Carlo (regla C) ----
# -----------------------------------------------------------------------------
K <- k_put * S0
q <- Q_DIVIDENDOS
sigma <- SIGMA_GARCH_T

bs <- function(S, K, r, q, s, T) {
  d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T))
  d2 <- d1 - s * sqrt(T)
  list(d1 = d1, d2 = d2,
       call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2),
       put  = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1))
}

o <- bs(S0, K, R_T, q, sigma, T_op)
BS_PUT  <- o$put
BS_CALL <- o$call
PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-q * T_op) - K * exp(-R_T * T_op))

# Binomial CRR de N pasos (europea): valor esperado neutral al riesgo del pago final
dt <- T_op / N_bin
u  <- exp(sigma * sqrt(dt)); dd <- 1 / u
p  <- (exp((R_T - q) * dt) - dd) / (u - dd)
j  <- 0:N_bin
ST <- S0 * u^j * dd^(N_bin - j)
BIN_PUT <- exp(-R_T * T_op) * sum(dbinom(j, N_bin, p) * pmax(K - ST, 0))

# Monte Carlo con variables antitéticas: n_mc/2 normales, cada par promedia +Z y -Z
set.seed(semilla)
Z <- rnorm(n_mc / 2)
deriva <- (R_T - q - sigma^2 / 2) * T_op
pago_par <- (pmax(K - S0 * exp(deriva + sigma * sqrt(T_op) * Z), 0) +
             pmax(K - S0 * exp(deriva - sigma * sqrt(T_op) * Z), 0)) / 2
MC_PUT <- exp(-R_T * T_op) * mean(pago_par)
MC_SE  <- exp(-R_T * T_op) * sd(pago_par) / sqrt(n_mc / 2)

# Griegas de la put; vega por 1 punto porcentual de sigma
PUT_DELTA <- -exp(-q * T_op) * pnorm(-o$d1)
PUT_GAMMA <- exp(-q * T_op) * dnorm(o$d1) / (S0 * sigma * sqrt(T_op))
PUT_VEGA  <- S0 * exp(-q * T_op) * dnorm(o$d1) * sqrt(T_op) / 100
PROB_EJERCICIO <- pnorm(-o$d2)

# Sensibilidad: la misma put con sigma histórica y EWMA
BS_PUT_SIGMA_HIST <- bs(S0, K, R_T, q, SIGMA_HIST, T_op)$put
BS_PUT_SIGMA_EWMA <- bs(S0, K, R_T, q, SIGMA_EWMA, T_op)$put

# Pérdida máxima cubierta (la prima se financia al plazo)
PERDIDA_MAX_CUBIERTA <- (S0 - K + BS_PUT * exp(R_T * T_op)) / S0

# Collar de costo cero: Kc > S0 tal que la call vendida vale lo mismo que la put
f_collar <- function(Kc) bs(S0, Kc, R_T, q, sigma, T_op)$call - BS_PUT
COLLAR_K_CALL <- if (f_collar(S0) > 0) uniroot(f_collar, c(S0, 50 * S0), tol = 1e-12)$root else NA_real_

ver("PASO 8 | K =", K, "| BS put =", round(BS_PUT, 6), "| call =", round(BS_CALL, 6),
    "| paridad =", signif(PARIDAD, 3))
ver("PASO 8 | binomial =", round(BIN_PUT, 6), "| MC =", round(MC_PUT, 6), "| SE =", round(MC_SE, 6),
    "| MC a", round(abs(MC_PUT - BS_PUT) / MC_SE, 2), "errores estándar de BS")
ver("PASO 8 | delta =", round(PUT_DELTA, 6), "| gamma =", round(PUT_GAMMA, 6), "| vega =", round(PUT_VEGA, 6),
    "| prob. ejercicio =", round(PROB_EJERCICIO, 6))
ver("PASO 8 | put con sigma hist =", round(BS_PUT_SIGMA_HIST, 6), "| con EWMA =", round(BS_PUT_SIGMA_EWMA, 6),
    "| pérdida máx. cubierta =", round(PERDIDA_MAX_CUBIERTA, 6), "| collar Kc =", round(COLLAR_K_CALL, 6))

# -----------------------------------------------------------------------------
# PASO 9. Bonos: flujos, valor, duración, convexidad, DV01 y shock (regla D) ----
# -----------------------------------------------------------------------------
bonos <- leer_limpio("bonos_fondo.csv")
bonos[, `:=`(nominal = a_numero(nominal_usd_mm), cupon = a_numero(cupon_anual_pct),
             frecuencia = as.integer(a_numero(frecuencia)), vencimiento = a_fecha(vencimiento))]
BONOS_VENCIDOS   <- bonos[vencimiento <= valoracion, .N]
bonos <- bonos[vencimiento > valoracion]
N_BONOS_VIGENTES <- nrow(bonos)

# Suma k meses a una fecha; si el día no existe en ese mes, queda el último día del mes
sumar_meses <- function(f, k) {
  lt <- as.POSIXlt(as.Date(f))
  total <- lt$year * 12 + lt$mon + k
  anio <- total %/% 12; mes <- total %% 12
  primero <- as.Date(sprintf("%04d-%02d-01", anio + 1900, mes + 1))
  ultimo  <- as.integer(format(seq(primero, by = "month", length.out = 2)[2] - 1, "%d"))
  primero + pmin(lt$mday, ultimo) - 1
}

# Flujos: fechas de cupón hacia atrás desde el vencimiento cada 12/frecuencia meses
flujos <- rbindlist(lapply(seq_len(nrow(bonos)), function(i) {
  b <- bonos[i]
  paso <- 12 / b$frecuencia
  fechas <- as.Date(character(0)); k <- 0
  repeat {
    f <- sumar_meses(b$vencimiento, -k * paso)
    if (f <= valoracion) break
    fechas <- c(fechas, f); k <- k + 1
  }
  cf <- rep(b$nominal * b$cupon / 100 / b$frecuencia, length(fechas))
  cf[fechas == as.Date(b$vencimiento)] <- cf[fechas == as.Date(b$vencimiento)] + b$nominal
  data.table(bono = b$bono, fecha = fechas, cf = cf)
}))
flujos[, t := as.numeric(fecha - as.Date(valoracion)) / 365]

valor <- function(h) flujos[, sum(cf * exp(-(curva(t) + h) * t))]

h  <- 1e-4
V0 <- valor(0); Vmas <- valor(h); Vmenos <- valor(-h)
VALOR_BONOS  <- V0
DURACION_MOD <- (Vmenos - Vmas) / (2 * V0 * h)
CONVEXIDAD   <- (Vmas + Vmenos - 2 * V0) / (V0 * h^2)
DV01         <- (Vmenos - Vmas) / 2

dy <- shock_pb / 1e4
CAMBIO_SHOCK_REAL      <- valor(dy) / V0 - 1
CAMBIO_SHOCK_DURACION  <- -DURACION_MOD * dy
CAMBIO_SHOCK_DUR_CONV  <- -DURACION_MOD * dy + 0.5 * CONVEXIDAD * dy^2

ver("PASO 9 | bonos vencidos =", BONOS_VENCIDOS, "| vigentes =", N_BONOS_VIGENTES,
    "| flujos =", nrow(flujos), "| valor =", round(V0, 6), "MM USD")
ver("PASO 9 | D mod =", round(DURACION_MOD, 6), "| convexidad =", round(CONVEXIDAD, 6),
    "| DV01 =", round(DV01, 6), "MM USD")
ver("PASO 9 | shock +", shock_pb, "pb: real =", round(CAMBIO_SHOCK_REAL, 6), "| duración =",
    round(CAMBIO_SHOCK_DURACION, 6), "| duración+convexidad =", round(CAMBIO_SHOCK_DUR_CONV, 6))
print(flujos[, .(n_flujos = .N, valor = sum(cf * exp(-curva(t) * t))), by = bono])

# -----------------------------------------------------------------------------
# PASO 10. Escribir los dos archivos de salida (punto decimal) ----
# -----------------------------------------------------------------------------
resultados <- data.table(
  metrica = c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB",
              "R_T", "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T",
              "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE",
              "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO",
              "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL",
              "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01",
              "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"),
  valor = c(B, TAU1, TAU2, NSS_RMSE_PB,
            R_T, N_DIAS_HIST, Q_DIVIDENDOS, SIGMA_HIST, SIGMA_EWMA, SIGMA_GARCH_T,
            BS_PUT, BS_CALL, PARIDAD, BIN_PUT, MC_PUT, MC_SE,
            PUT_DELTA, PUT_GAMMA, PUT_VEGA, PROB_EJERCICIO,
            BS_PUT_SIGMA_HIST, BS_PUT_SIGMA_EWMA, PERDIDA_MAX_CUBIERTA, COLLAR_K_CALL,
            N_BONOS_VIGENTES, VALOR_BONOS, DURACION_MOD, CONVEXIDAD, DV01,
            CAMBIO_SHOCK_REAL, CAMBIO_SHOCK_DURACION, CAMBIO_SHOCK_DUR_CONV))
fwrite(resultados, "resultados_D5.csv")

calidad <- data.table(
  indicador = c("FILAS_TASAS", "FILAS_VERSION_ANTIGUA", "FILAS_STALE", "TASAS_USADAS",
                "TASAS_EN_PORCENTAJE", "PLAZOS_EN_DIAS", "PLAZOS_EN_MESES",
                "TASAS_CONTINUAS", "TASAS_EFECTIVAS", "TASAS_NOMINAL_SEMESTRAL", "BONOS_VENCIDOS"),
  valor = c(FILAS_TASAS, FILAS_VERSION_ANTIGUA, FILAS_STALE, TASAS_USADAS,
            TASAS_EN_PORCENTAJE, PLAZOS_EN_DIAS, PLAZOS_EN_MESES,
            TASAS_CONTINUAS, TASAS_EFECTIVAS, TASAS_NOMINAL_SEMESTRAL, BONOS_VENCIDOS))
fwrite(calidad, "calidad_tasas.csv")

# Mostrar los resultados en la consola
ver("PASO 10 | escritos resultados_D5.csv (", nrow(resultados), "filas ) y calidad_tasas.csv (",
    nrow(calidad), "filas )")
print(calidad)
print(resultados[, .(metrica, valor = format(valor, scientific = FALSE, digits = 8))])
rm(list = ls())
