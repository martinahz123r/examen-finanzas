# Verificación independiente de las 10 métricas del D6 (no es parte de la herramienta).
# Uso: Rscript verificacion/verificar_D6.R <carpeta_con_datos_y_cartera.csv> <salida>/resultados_E3.csv <pauta_desafio4_comentada.R>
# Toma los retornos de la cartera y del mercado de la pauta del D4 y recalcula aparte el exceso,
# Newey–West, alfa, la grilla del GARCH y el QLIKE; compara con lo que escribió la herramienta.
a <- commandArgs(TRUE); dir <- a[1]; mio <- a[2]
source(a[3])                                     # pauta D4: retornos_cartera()
s <- retornos_cartera(dir)
par <- read.csv(file.path(dir, "parametros_D6.csv"), colClasses = "character")
ini <- as.Date(par$inicio); fin <- as.Date(par$fin_estimacion); v <- as.integer(par$ventana); lam <- as.numeric(par$lambda)
f <- as.Date(s$fecha); k <- f >= ini; f <- f[k]; rp <- s$rp[k]; rm <- s$rm[k]
tb <- read.csv(file.path(dir, "tbill_3m.csv"), colClasses = "character")
tb$f <- as.Date(tb$DATE, "%m/%d/%Y"); tb$x <- suppressWarnings(as.numeric(tb$DTB3)); tb <- tb[!is.na(tb$x) & !is.na(tb$f), ]
tb <- tb[order(tb$f), ]; rf <- tb$x[findInterval(as.numeric(f), as.numeric(tb$f))] / 100 / 252
dm <- f <= fin; e <- (rp - rf)[dm]; em <- (rm - rf)[dm]; n <- length(e); L <- floor(4 * (n / 100)^(2/9))
lrv <- function(x) { d <- x - mean(x); V <- mean(d^2); for (j in 1:L) V <- V + 2 * (1 - j/(L+1)) * sum(d[-(1:j)] * d[1:(n-j)]) / n; V }
fit <- lm(e ~ em); X <- cbind(1, em); u <- resid(fit); B <- solve(crossprod(X))
Sx <- crossprod(X * u); for (j in 1:L) { G <- crossprod(X[-(1:j), ] * u[-(1:j)], X[1:(n-j), ] * u[1:(n-j)]); Sx <- Sx + (1 - j/(L+1)) * (G + t(G)) }
r <- rp; rd <- r[dm]; s0 <- var(rd)
g <- function(a, b, x, m = length(x)) { h <- numeric(m); h[1] <- s0; for (t in 2:m) h[t] <- (1-a-b)*s0 + a*x[t-1]^2 + b*h[t-1]; h }
best <- c(-Inf, NA, NA)
for (aa in seq(0.01, 0.30, 0.01)) for (bb in seq(0.50, 0.98, 0.01)) if (aa + bb < 0.995) {
  h <- g(aa, bb, rd); ll <- -0.5 * sum(log(2*pi) + log(h) + rd^2/h); if (ll > best[1] + 1e-12) best <- c(ll, aa, bb) }
N <- length(r); fm <- which(!dm)
hg <- g(best[2], best[3], r); hr <- numeric(N); hr[1] <- s0; for (t in 2:N) hr[t] <- lam*hr[t-1] + (1-lam)*r[t-1]^2
hh <- sapply(fm, function(t) var(r[(t-v):(t-1)]))
q <- function(h, x) mean(log(h) + x^2/h)
ql <- c(q(hh, r[fm]), q(hr[fm], r[fm]), q(hg[fm], r[fm]))
yo <- c(T_CLASICO = mean(e)/(sd(e)/sqrt(n)), T_NW = mean(e)/sqrt(lrv(e)/n), ALFA_ANUAL = 252*coef(fit)[[1]],
        T_ALFA_NW = coef(fit)[[1]]/sqrt((B %*% Sx %*% B)[1,1]), GARCH_ALFA = best[2], GARCH_BETA = best[3],
        QLIKE_HIST = ql[1], QLIKE_EWMA = ql[2], QLIKE_GARCH = ql[3], MEJOR_MODELO = which.min(ql))
x <- read.csv(mio); m <- setNames(x$valor, x$metrica)[names(yo)]
print(data.frame(herramienta = m, independiente = yo, dif_rel = abs(m - yo)/abs(yo)), digits = 8)
