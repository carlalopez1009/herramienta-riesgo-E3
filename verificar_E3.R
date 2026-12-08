# =============================================================================
# FIN443 - E3 Parte B: verificaciones independientes de herramienta_E3.R
# Autora: Carla López
# Uso:  Rscript verificar_E3.R <carpeta_datos> <carpeta_salida_de_la_herramienta>
# Ej.:  Rscript verificar_E3.R ../base_E3 salida
#
# 1. Rehace el lector del D4 por OTRO camino (joins de data.table: non-equi para ticker->id,
#    rolling join para el tipo de cambio) y compara las series diarias con serie_cartera.csv.
# 2. Recalcula las metricas del D4 desde esa serie independiente.
# 3. D5: paridad put-call, binomial y Monte Carlo contra Black-Scholes, DV01 = D x V x 1 pb,
#    duracion + convexidad mas cerca del cambio real que la duracion sola, RMSE y limites de la
#    curva, y r = z(T) con la curva reconstruida desde los betas.
# 4. D6: t de Newey-West contra sandwich::NeweyWest, L = 0 contra el t clasico, log-verosimilitud del
#    GARCH con dnorm, QLIKE recalculado.
# No modifica la carpeta de datos.
# =============================================================================
suppressPackageStartupMessages(library(data.table))
a <- commandArgs(TRUE)
if (length(a) < 2) stop("Uso: Rscript verificar_E3.R <carpeta_datos> <carpeta_salida>")
D <- a[1]; S <- a[2]
ent <- function(f) file.path(D, f); sal <- function(f) file.path(S, f)
ok  <- function(c, m) cat(if (isTRUE(c)) "[OK]   " else "[FALLA]", m, "\n")
num <- function(x) as.numeric(sub(",", ".", x, fixed = TRUE))
leer <- function(f) fread(f, colClasses = "character", sep = "auto")
res <- function(f) { x <- read.csv(sal(f)); setNames(x$valor, x[[1]]) }
R4 <- res("d4_riesgo.csv"); R5 <- res("d5_resultados.csv"); R6 <- res("d6_resultados.csv"); E3 <- res("resultados_E3.csv")
pr4 <- read.csv(ent("parametros_riesgo.csv")); pr5 <- read.csv(ent("parametros_D5.csv")); pr6 <- read.csv(ent("parametros_D6.csv"))
cart <- read.csv(sal("cartera_usada.csv"))
cat("Cartera usada:", nrow(cart), "emisores\n\n")

# ---------------------------------------------------------------------------
# 1. Lector independiente
# ---------------------------------------------------------------------------
ma <- leer(ent("maestro_emisores.csv"))[, .(id, ticker, desde = as.IDate(desde), hasta = as.IDate(hasta))]
sa <- fread(ent("salidas_de_bolsa.csv"), sep = ";", colClasses = "character")[, .(id, ult = as.IDate(ultimo_dia), rf = num(retorno_final))]
tc <- fread(ent("tipo_cambio.csv"), sep = ";", colClasses = "character")
tc <- unique(tc[, .(fecha = as.IDate(fecha, format = "%d-%m-%Y"), x = num(clp_por_usd))][!is.na(x)], by = "fecha", fromLast = TRUE)
ps <- fread(ent("precios_SCL.csv"), sep = ";", colClasses = "character")
ps <- ps[, .(fecha = as.IDate(fecha, format = "%d/%m/%Y"), ticker, p = num(cierre), ver = num(version), scl = TRUE)]
pn <- fread(ent("precios_NYC.csv"), sep = ",", colClasses = "character")
pn <- pn[, .(fecha = as.IDate(date), ticker, p = num(close), ver = num(version), scl = FALSE)]
px <- rbind(ps, pn); rm(ps, pn)
dias <- sort(unique(px$fecha))
px <- px[order(fecha, ticker, -ver)][!duplicated(px[order(fecha, ticker, -ver), .(fecha, ticker)])]
px[, f2 := fecha]
px <- ma[px, on = .(ticker, desde <= f2, hasta >= f2), .(id = x.id, fecha = i.fecha, p = i.p, scl = i.scl)][!is.na(id)]
px <- sa[px, on = "id"][is.na(ult) | fecha <= ult][, .(id, fecha, p, scl)]
tcd <- data.table(fecha = dias); tcd <- tc[tcd, on = "fecha", roll = Inf]
if (anyNA(tcd$x)) tcd[is.na(x), x := tc$x[1]]
px <- tcd[px, on = "fecha"][, x := fifelse(scl, x, 1)]
ev <- leer(ent("eventos_corporativos.csv"))[, .(ticker, fecha = as.IDate(fecha), tipo = toupper(tipo), valor = num(valor))]
ev[, f2 := fecha]
ev <- ma[ev, on = .(ticker, desde <= f2, hasta >= f2), .(id = x.id, fecha = i.fecha, tipo = i.tipo, valor = i.valor)][!is.na(id)]
evs <- ev[grepl("^SPLIT", tipo), .(k = prod(valor)), by = .(id, fecha)]
evd <- ev[grepl("^DIV", tipo), .(dv = sum(valor)), by = .(id, fecha)]
px <- evd[evs[px, on = .(id, fecha)], on = .(id, fecha)]
px[is.na(k), k := 1]; px[is.na(dv), dv := 0]
setorder(px, id, fecha)
px[, pu_prev := shift(p / x), by = id]
px[, `:=`(r = (p * k / x + dv / x) / pu_prev - 1, rpx = (p * k / x) / pu_prev - 1, rdv = (dv / x) / pu_prev)]
px <- px[is.finite(r)]
w <- setNames(cart$peso, cart$id)
px[, wt := fifelse(id %in% names(w), w[id], 0)]
dia <- px[, .(sm = sum(r), n = .N, rp = sum(wt * r), rpx = sum(wt * rpx), d = sum(wt * rdv)), by = fecha]
dia <- dia[data.table(fecha = dias), on = "fecha"]
for (cc in c("sm", "n", "rp", "rpx", "d")) set(dia, which(is.na(dia[[cc]])), cc, 0)
for (k in seq_len(nrow(sa))) {                              # retorno final el dia habil siguiente a la salida
  j <- which(dias > sa$ult[k])[1]
  if (!is.na(j)) {
    wk <- if (sa$id[k] %in% names(w)) w[[sa$id[k]]] else 0
    dia[j, `:=`(sm = sm + sa$rf[k], n = n + 1, rp = rp + wk * sa$rf[k], rpx = rpx + wk * sa$rf[k])]
  }
}
dia[, rm := fifelse(n > 0, sm / n, 0)]
sc <- fread(sal("serie_cartera.csv"))
ok(nrow(sc) == nrow(dia) && all(as.IDate(sc$fecha) == dia$fecha), sprintf("mismos %d dias del fondo", nrow(dia)))
dif <- c(max(abs(sc$r_total - dia$rp)), max(abs(sc$r_precio - dia$rpx)), max(abs(sc$r_dividendo - dia$d)), max(abs(sc$r_mercado - dia$rm)))
ok(all(dif < 1e-12), sprintf("lector independiente = herramienta (dif. max.: total %.1e, precio %.1e, dividendo %.1e, mercado %.1e)",
                             dif[1], dif[2], dif[3], dif[4]))

# ---------------------------------------------------------------------------
# 2. Metricas del D4 desde la serie independiente
# ---------------------------------------------------------------------------
al <- pr4$alfa; v <- pr4$ventana
x <- dia[fecha >= as.IDate(pr4$inicio)]; L <- -x$rp; n <- length(L)
vh <- quantile(L, al, names = FALSE)
chk <- c(N_DIAS = n, RET_ACUM = prod(1 + x$rp) - 1, VAR_HIST = vh, ES_HIST = mean(L[L >= vh]),
         VAR_NORMAL = mean(L) + sd(L) * qnorm(al), ES_NORMAL = mean(L) + sd(L) * dnorm(qnorm(al)) / (1 - al),
         BETA_MERCADO = unname(coef(lm(x$rp ~ x$rm))[2]))
I <- sapply((v + 1):n, function(t) as.integer(L[t] > quantile(L[(t - v):(t - 1)], al, names = FALSE)))
Tn <- length(I); xI <- sum(I); p0 <- 1 - al
lr <- -2 * ((Tn - xI) * log(1 - p0) + xI * log(p0) - (Tn - xI) * log(1 - xI / Tn) - xI * log(xI / Tn))
chk <- c(chk, BT_INCUMPL_HIST = xI, KUPIEC_PVALOR = 1 - pchisq(lr, 1))
rel <- abs(chk - E3[names(chk)]) / abs(chk)
ok(all(rel < 1e-9), sprintf("D4 recalculado (%d metricas; dif. rel. max. %.1e)", length(chk), max(rel)))

# ---------------------------------------------------------------------------
# 3. D5
# ---------------------------------------------------------------------------
ok(abs(R5[["PARIDAD"]]) < 1e-10, sprintf("paridad put-call = %.1e", R5[["PARIDAD"]]))
ok(abs(R5[["BIN_PUT"]] - R5[["BS_PUT"]]) < 0.01, sprintf("binomial (%.5f) a menos de 0,01 de BS (%.5f)", R5[["BIN_PUT"]], R5[["BS_PUT"]]))
ok(abs(R5[["MC_PUT"]] - R5[["BS_PUT"]]) < 4 * R5[["MC_SE"]], sprintf("Monte Carlo a %.2f errores estandar de BS", abs(R5[["MC_PUT"]] - R5[["BS_PUT"]]) / R5[["MC_SE"]]))
ok(abs(R5[["DV01"]] - R5[["DURACION_MOD"]] * R5[["VALOR_BONOS"]] * 1e-4) < 1e-6, "DV01 = D x V x 1 pb")
ok(abs(R5[["CAMBIO_SHOCK_DUR_CONV"]] - R5[["CAMBIO_SHOCK_REAL"]]) < abs(R5[["CAMBIO_SHOCK_DURACION"]] - R5[["CAMBIO_SHOCK_REAL"]]),
   "duracion + convexidad se acerca mas al cambio real que la duracion sola")
cv <- read.csv(sal("d5_curva.csv"))
ok(sqrt(mean((cv$z_continua - cv$z_nss)^2)) * 1e4 - R5[["NSS_RMSE_PB"]] < 1e-8, sprintf("RMSE de la curva = %.3f pb", R5[["NSS_RMSE_PB"]]))
ok(R5[["NSS_B0"]] > 0 && R5[["NSS_B0"]] + R5[["NSS_B1"]] > 0, sprintf("limites de la curva: z(inf) = %.4f, z(0) = %.4f", R5[["NSS_B0"]], R5[["NSS_B0"]] + R5[["NSS_B1"]]))
# la curva reconstruida desde los betas reportados reproduce r = z(T)
z <- function(m) { f <- function(m, t) (1 - exp(-m / t)) / (m / t)
  R5[["NSS_B0"]] + R5[["NSS_B1"]] * f(m, R5[["NSS_TAU1"]]) + R5[["NSS_B2"]] * (f(m, R5[["NSS_TAU1"]]) - exp(-m / R5[["NSS_TAU1"]])) +
  R5[["NSS_B3"]] * (f(m, R5[["NSS_TAU2"]]) - exp(-m / R5[["NSS_TAU2"]])) }
ok(abs(z(pr5$T) - R5[["R_T"]]) < 1e-12, sprintf("r = z(T) = %.6f", R5[["R_T"]]))
# ---------------------------------------------------------------------------
# 4. D6
# ---------------------------------------------------------------------------
fo <- read.csv(sal("d6_fuera_de_muestra.csv"))
x6 <- dia[fecha >= as.IDate(pr6$inicio)]
tb <- fread(ent("tbill_3m.csv"), colClasses = "character")[, .(fecha = as.IDate(DATE, format = "%m/%d/%Y"), y = suppressWarnings(as.numeric(DTB3)))]
tb <- tb[!is.na(y) & !is.na(fecha)][order(fecha)]
x6 <- tb[x6, on = "fecha", roll = Inf]
x6[, `:=`(e = rp - y / 100 / 252, em = rm - y / 100 / 252)]
dm <- x6[fecha <= as.IDate(pr6$fin_estimacion)]; n6 <- nrow(dm); L6 <- floor(4 * (n6 / 100)^(2 / 9))
m0 <- lm(e ~ 1, data = dm); m1 <- lm(e ~ em, data = dm)
tnw  <- coef(m0)[1] / sqrt(sandwich::NeweyWest(m0, lag = L6, prewhite = FALSE, adjust = FALSE)[1, 1])
tanw <- coef(m1)[1] / sqrt(sandwich::NeweyWest(m1, lag = L6, prewhite = FALSE, adjust = FALSE)[1, 1])
ok(abs(tnw - E3[["T_NW"]]) < 1e-8 && abs(tanw - E3[["T_ALFA_NW"]]) < 1e-8,
   sprintf("Newey-West = sandwich::NeweyWest (t = %.4f, t alfa = %.4f)", tnw, tanw))
t0nw <- coef(m0)[1] / sqrt(sandwich::NeweyWest(m0, lag = 0, prewhite = FALSE, adjust = FALSE)[1, 1])
ok(abs(t0nw - E3[["T_CLASICO"]]) / E3[["T_CLASICO"]] < 0.01, sprintf("con L = 0 el t NW (%.4f) ~ t clasico (%.4f)", t0nw, E3[["T_CLASICO"]]))
ok(abs(252 * coef(m1)[1] - E3[["ALFA_ANUAL"]]) < 1e-12, sprintf("alfa anual = 252 a = %.5f (lm)", 252 * coef(m1)[1]))
r6 <- dm$rp; s0 <- var(r6); ga <- E3[["GARCH_ALFA"]]; gb <- E3[["GARCH_BETA"]]
h <- numeric(n6); h[1] <- s0; for (t in 2:n6) h[t] <- (1 - ga - gb) * s0 + ga * r6[t - 1]^2 + gb * h[t - 1]
ok(abs(sum(dnorm(r6, 0, sqrt(h), log = TRUE)) - R6[["GARCH_LOGVER"]]) < 1e-6, "log-verosimilitud GARCH = suma de dnorm(log = TRUE)")
ok(R6[["GARCH_LOGVER"]] >= R6[["LOGVER_D4"]], "el GARCH estimado tiene mayor log-verosimilitud que el del D4 (o igual)")
ql <- c(mean(log(fo$h_hist) + fo$r^2 / fo$h_hist), mean(log(fo$h_rm) + fo$r^2 / fo$h_rm), mean(log(fo$h_garch) + fo$r^2 / fo$h_garch))
ok(max(abs(ql - E3[c("QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH")])) < 1e-12 && which.min(ql) == E3[["MEJOR_MODELO"]],
   sprintf("QLIKE recalculado; mejor modelo = %d", which.min(ql)))
fm1 <- which(x6$fecha > as.IDate(pr6$fin_estimacion))[1]
ok(abs(fo$h_hist[1] - var(x6$rp[(fm1 - pr6$ventana):(fm1 - 1)])) < 1e-15, "el pronostico historico del primer dia FM usa solo t-ventana ... t-1")
cat("\nListo.\n")
