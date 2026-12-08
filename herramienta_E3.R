# =============================================================================
# FIN443 - Examen E3, Parte B: herramienta de riesgo de una cartera (D4 + D5 + D6)
# Autora: Carla López   RUT: 21656597-5
#
# Uso (un solo comando, desde la carpeta del repositorio):
#   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Ejemplo:
#   Rscript herramienta_E3.R ../base_E3 21656597-5 salida
#
# Toma la cartera de <RUT> desde <carpeta_datos>/carteras_E3.csv, lee las bases crudas UNA vez
# (lector del D4: reglas 1 a 7) y calcula:
#   D4  riesgo y backtest del VaR (parametros_riesgo.csv)
#   D5  cobertura con opciones y riesgo de tasas (parametros_D5.csv, tasas_mercado.csv, bonos_fondo.csv)
#   D6  habilidad o suerte (Newey-West), GARCH estimado y validacion fuera de muestra (parametros_D6.csv, tbill_3m.csv)
# Escribe <carpeta_salida>/resultados_E3.csv (metrica,valor: las 30 metricas del examen, en orden) y
# las salidas completas de cada pieza (ver LEEME.md). No escribe nada en la carpeta de datos.
#
# Origen del codigo: es la union de mis programas desafio4.R, desafio5.R y desafio6.R (que pasaron
# sus pruebas), reorganizados en funciones para que el lector de datos crudos se ejecute una sola vez.
# =============================================================================
options(warn = 1, stringsAsFactors = FALSE, scipen = 0)
t0  <- Sys.time()
msg <- function(...) cat(sprintf("[%5.1f min] ", as.numeric(difftime(Sys.time(), t0, units = "mins"))), ..., "\n", sep = "")

# ---------------------------------------------------------------------------
# 0. Argumentos: carpeta de datos, RUT y carpeta de salida (sin rutas fijas)
# ---------------------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) {
  stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>", call. = FALSE)
}
DATOS <- normalizePath(args[1], winslash = "/", mustWork = FALSE)
RUT   <- args[2]
if (!dir.exists(DATOS)) stop("No existe la carpeta de datos: ", args[1], call. = FALSE)
dir.create(args[3], recursive = TRUE, showWarnings = FALSE)
SALIDA <- normalizePath(args[3], winslash = "/", mustWork = TRUE)
if (identical(tolower(SALIDA), tolower(DATOS)))
  stop("La carpeta de salida no puede ser la carpeta de datos (la herramienta no modifica los datos).", call. = FALSE)
ent <- function(f) file.path(DATOS, f)          # archivo de entrada
sal <- function(f) file.path(SALIDA, f)         # archivo de salida
necesarios <- c("maestro_emisores.csv", "precios_SCL.csv", "precios_NYC.csv", "tipo_cambio.csv",
                "eventos_corporativos.csv", "salidas_de_bolsa.csv", "parametros_riesgo.csv",
                "tasas_mercado.csv", "bonos_fondo.csv", "parametros_D5.csv",
                "tbill_3m.csv", "parametros_D6.csv", "carteras_E3.csv")
falta <- necesarios[!file.exists(ent(necesarios))]
if (length(falta) > 0) stop("Faltan archivos en la carpeta de datos: ", paste(falta, collapse = ", "), call. = FALSE)
msg("Datos: ", DATOS, " | RUT: ", RUT, " | Salida: ", SALIDA)

# ---------------------------------------------------------------------------
# 1. Utilidades de lectura (las de mis desafios)
# ---------------------------------------------------------------------------
lineas <- function(f) {                          # lineas utiles: sin comentarios del proveedor ni vacias
  con <- file(f, encoding = "UTF-8-BOM"); l <- readLines(con, warn = FALSE); close(con)
  l[!grepl("^\\s*#", l) & nzchar(trimws(l))]
}
sep_txt <- function(l1) if (grepl(";", l1, fixed = TRUE)) ";" else if (grepl("\t", l1, fixed = TRUE)) "\t" else ","
sep_de  <- function(f) { l <- lineas(f); if (length(l) == 0) "," else sep_txt(l[1]) }
a_num   <- function(x) suppressWarnings(as.numeric(sub(",", ".", trimws(as.character(x)), fixed = TRUE)))
leer_chico <- function(f) {                      # todo como texto
  l <- lineas(f)
  read.table(text = l, header = TRUE, sep = sep_txt(l[1]), colClasses = "character", quote = "\"",
             comment.char = "", strip.white = TRUE, fill = TRUE, stringsAsFactors = FALSE,
             check.names = FALSE, na.strings = character(0))
}
parse_fecha <- function(x, fmts) {               # texto -> dias desde 1970; prueba formatos en orden
  u <- unique(x); d <- rep(NA_real_, length(u))
  for (f in fmts) {
    fal <- is.na(d) & !is.na(u)
    if (!any(fal)) break
    d[fal] <- as.numeric(as.Date(u[fal], format = f))
  }
  d[match(x, u)]
}
F_ISO <- c("%Y-%m-%d", "%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d")
F_SCL <- c("%d/%m/%Y", "%Y-%m-%d", "%d-%m-%Y")
F_TC  <- c("%d-%m-%Y", "%d/%m/%Y", "%Y-%m-%d")
col_de <- function(df, nombre, pos) {            # columna por nombre; si no esta, por posicion
  nm <- tolower(trimws(names(df)))
  j  <- match(tolower(nombre), nm)
  if (is.na(j)) j <- pos
  if (is.na(j) || j > ncol(df)) return(rep(NA_character_, nrow(df)))
  df[[j]]
}
fecha_txt <- function(d) format(as.Date(d, origin = "1970-01-01"))
fmt <- function(x) vapply(as.numeric(x), function(u) {   # punto decimal, sin notacion cientifica en enteros
  if (is.na(u)) "NA" else if (u == round(u) && abs(u) < 1e15) format(u, scientific = FALSE, trim = TRUE)
  else format(u, digits = 15, trim = TRUE)
}, character(1))
escribir <- function(v, archivo, col1 = "metrica")
  write.csv(setNames(data.frame(names(v), fmt(v)), c(col1, "valor")), sal(archivo), row.names = FALSE, quote = FALSE)
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))

# ---------------------------------------------------------------------------
# 2. Cartera del RUT (carteras_E3.csv: rut,id,peso)
# ---------------------------------------------------------------------------
norm_rut <- function(x) toupper(gsub("[^0-9kK]", "", x))          # sin puntos, guion ni espacios
cr  <- leer_chico(ent("carteras_E3.csv"))
crr <- norm_rut(col_de(cr, "rut", 1))
sel <- crr == norm_rut(RUT)
if (!any(sel)) stop("El RUT ", RUT, " no esta en carteras_E3.csv", call. = FALSE)
cart <- data.frame(id = trimws(col_de(cr, "id", 2))[sel], peso = a_num(col_de(cr, "peso", 3))[sel])
write.csv(cart, sal("cartera_usada.csv"), row.names = FALSE, quote = FALSE)
msg("Cartera del RUT ", RUT, ": ", nrow(cart), " emisores, suma de pesos = ", format(sum(cart$peso), digits = 10))

# ---------------------------------------------------------------------------
# 3. Parametros de cada pieza
# ---------------------------------------------------------------------------
param <- function(f) { pr <- leer_chico(ent(f)); function(nm, pos = NA) trimws(col_de(pr, nm, pos)[1]) }
P4 <- param("parametros_riesgo.csv")
p4 <- list(alfa = a_num(P4("alfa", 1)), v = as.integer(round(a_num(P4("ventana", 2)))),
           inicio = parse_fecha(P4("inicio", 3), F_ISO), lam = a_num(P4("lambda", 4)),
           ga = a_num(P4("garch_alfa", 5)), gb = a_num(P4("garch_beta", 6)))
P5 <- param("parametros_D5.csv")
p5 <- list(fval = parse_fecha(P5("fecha_valoracion", 1), F_ISO), inicio = parse_fecha(P5("inicio", 2), F_ISO),
           v = as.integer(round(a_num(P5("ventana", 3)))), lam = a_num(P5("lambda", 4)),
           ga = a_num(P5("garch_alfa", 5)), gb = a_num(P5("garch_beta", 6)), S0 = a_num(P5("s0", 7)),
           kput = a_num(P5("k_put", 8)), Tm = a_num(P5("t", 9)), H = as.integer(round(a_num(P5("horizonte_dias", 10)))),
           Nbin = as.integer(round(a_num(P5("n_binomial", 11)))), nmc = as.integer(round(a_num(P5("n_mc", 12)))),
           seed = as.integer(round(a_num(P5("semilla_mc", 13)))), shock = a_num(P5("shock_pb", 14)) / 10000)
P6 <- param("parametros_D6.csv")
p6 <- list(inicio = parse_fecha(P6("inicio", 1), F_ISO), fin = parse_fecha(P6("fin_estimacion", 2), F_ISO),
           alfa = a_num(P6("alfa", 3)), v = as.integer(round(a_num(P6("ventana", 4)))),
           lam = a_num(P6("lambda", 5)), ga4 = a_num(P6("garch_alfa_d4", 6)), gb4 = a_num(P6("garch_beta_d4", 7)))
for (nm in c("p4", "p6")) { x <- get(nm); if (isTRUE(x$alfa > 1)) { x$alfa <- x$alfa / 100; assign(nm, x) } }  # por si viene 99
msg(sprintf("D4: alfa=%s ventana=%d inicio=%s lambda=%s garch=(%s,%s)", p4$alfa, p4$v, fecha_txt(p4$inicio), p4$lam, p4$ga, p4$gb))
msg(sprintf("D5: fecha_val=%s inicio=%s ventana=%d S0=%s k_put=%s T=%s H=%d N=%d n_mc=%d semilla=%d shock=%s",
            fecha_txt(p5$fval), fecha_txt(p5$inicio), p5$v, p5$S0, p5$kput, p5$Tm, p5$H, p5$Nbin, p5$nmc, p5$seed, p5$shock))
msg(sprintf("D6: inicio=%s fin_estimacion=%s alfa=%s ventana=%d lambda=%s garch D4=(%s,%s)",
            fecha_txt(p6$inicio), fecha_txt(p6$fin), p6$alfa, p6$v, p6$lam, p6$ga4, p6$gb4))

# ===========================================================================
# 4. LECTOR DEL D4 (reglas 1 a 7), una sola vez para todo el panel
#    Devuelve por dia del fondo: retorno total de la cartera (USD), retorno de precio (cuota sin
#    dividendo), parte del retorno que viene de dividendos e indice de mercado equiponderado.
# ===========================================================================
leer_panel <- function(cart) {
  ma     <- leer_chico(ent("maestro_emisores.csv"))           # id,ticker,bolsa,moneda,desde,hasta
  mid    <- trimws(ma[[1]]); mtk <- trimws(ma[[2]])
  mdesde <- parse_fecha(ma[[5]], F_ISO); mhasta <- parse_fecha(ma[[6]], F_ISO)
  ids    <- unique(mid); nIds <- length(ids)
  idx_m  <- match(mid, ids)
  mocc   <- ave(seq_along(mtk), mtk, FUN = seq_along)        # ocurrencia del ticker (si se reutiliza)
  mapear_id <- function(tk, fd) {                            # regla 3: ticker + fecha -> id vigente
    res <- rep(NA_integer_, length(tk))
    for (k in seq_len(max(mocc))) {
      s  <- which(mocc == k)
      j  <- match(tk, mtk[s])
      ok <- is.na(res) & !is.na(j) & fd >= mdesde[s][j] & fd <= mhasta[s][j]
      ok[is.na(ok)] <- FALSE
      res[ok] <- idx_m[s][j[ok]]
    }
    res
  }
  ci <- match(cart$id, ids)
  if (anyNA(ci)) msg("AVISO: ids de la cartera que no estan en el maestro: ", paste(cart$id[is.na(ci)], collapse = ","))
  wid <- numeric(nIds)
  for (k in seq_along(ci)) if (!is.na(ci[k])) wid[ci[k]] <- wid[ci[k]] + cart$peso[k]

  sa      <- leer_chico(ent("salidas_de_bolsa.csv"))         # id;ultimo_dia;evento;retorno_final
  sal_idx <- match(trimws(sa[[1]]), ids); sal_ult <- parse_fecha(sa[[2]], F_ISO); sal_rf <- a_num(sa[[4]])
  oks     <- !is.na(sal_idx) & !is.na(sal_ult) & !is.na(sal_rf)
  sal_idx <- sal_idx[oks]; sal_ult <- sal_ult[oks]; sal_rf <- sal_rf[oks]
  ultimo  <- rep(Inf, nIds); ultimo[sal_idx] <- sal_ult

  tc  <- leer_chico(ent("tipo_cambio.csv"))                  # fecha;clp_por_usd
  tcd <- parse_fecha(tc[[1]], F_TC); tcv <- a_num(tc[[2]])
  okt <- !is.na(tcd) & !is.na(tcv); tcd <- tcd[okt]; tcv <- tcv[okt]
  o   <- order(tcd); tcd <- tcd[o]; tcv <- tcv[o]
  ul  <- c(tcd[-1L] != tcd[-length(tcd)], TRUE); tcd <- tcd[ul]; tcv <- tcv[ul]
  if (length(tcd) == 0) stop("tipo_cambio.csv sin datos validos")

  ev  <- leer_chico(ent("eventos_corporativos.csv"))         # ticker,fecha,tipo,valor
  fdE <- parse_fecha(ev[[2]], F_ISO)
  idE <- mapear_id(trimws(ev[[1]]), fdE)
  ev  <- data.frame(id = idE, fd = fdE, tipo = toupper(trimws(ev[[3]])), valor = a_num(ev[[4]]))
  ev  <- ev[!is.na(ev$id) & !is.na(ev$fd) & !is.na(ev$valor), ]
  ev$es_split <- grepl("^SPLIT", ev$tipo)
  ev$es_div   <- grepl("^DIV", ev$tipo)

  usa_dt <- requireNamespace("data.table", quietly = TRUE)
  if (!usa_dt) msg("AVISO: no esta instalado 'data.table'; se lee con R base (mas lento).")
  leer_precios <- function(f) {
    msg("  leyendo ", basename(f))
    sep <- sep_de(f); dec <- if (sep == ";") "," else "."
    if (usa_dt) {
      x <- data.table::fread(f, sep = sep, dec = dec, header = TRUE, colClasses = list(character = 1:2),
                             integer64 = "double", data.table = FALSE, showProgress = FALSE)
      data.frame(fecha = as.character(x[[1]]), ticker = trimws(as.character(x[[2]])),
                 precio = if (is.numeric(x[[3]])) as.numeric(x[[3]]) else a_num(x[[3]]),
                 version = if (is.numeric(x[[5]])) as.numeric(x[[5]]) else a_num(x[[5]]))
    } else {
      x <- read.table(f, header = TRUE, sep = sep, dec = dec, quote = "\"", comment.char = "",
                      colClasses = c("character", "character", "numeric", "NULL", "numeric"),
                      strip.white = TRUE, fill = TRUE)
      names(x) <- c("fecha", "ticker", "precio", "version"); x$ticker <- trimws(x$ticker); x
    }
  }
  dedup <- function(fd, tk_chr, ver) {                       # regla 2: por (fecha, ticker) la version mas alta
    ut  <- unique(tk_chr); tk <- match(tk_chr, ut)
    key <- fd * (length(ut) + 1) + tk
    ver[is.na(ver)] <- -1
    ord <- order(key, ver, method = "radix")
    ks  <- key[ord]
    ult <- c(ks[-1L] != ks[-length(ks)], TRUE); ult[is.na(ult)] <- TRUE
    ord[ult]
  }
  preparar <- function(x, fmts) {
    fd   <- parse_fecha(x$fecha, fmts)
    out  <- list(n = nrow(x), fechas = unique(fd[!is.na(fd)]))
    keep <- dedup(fd, x$ticker, x$version)
    out$dup <- out$n - length(keep)
    fd <- fd[keep]; tk <- x$ticker[keep]; p <- x$precio[keep]
    id <- mapear_id(tk, fd)
    ok <- !is.na(id) & !is.na(fd); id <- id[ok]; fd <- fd[ok]; p <- p[ok]
    post <- fd > ultimo[id]                                  # regla 4: filas despues de la salida
    out$post <- sum(post)
    out$id <- id[!post]; out$fd <- fd[!post]; out$p <- p[!post]
    out
  }
  S <- preparar(leer_precios(ent("precios_SCL.csv")), F_SCL); invisible(gc())
  N <- preparar(leer_precios(ent("precios_NYC.csv")), F_ISO); invisible(gc())
  msg("  SCL: ", S$n, " filas (", S$dup, " corregidas, ", S$post, " post-salida) | NYC: ", N$n, " filas (",
      N$dup, " corregidas, ", N$post, " post-salida)")

  dias <- sort(unique(c(S$fechas, N$fechas)))                # regla 1: dias del fondo
  nd   <- length(dias)
  pos  <- findInterval(dias, tcd); pos[pos < 1L] <- 1L       # regla 5: ultimo TC disponible
  tcfondo <- tcv[pos]
  calidad <- c(FILAS_SCL = S$n, FILAS_NYC = N$n, DIAS_FONDO = nd, PARES_DUPLICADOS = S$dup + N$dup,
               EMISORES_CON_CAMBIO_TICKER = sum(tapply(mtk, mid, function(x) length(unique(x))) > 1),
               DIAS_FONDO_SIN_TC = sum(!(dias %in% tcd)), FILAS_POST_SALIDA = S$post + N$post,
               SPLITS_CARTERA = sum(ev$es_split & ev$id %in% ci), DIVIDENDOS_CARTERA = sum(ev$es_div & ev$id %in% ci))

  id    <- c(S$id, N$id); fd <- c(S$fd, N$fd); p <- c(S$p, N$p)
  esscl <- c(rep(TRUE, length(S$id)), rep(FALSE, length(N$id)))
  rm(S, N); invisible(gc())
  Nf <- length(id)
  xr <- tcfondo[match(fd, dias)]; xr[!esscl] <- 1            # CLP por USD el dia (1 en NYC)
  rm(esscl)
  key <- id * 1e7 + fd
  agregar_ev <- function(sub, producto) {
    ks <- sub$id * 1e7 + sub$fd; u <- unique(ks); g <- match(ks, u)
    val <- if (producto) exp(as.vector(rowsum(log(sub$valor), g))) else as.vector(rowsum(sub$valor, g))
    list(u = u, val = val)
  }
  kk <- rep(1, Nf); dd <- rep(0, Nf)
  sp <- ev[ev$es_split, ]
  if (nrow(sp) > 0) { a <- agregar_ev(sp, TRUE);  m <- match(key, a$u); h <- !is.na(m); kk[h] <- a$val[m[h]] }
  dv <- ev[ev$es_div, ]
  if (nrow(dv) > 0) { a <- agregar_ev(dv, FALSE); m <- match(key, a$u); h <- !is.na(m); dd[h] <- a$val[m[h]] }
  rm(key); invisible(gc())

  pu  <- p / xr                                              # precio en USD
  npx <- pu * kk                                             # parte de precio (con split)
  ndv <- dd / xr                                             # dividendo en USD
  rm(p, xr, kk, dd); invisible(gc())
  o   <- order(id, fd, method = "radix")
  id  <- id[o]; fd <- fd[o]; pu <- pu[o]; npx <- npx[o]; ndv <- ndv[o]
  rm(o); invisible(gc())
  same <- c(FALSE, id[-1L] == id[-Nf])                       # hay fila anterior del mismo emisor
  prev <- c(NA, pu[-Nf])
  r    <- (npx + ndv) / prev - 1                             # regla 6: retorno total en USD
  rpx  <- npx / prev - 1                                     # retorno de precio (cuota, sin dividendo)
  rdv  <- ndv / prev                                         # parte del retorno que viene del dividendo
  r[!same] <- NA; rpx[!same] <- NA; rdv[!same] <- NA
  valid <- is.finite(r) & is.finite(rpx) & is.finite(rdv)

  dayidx <- match(fd, dias)
  suma <- function(x, g) { out <- numeric(nd); if (length(x) > 0) { s <- rowsum(x, g); out[as.integer(rownames(s))] <- s[, 1] }; out }
  msum <- suma(r[valid], dayidx[valid])                      # mercado equiponderado con todos los emisores
  cnt  <- tabulate(dayidx[valid], nbins = nd)
  w    <- wid[id]
  s    <- valid & w > 0
  rp_tot <- suma(w[s] * r[s],   dayidx[s])                   # regla 7: sin retorno ese dia aporta 0
  rp_px  <- suma(w[s] * rpx[s], dayidx[s])
  d_div  <- suma(w[s] * rdv[s], dayidx[s])
  rm(r, rpx, rdv, valid, same, prev, w, s, dayidx, id, fd, pu, npx, ndv); invisible(gc())
  for (k in seq_along(sal_idx)) {                            # regla 4: retorno_final el dia habil siguiente
    j <- findInterval(sal_ult[k], dias) + 1L
    if (j <= nd) {
      msum[j]   <- msum[j] + sal_rf[k]
      cnt[j]    <- cnt[j] + 1
      rp_tot[j] <- rp_tot[j] + wid[sal_idx[k]] * sal_rf[k]
      rp_px[j]  <- rp_px[j]  + wid[sal_idx[k]] * sal_rf[k]   # el retorno final es de precio, no dividendo
    }
  }
  list(dias = dias, r = rp_tot, rpx = rp_px, d = d_div, rm = ifelse(cnt > 0, msum / cnt, 0), calidad = calidad)
}
msg("Lector del D4: leyendo y limpiando las bases crudas ...")
PAN <- leer_panel(cart)
msg("Panel listo: ", length(PAN$dias), " dias del fondo (", fecha_txt(PAN$dias[1]), " a ", fecha_txt(tail(PAN$dias, 1)), ")")
write.csv(data.frame(indicador = names(PAN$calidad), valor = fmt(PAN$calidad)), sal("d4_calidad_datos.csv"),
          row.names = FALSE, quote = FALSE)
write.csv(data.frame(fecha = fecha_txt(PAN$dias), r_total = PAN$r, r_precio = PAN$rpx, r_dividendo = PAN$d,
                     r_mercado = PAN$rm), sal("serie_cartera.csv"), row.names = FALSE)

# ===========================================================================
# 5. PIEZA D4: riesgo y backtest del VaR
# ===========================================================================
pieza_D4 <- function(PAN, p) {
  alfa <- p$alfa; v <- p$v; lam <- p$lam; ga <- p$ga; gb <- p$gb
  s <- PAN$dias >= p$inicio
  fechas <- PAN$dias[s]; rp <- PAN$r[s]; rm_t <- PAN$rm[s]; n <- length(rp)
  if (n < 2 * v + 2) stop("D4: muy pocos dias para la ventana")
  z <- qnorm(alfa); Lp <- -rp
  VAR_HIST   <- quantile(Lp, alfa, names = FALSE)
  ES_HIST    <- mean(Lp[Lp >= VAR_HIST])
  VAR_NORMAL <- -mean(rp) + sd(rp) * z
  ES_NORMAL  <- -mean(rp) + sd(rp) * dnorm(z) / (1 - alfa)
  # backtest rodante: dias t = v+1..n con las v perdidas anteriores
  tt <- (v + 1):n; nb <- length(tt)
  var_h <- es_h <- var_n <- numeric(nb)
  for (q in seq_len(nb)) {
    w <- Lp[(tt[q] - v):(tt[q] - 1)]
    vh <- quantile(w, alfa, names = FALSE)
    var_h[q] <- vh; es_h[q] <- mean(w[w >= vh]); var_n[q] <- mean(w) + sd(w) * z
  }
  # RiskMetrics y GARCH(1,1) con parametros dados (arranque: varianza de los primeros v dias)
  s2 <- numeric(n); s2[v + 1] <- var(rp[1:v])
  for (t in (v + 2):n) s2[t] <- lam * s2[t - 1] + (1 - lam) * rp[t - 1]^2
  sig <- sqrt(s2); var_r <- z * sig[tt]
  omega <- (1 - ga - gb) * s2[v + 1]
  g2 <- numeric(n); g2[v + 1] <- s2[v + 1]
  for (t in (v + 2):n) g2[t] <- omega + ga * rp[t - 1]^2 + gb * g2[t - 1]
  var_g <- z * sqrt(g2[tt])
  # simulacion historica filtrada
  e <- rep(NA_real_, n); e[(v + 1):n] <- Lp[(v + 1):n] / sig[(v + 1):n]
  var_f <- rep(NA_real_, n)
  for (t in (2 * v + 1):n) var_f[t] <- sig[t] * quantile(e[(t - v):(t - 1)], alfa, names = FALSE)
  s2n <- lam * s2[n] + (1 - lam) * rp[n]^2
  Lb <- Lp[tt]
  i_h <- as.integer(Lb > var_h); i_n <- as.integer(Lb > var_n)
  i_r <- as.integer(Lb > var_r); i_g <- as.integer(Lb > var_g)
  vf <- var_f[tt]; i_f <- as.integer(Lb > vf); i_f_ok <- i_f[!is.na(i_f)]
  pruebas <- function(I) {                                   # Kupiec y Christoffersen
    Tn <- length(I); x <- sum(I); pp <- 1 - alfa; ph <- x / Tn
    lr_uc <- -2 * (xlogy(Tn - x, 1 - pp) + xlogy(x, pp)) + 2 * (xlogy(Tn - x, 1 - ph) + xlogy(x, ph))
    a <- I[-Tn]; b <- I[-1L]
    n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
    p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
    p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
    pi_ <- (n01 + n11) / (n00 + n01 + n10 + n11)
    l0 <- xlogy(n00 + n10, 1 - pi_) + xlogy(n01 + n11, pi_)
    l1 <- xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)
    lr_ind <- -2 * (l0 - l1); lr_cc <- lr_uc + lr_ind
    c(lr_uc = lr_uc, p_uc = pchisq(lr_uc, 1, lower.tail = FALSE), lr_ind = lr_ind,
      p_ind = pchisq(lr_ind, 1, lower.tail = FALSE), lr_cc = lr_cc, p_cc = pchisq(lr_cc, 2, lower.tail = FALSE))
  }
  bh <- pruebas(i_h); bn <- pruebas(i_n); br <- pruebas(i_r); bg <- pruebas(i_g); bf <- pruebas(i_f_ok)
  res <- c(VAR_HIST = VAR_HIST, ES_HIST = ES_HIST, VAR_NORMAL = VAR_NORMAL, ES_NORMAL = ES_NORMAL,
           VAR_RM_SIGUIENTE = z * sqrt(s2n), VAR_GARCH_SIGUIENTE = z * sqrt(omega + ga * rp[n]^2 + gb * g2[n]),
           VAR_FHS_SIGUIENTE = sqrt(s2n) * quantile(e[(n - v + 1):n], alfa, names = FALSE),
           N_DIAS = n, RET_ACUM = prod(1 + rp) - 1, BT_N_OBS = nb,
           BT_INCUMPL_HIST = sum(i_h), BT_INCUMPL_NORMAL = sum(i_n), BT_INCUMPL_RM = sum(i_r), BT_INCUMPL_GARCH = sum(i_g),
           KUPIEC_LR = bh[["lr_uc"]], KUPIEC_PVALOR = bh[["p_uc"]], CHRIST_LR_IND = bh[["lr_ind"]],
           CHRIST_PVALOR_IND = bh[["p_ind"]], CHRIST_LR_CC = bh[["lr_cc"]], CHRIST_PVALOR_CC = bh[["p_cc"]],
           KUPIEC_PVALOR_NORMAL = bn[["p_uc"]], CHRIST_PVALOR_CC_NORMAL = bn[["p_cc"]],
           KUPIEC_PVALOR_RM = br[["p_uc"]], CHRIST_PVALOR_CC_RM = br[["p_cc"]],
           KUPIEC_PVALOR_GARCH = bg[["p_uc"]], CHRIST_PVALOR_CC_GARCH = bg[["p_cc"]],
           BT_N_OBS_FHS = length(i_f_ok), BT_INCUMPL_FHS = sum(i_f_ok), KUPIEC_PVALOR_FHS = bf[["p_uc"]],
           CHRIST_PVALOR_CC_FHS = bf[["p_cc"]],
           ES_BT_Z2 = sum(Lb * i_h / es_h) / (nb * (1 - alfa)) - 1,
           RET_ACUM_MERCADO = prod(1 + rm_t) - 1, BETA_MERCADO = cov(rp, rm_t) / var(rm_t),
           VAR_HIST_ACTIVO = quantile(rm_t - rp, alfa, names = FALSE))
  bt <- data.frame(fecha = fecha_txt(fechas[tt]), perdida = Lb, var_hist = var_h, es_hist = es_h, var_normal = var_n,
                   var_rm = var_r, var_garch = var_g, var_fhs = vf, incumpl_hist = i_h, incumpl_normal = i_n,
                   incumpl_rm = i_r, incumpl_garch = i_g, incumpl_fhs = i_f)
  list(res = res, bt = bt)
}
msg("Pieza D4: riesgo y backtest ...")
D4 <- pieza_D4(PAN, p4)
escribir(D4$res, "d4_riesgo.csv")
write.csv(D4$bt, sal("d4_backtest.csv"), row.names = FALSE, quote = FALSE, na = "")
msg(sprintf("  N=%d VaR hist=%.6f ES hist=%.6f | incumpl. hist=%d de %d (esperados %.1f) Kupiec p=%.4f CC p=%.4f | beta=%.4f",
            D4$res[["N_DIAS"]], D4$res[["VAR_HIST"]], D4$res[["ES_HIST"]], D4$res[["BT_INCUMPL_HIST"]], D4$res[["BT_N_OBS"]],
            D4$res[["BT_N_OBS"]] * (1 - p4$alfa), D4$res[["KUPIEC_PVALOR"]], D4$res[["CHRIST_PVALOR_CC"]], D4$res[["BETA_MERCADO"]]))

# ===========================================================================
# 6. PIEZA D5: curva NSS, opciones sobre la cuota y riesgo de tasas de los bonos
# ===========================================================================
pieza_D5 <- function(PAN, p) {
  fval <- p$fval; K <- p$kput * p$S0; S0 <- p$S0; Tm <- p$Tm
  # --- 6.1 curva (tasas_mercado.csv tal como lo entrega el proveedor) ---
  tx <- leer_chico(ent("tasas_mercado.csv")); names(tx) <- tolower(trimws(names(tx)))
  FILAS_TASAS <- nrow(tx)
  ins  <- toupper(trimws(col_de(tx, "instrumento", 1))); pl <- a_num(col_de(tx, "plazo", 2))
  uni  <- tolower(trimws(col_de(tx, "unidad", 3)));     tas <- a_num(col_de(tx, "tasa", 4))
  conv <- tolower(trimws(col_de(tx, "convencion", 5))); est <- tolower(trimws(col_de(tx, "estado", 6)))
  ver  <- a_num(col_de(tx, "version", 7)); ver[is.na(ver)] <- -Inf
  o <- order(ins, -ver, seq_along(ins)); top <- rep(FALSE, length(ins)); top[o[!duplicated(ins[o])]] <- TRUE
  FILAS_VERSION_ANTIGUA <- sum(!top)                         # vale la version mas alta del instrumento
  okst <- est == "ok"
  FILAS_STALE <- sum(top & !okst)                            # las que no estan en estado ok no se usan
  usa <- top & okst & !is.na(pl) & !is.na(tas)
  TASAS_USADAS <- sum(top & okst)
  es_dia <- grepl("^d", uni); es_mes <- grepl("^m", uni); es_sem <- grepl("^s", uni)
  m_anos <- ifelse(es_dia, pl / 365, ifelse(es_mes, pl / 12, ifelse(es_sem, pl / 52, pl)))
  # escala: % (4,34) o fraccion (0,0434): la lectura mas cercana (en logaritmo) al nivel tipico de la curva
  a <- abs(tas); ini <- ifelse(a > 0.25, a / 100, a); ctr <- median(ini[usa & ini > 0])
  en_pct <- if (is.finite(ctr) && ctr > 0) a > 0 & abs(log(a / 100 / ctr)) < abs(log(a / ctr)) else a > 0.25
  en_pct[is.na(en_pct)] <- FALSE
  y <- ifelse(en_pct, tas / 100, tas)
  # convencion de cada fila (la columna manda; la nota del proveedor "todas continuas" es falsa)
  c_cont <- grepl("cont", conv); c_semi <- grepl("semes|semi", conv)
  c_efec <- !c_cont & !c_semi & grepl("efec|anual|annual|eff", conv)
  z_obs  <- ifelse(c_cont, y, ifelse(c_semi, 2 * log(1 + y / 2), ifelse(c_efec, log(1 + y), y)))
  mU <- m_anos[usa]; zU <- z_obs[usa]
  f1 <- function(m, tau) { x <- pmax(m, 1e-12) / tau; (1 - exp(-x)) / x }
  nss_X <- function(m, t1, t2) { a1 <- f1(m, t1); a2 <- f1(m, t2)
    cbind(1, a1, a1 - exp(-pmax(m, 1e-12) / t1), a2 - exp(-pmax(m, 1e-12) / t2)) }
  best <- list(sse = Inf)
  for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
    ft <- lm.fit(nss_X(mU, t1, t2), zU); b <- ft$coefficients
    if (anyNA(b)) next
    sse <- sum(ft$residuals^2)
    if (sse < best$sse) best <- list(sse = sse, b = unname(b), t1 = t1, t2 = t2)   # empate: el primero
  }
  zfun <- function(m) as.vector(nss_X(m, best$t1, best$t2) %*% best$b)
  r <- zfun(Tm)
  curva <- data.frame(instrumento = ins[usa], plazo_anos = mU, tasa_archivo = tas[usa], convencion = conv[usa],
                      z_continua = zU, z_nss = zfun(mU))
  # --- 6.2 subyacente: retornos de PRECIO de la cartera desde inicio hasta fecha_valoracion ---
  s <- PAN$dias >= p$inicio & PAN$dias <= fval
  rp <- PAN$rpx[s]; dt <- PAN$d[s]; n <- length(rp); v <- p$v
  if (n < v + 2) stop("D5: muy pocos dias para la ventana")
  Q_DIVIDENDOS <- log(1 + sum(tail(dt, 252)))
  SIGMA_HIST   <- sd(tail(rp, v)) * sqrt(252)
  s2 <- numeric(n); s2[v + 1] <- var(rp[1:v])
  for (t in (v + 2):n) s2[t] <- p$lam * s2[t - 1] + (1 - p$lam) * rp[t - 1]^2
  SIGMA_EWMA <- sqrt(252 * (p$lam * s2[n] + (1 - p$lam) * rp[n]^2))
  omega <- (1 - p$ga - p$gb) * s2[v + 1]
  g2 <- numeric(n); g2[v + 1] <- s2[v + 1]
  for (t in (v + 2):n) g2[t] <- omega + p$ga * rp[t - 1]^2 + p$gb * g2[t - 1]
  g_next <- omega + p$ga * rp[n]^2 + p$gb * g2[n]            # dia n+1 (el primero del horizonte)
  VL <- omega / (1 - p$ga - p$gb)
  SIGMA_GARCH_T <- sqrt(252 * mean(VL + (p$ga + p$gb)^(0:(p$H - 1)) * (g_next - VL)))
  # --- 6.3 opciones europeas (Merton), binomial CRR y Monte Carlo antitetico ---
  q <- Q_DIVIDENDOS; sg <- SIGMA_GARCH_T
  bs <- function(S, K, r, q, s, T) {
    d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
    list(put = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
         call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2), d1 = d1, d2 = d2)
  }
  B <- bs(S0, K, r, q, sg, Tm)
  dtb <- Tm / p$Nbin; u <- exp(sg * sqrt(dtb)); d <- 1 / u; pp <- (exp((r - q) * dtb) - d) / (u - d)
  V <- pmax(K - S0 * u^(0:p$Nbin) * d^(p$Nbin:0), 0); disc <- exp(-r * dtb)
  for (i in p$Nbin:1) V <- disc * (pp * V[2:(i + 1)] + (1 - pp) * V[1:i])
  set.seed(p$seed); Z <- rnorm(p$nmc %/% 2)
  dr <- (r - q - sg^2 / 2) * Tm; vol <- sg * sqrt(Tm)
  pay <- (pmax(K - S0 * exp(dr + vol * Z), 0) + pmax(K - S0 * exp(dr - vol * Z), 0)) / 2
  fc <- function(Kc) bs(S0, Kc, r, q, sg, Tm)$call - B$put   # collar de costo cero: call(Kc) = put
  hi <- S0 * 2; while (fc(hi) > 0 && hi < S0 * 1e3) hi <- hi * 2
  COLLAR_K_CALL <- if (fc(S0) > 0) uniroot(fc, c(S0, hi), tol = 1e-12)$root else NA_real_
  # --- 6.4 bonos vigentes ---
  bo  <- leer_chico(ent("bonos_fondo.csv"))
  nom <- a_num(col_de(bo, "nominal_usd_mm", 2)); cup <- a_num(col_de(bo, "cupon_anual_pct", 3))
  fr_txt <- tolower(trimws(col_de(bo, "frecuencia", 4))); frq <- a_num(fr_txt)
  frq[is.na(frq) & grepl("^anu", fr_txt)] <- 1; frq[is.na(frq) & grepl("^sem", fr_txt)] <- 2
  frq[is.na(frq) & grepl("^tri", fr_txt)] <- 4; frq[is.na(frq) & grepl("^men", fr_txt)] <- 12
  vto <- parse_fecha(col_de(bo, "vencimiento", 5), F_ISO)
  vig <- !is.na(vto) & vto > fval
  restar_meses <- function(dd, k) {                          # fecha menos k meses, sin pasarse de fin de mes
    lt <- as.POSIXlt(as.Date(dd, origin = "1970-01-01")); mm <- lt$year * 12 + lt$mon - k
    yy <- mm %/% 12 + 1900; mo <- mm %% 12 + 1
    prim <- as.Date(sprintf("%04d-%02d-01", yy, mo))
    sig  <- as.Date(sprintf("%04d-%02d-01", yy + (mo == 12), ifelse(mo == 12, 1, mo + 1)))
    as.numeric(prim) + pmin(lt$mday, as.numeric(sig - prim)) - 1
  }
  cf_t <- numeric(0); cf_v <- numeric(0)
  for (b in which(vig)) {
    paso <- round(12 / frq[b]); cpn <- nom[b] * cup[b] / 100 / frq[b]; k <- 0
    repeat {
      fcb <- restar_meses(vto[b], k * paso)
      if (fcb <= fval) break
      cf_t <- c(cf_t, (fcb - fval) / 365); cf_v <- c(cf_v, cpn + if (k == 0) nom[b] else 0); k <- k + 1
    }
  }
  zcf <- zfun(cf_t); valor <- function(sh) sum(cf_v * exp(-(zcf + sh) * cf_t))
  V0 <- valor(0); h <- 1e-4; Vu <- valor(h); Vd <- valor(-h)
  D <- (Vd - Vu) / (2 * V0 * h); C <- (Vu + Vd - 2 * V0) / (V0 * h^2)
  res <- c(NSS_B0 = best$b[1], NSS_B1 = best$b[2], NSS_B2 = best$b[3], NSS_B3 = best$b[4],
           NSS_TAU1 = best$t1, NSS_TAU2 = best$t2, NSS_RMSE_PB = sqrt(best$sse / length(zU)) * 1e4, R_T = r,
           N_DIAS_HIST = n, Q_DIVIDENDOS = Q_DIVIDENDOS, SIGMA_HIST = SIGMA_HIST, SIGMA_EWMA = SIGMA_EWMA,
           SIGMA_GARCH_T = SIGMA_GARCH_T, BS_PUT = B$put, BS_CALL = B$call,
           PARIDAD = B$call - B$put - (S0 * exp(-q * Tm) - K * exp(-r * Tm)), BIN_PUT = V[1],
           MC_PUT = exp(-r * Tm) * mean(pay), MC_SE = exp(-r * Tm) * sd(pay) / sqrt(p$nmc %/% 2),
           PUT_DELTA = -exp(-q * Tm) * pnorm(-B$d1), PUT_GAMMA = exp(-q * Tm) * dnorm(B$d1) / (S0 * sg * sqrt(Tm)),
           PUT_VEGA = S0 * exp(-q * Tm) * dnorm(B$d1) * sqrt(Tm) / 100, PROB_EJERCICIO = pnorm(-B$d2),
           BS_PUT_SIGMA_HIST = bs(S0, K, r, q, SIGMA_HIST, Tm)$put, BS_PUT_SIGMA_EWMA = bs(S0, K, r, q, SIGMA_EWMA, Tm)$put,
           PERDIDA_MAX_CUBIERTA = (S0 - K + B$put * exp(r * Tm)) / S0, COLLAR_K_CALL = COLLAR_K_CALL,
           N_BONOS_VIGENTES = sum(vig), VALOR_BONOS = V0, DURACION_MOD = D, CONVEXIDAD = C, DV01 = (Vd - Vu) / 2,
           CAMBIO_SHOCK_REAL = valor(p$shock) / V0 - 1, CAMBIO_SHOCK_DURACION = -D * p$shock,
           CAMBIO_SHOCK_DUR_CONV = -D * p$shock + 0.5 * C * p$shock^2)
  cal <- c(FILAS_TASAS = FILAS_TASAS, FILAS_VERSION_ANTIGUA = FILAS_VERSION_ANTIGUA, FILAS_STALE = FILAS_STALE,
           TASAS_USADAS = TASAS_USADAS, TASAS_EN_PORCENTAJE = sum(en_pct & usa), PLAZOS_EN_DIAS = sum(es_dia & usa),
           PLAZOS_EN_MESES = sum(es_mes & usa), TASAS_CONTINUAS = sum(c_cont & top & okst),
           TASAS_EFECTIVAS = sum(c_efec & top & okst), TASAS_NOMINAL_SEMESTRAL = sum(c_semi & top & okst),
           BONOS_VENCIDOS = nrow(bo) - sum(vig))
  list(res = res, cal = cal, curva = curva)
}
msg("Pieza D5: curva, opciones y bonos ...")
D5 <- pieza_D5(PAN, p5)
escribir(D5$res, "d5_resultados.csv"); escribir(D5$cal, "d5_calidad_tasas.csv", "indicador")
write.csv(D5$curva, sal("d5_curva.csv"), row.names = FALSE)
msg(sprintf("  r=%.6f q=%.6f sigma GARCH=%.6f | put BS=%.6f binomial=%.6f MC=%.6f (SE %.6f) | collar Kc=%.4f | bonos V=%.4f D=%.4f shock=%.6f",
            D5$res[["R_T"]], D5$res[["Q_DIVIDENDOS"]], D5$res[["SIGMA_GARCH_T"]], D5$res[["BS_PUT"]], D5$res[["BIN_PUT"]],
            D5$res[["MC_PUT"]], D5$res[["MC_SE"]], D5$res[["COLLAR_K_CALL"]], D5$res[["VALOR_BONOS"]],
            D5$res[["DURACION_MOD"]], D5$res[["CAMBIO_SHOCK_REAL"]]))

# ===========================================================================
# 7. PIEZA D6: habilidad o suerte (Newey-West), GARCH estimado y validacion fuera de muestra
# ===========================================================================
leer_tbill <- function(f) {
  tl <- lineas(f)
  FILAS <- length(tl) - 1L                                   # filas de datos (sin encabezado)
  tb <- read.table(text = tl, header = TRUE, sep = sep_txt(tl[1]), colClasses = "character", quote = "\"",
                   comment.char = "", strip.white = TRUE, fill = TRUE, check.names = FALSE, na.strings = character(0))
  x <- sub("[ T].*$", "", trimws(col_de(tb, "date", 1)))
  d <- rep(NA_real_, length(x))
  iso <- grepl("^\\d{4}[-/.]\\d{1,2}[-/.]\\d{1,2}$", x)
  if (any(iso)) d[iso] <- as.numeric(as.Date(gsub("[/.]", "-", x[iso]), "%Y-%m-%d"))
  com <- grepl("^\\d{8}$", x)
  if (any(com)) d[com] <- as.numeric(as.Date(x[com], "%Y%m%d"))
  sl <- grepl("^\\d{1,2}[-/.]\\d{1,2}[-/.]\\d{2,4}$", x)
  if (any(sl)) {                                             # MM/DD/AAAA (EE.UU.) salvo que los datos digan dia/mes
    pz <- do.call(rbind, strsplit(x[sl], "[-/.]"))
    a <- as.integer(pz[, 1]); b <- as.integer(pz[, 2]); yy <- as.integer(pz[, 3])
    yy <- ifelse(yy < 100, ifelse(yy < 70, 2000 + yy, 1900 + yy), yy)
    dia_mes <- any(a > 12, na.rm = TRUE) && !any(b > 12, na.rm = TRUE)
    mm <- if (dia_mes) b else a; dd <- if (dia_mes) a else b
    d[sl] <- as.numeric(as.Date(sprintf("%04d-%02d-%02d", yy, mm, dd), "%Y-%m-%d"))
  }
  otro <- is.na(d) & nzchar(x)
  if (any(otro)) d[otro] <- parse_fecha(x[otro], c("%d-%b-%Y", "%b %d, %Y", "%d %b %Y", "%Y-%m-%d"))
  val <- a_num(col_de(tb, "dtb3", 2))                        # "." = dia sin dato -> NA
  list(FILAS = FILAS, FALTANTES = sum(is.na(val)), d = d, v = val)
}
pieza_D6 <- function(PAN, p) {
  alfa <- p$alfa; v <- p$v; lam <- p$lam
  s <- PAN$dias >= p$inicio
  fechas <- PAN$dias[s]; r_t <- PAN$r[s]; rm_t <- PAN$rm[s]; NT <- length(r_t)
  es_dm <- fechas <= p$fin; n <- sum(es_dm)
  if (n < 10) stop("D6: muy pocos dias dentro de muestra")
  # tasa libre de riesgo: ultima cotizacion valida en o antes de cada dia; rf = DTB3/100/252
  TB <- leer_tbill(ent("tbill_3m.csv"))
  okb <- !is.na(TB$d) & !is.na(TB$v); bd <- TB$d[okb]; bv <- TB$v[okb]
  o <- order(bd, seq_along(bd)); bd <- bd[o]; bv <- bv[o]
  ul <- c(bd[-1L] != bd[-length(bd)], TRUE); bd <- bd[ul]; bv <- bv[ul]
  if (length(bd) == 0) stop("tbill_3m.csv sin cotizaciones validas")
  pb <- findInterval(fechas, bd); pb[pb < 1L] <- 1L
  dtb3 <- bv[pb]; rf <- dtb3 / 100 / 252
  e_all <- r_t - rf; em_all <- rm_t - rf
  # habilidad o suerte (dentro de muestra)
  e <- e_all[es_dm]; em <- em_all[es_dm]
  L <- floor(4 * (n / 100)^(2 / 9)); wj <- if (L > 0) 1 - (1:L) / (L + 1) else numeric(0)
  ebar <- mean(e); ec <- e - ebar
  gam <- function(j) sum(ec[(j + 1):n] * ec[1:(n - j)]) / n
  Vhat <- sum(ec^2) / n + if (L > 0) 2 * sum(wj * vapply(1:L, gam, 0)) else 0
  X <- cbind(1, em); XtXi <- solve(crossprod(X))
  bh <- as.vector(XtXi %*% crossprod(X, e)); u <- as.vector(e - X %*% bh)
  se_cl <- sqrt(diag(sum(u^2) / (n - 2) * XtXi))
  Xu <- X * u; Sh <- crossprod(Xu)
  if (L > 0) for (j in 1:L) {
    G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE])
    Sh <- Sh + wj[j] * (G + t(G))
  }
  se_nw <- sqrt(diag(XtXi %*% Sh %*% XtXi))
  se_cl <- unname(se_cl); se_nw <- unname(se_nw)              # sin nombres de columnas ("em")
  # GARCH(1,1) por grilla sobre r_t (media cero, varianza objetivo s0, sigma2_1 = s0)
  r_dm <- r_t[es_dm]; s0 <- var(r_dm)
  loglik_garch <- function(a, b, rr) {
    om <- (1 - a - b) * s0; s2 <- rep(s0, length(a)); ll <- numeric(length(a))
    for (t in seq_along(rr)) { if (t > 1) s2 <- om + a * rr[t - 1]^2 + b * s2; ll <- ll + log(s2) + rr[t]^2 / s2 }
    -0.5 * (length(rr) * log(2 * pi) + ll)
  }
  gr <- expand.grid(ib = 50:98, ia = 1:30)[, c("ia", "ib")]  # alfa creciente y, dentro, beta creciente
  gr <- gr[gr$ia + gr$ib < 99.5, ]                           # fuera alfa + beta >= 0,995
  llg <- loglik_garch(gr$ia / 100, gr$ib / 100, r_dm)
  kb <- which.max(llg); GA <- gr$ia[kb] / 100; GB <- gr$ib[kb] / 100
  s2rm <- numeric(n); s2rm[1] <- s0
  for (t in seq_len(n)[-1]) s2rm[t] <- lam * s2rm[t - 1] + (1 - lam) * r_dm[t - 1]^2
  # validacion fuera de muestra: pronosticos con informacion hasta t-1
  om <- (1 - GA - GB) * s0; h_g <- numeric(NT + 1); h_r <- numeric(NT + 1); h_g[1] <- s0; h_r[1] <- s0
  for (t in 2:(NT + 1)) {
    h_g[t] <- om + GA * r_t[t - 1]^2 + GB * h_g[t - 1]
    h_r[t] <- lam * h_r[t - 1] + (1 - lam) * r_t[t - 1]^2
  }
  fm <- which(!es_dm); N_OOS <- length(fm)
  h_h <- vapply(fm, function(t) var(r_t[max(1, t - v):(t - 1)]), 0)
  qlike <- function(h, rr) mean(log(h) + rr^2 / h)
  ro <- r_t[fm]
  QL <- c(qlike(h_h, ro), qlike(h_r[fm], ro), qlike(h_g[fm], ro))
  I <- as.integer(-ro > qnorm(alfa) * sqrt(h_g[fm]))
  kup <- function(I) { Tn <- length(I); x <- sum(I); pp <- 1 - alfa; ph <- x / Tn
    lr <- -2 * (xlogy(Tn - x, 1 - pp) + xlogy(x, pp)) + 2 * (xlogy(Tn - x, 1 - ph) + xlogy(x, ph))
    pchisq(lr, 1, lower.tail = FALSE) }
  res <- c(N_IS = n, MEDIA_EXCESO = ebar, T_CLASICO = ebar / (sd(e) / sqrt(n)), NW_LAGS = L,
           T_NW = ebar / sqrt(Vhat / n), ALFA_ANUAL = 252 * bh[1], BETA = bh[2],
           T_ALFA_CLASICO = bh[1] / se_cl[1], T_ALFA_NW = bh[1] / se_nw[1], T_BETA_NW = bh[2] / se_nw[2],
           GARCH_ALFA = GA, GARCH_BETA = GB, GARCH_PERSISTENCIA = GA + GB, GARCH_VIDA_MEDIA = log(0.5) / log(GA + GB),
           GARCH_LOGVER = llg[kb], LOGVER_D4 = loglik_garch(p$ga4, p$gb4, r_dm),
           LOGVER_RM = -0.5 * sum(log(2 * pi) + log(s2rm) + r_dm^2 / s2rm), N_OOS = N_OOS,
           QLIKE_HIST = QL[1], QLIKE_EWMA = QL[2], QLIKE_GARCH = QL[3], MEJOR_MODELO = which.min(QL),
           INCUMPL_GARCH_OOS = sum(I), KUPIEC_PVALOR_GARCH_OOS = if (N_OOS > 0) kup(I) else NA_real_,
           VOL_GARCH_SIGUIENTE = sqrt(252 * h_g[NT + 1]))
  cal <- c(FILAS_TBILL = TB$FILAS, TBILL_FALTANTES = TB$FALTANTES,
           DIAS_FONDO_SIN_TBILL = sum(!(fechas %in% bd)), RF_PROMEDIO_PCT = mean(dtb3[es_dm]))
  oos <- data.frame(fecha = fecha_txt(fechas[fm]), r = ro, h_hist = h_h, h_rm = h_r[fm], h_garch = h_g[fm], incumpl_garch = I)
  list(res = res, cal = cal, oos = oos)
}
msg("Pieza D6: Newey-West, GARCH y validacion fuera de muestra ...")
D6 <- pieza_D6(PAN, p6)
escribir(D6$res, "d6_resultados.csv"); escribir(D6$cal, "d6_calidad.csv", "indicador")
write.csv(D6$oos, sal("d6_fuera_de_muestra.csv"), row.names = FALSE)
msg(sprintf("  t=%.4f t_NW=%.4f | alfa anual=%.5f t_alfa NW=%.4f | GARCH (%.2f, %.2f) | QLIKE hist=%.6f RM=%.6f GARCH=%.6f -> mejor=%d",
            D6$res[["T_CLASICO"]], D6$res[["T_NW"]], D6$res[["ALFA_ANUAL"]], D6$res[["T_ALFA_NW"]], D6$res[["GARCH_ALFA"]],
            D6$res[["GARCH_BETA"]], D6$res[["QLIKE_HIST"]], D6$res[["QLIKE_EWMA"]], D6$res[["QLIKE_GARCH"]], D6$res[["MEJOR_MODELO"]]))

# ===========================================================================
# 8. resultados_E3.csv: las 30 metricas del examen, en el orden de metricas_E3.csv
# ===========================================================================
m4 <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
        "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO")
m5 <- c("R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL", "VALOR_BONOS",
        "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL")
m6 <- c("T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA", "QLIKE_HIST",
        "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
E3 <- c(D4$res[m4], D5$res[m5], D6$res[m6])
escribir(E3, "resultados_E3.csv")

# figuras (opcionales: si el equipo no puede dibujar, la herramienta sigue)
tryCatch({
  bt <- D4$bt
  png(sal("fig_backtest_var.png"), width = 1000, height = 520, res = 110)
  plot(as.Date(bt$fecha), bt$perdida, type = "h", col = "grey60", xlab = "", ylab = "Pérdida diaria",
       main = sprintf("Backtest del VaR %.1f%% (ventana %d días)", 100 * p4$alfa, p4$v))
  lines(as.Date(bt$fecha), bt$var_hist, col = "firebrick", lwd = 1.5)
  lines(as.Date(bt$fecha), bt$var_garch, col = "steelblue", lwd = 1.2)
  points(as.Date(bt$fecha)[bt$incumpl_hist == 1], bt$perdida[bt$incumpl_hist == 1], pch = 20, col = "firebrick", cex = 0.6)
  legend("topleft", c("Pérdida", "VaR histórico", "VaR GARCH (parámetros D4)"), col = c("grey60", "firebrick", "steelblue"),
         lwd = c(1, 1.5, 1.2), bty = "n", cex = 0.85)
  invisible(dev.off())
  oo <- D6$oos
  png(sal("fig_volatilidad_oos.png"), width = 1000, height = 520, res = 110)
  plot(as.Date(oo$fecha), sqrt(252) * abs(oo$r), type = "h", col = "grey75", xlab = "", ylab = "Volatilidad anualizada",
       main = "Fuera de muestra: |r| anualizado y pronósticos de volatilidad")
  lines(as.Date(oo$fecha), sqrt(252 * oo$h_hist), col = "darkgreen", lwd = 1.4)
  lines(as.Date(oo$fecha), sqrt(252 * oo$h_rm), col = "darkorange", lwd = 1.2)
  lines(as.Date(oo$fecha), sqrt(252 * oo$h_garch), col = "steelblue", lwd = 1.4)
  legend("topright", c("Histórica", "RiskMetrics", "GARCH estimado"), col = c("darkgreen", "darkorange", "steelblue"),
         lwd = 1.4, bty = "n", cex = 0.85)
  invisible(dev.off())
}, error = function(e) { try(dev.off(), silent = TRUE); msg("AVISO: no se pudieron dibujar las figuras: ", conditionMessage(e)) })

msg("Listo. Escribi ", sal("resultados_E3.csv"), " y las salidas de cada pieza en ", SALIDA)
print(data.frame(metrica = names(E3), valor = signif(unname(E3), 8)), row.names = FALSE)
