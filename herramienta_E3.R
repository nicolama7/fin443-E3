# =============================================================================
# FIN443 - E3 Parte B: herramienta de riesgo (D4 + D5 + D6 en un solo comando)
# Autor: Nicolás Lama · RUT 21220041-7
# Uso:   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Lee:   las bases del D4, D5 y D6 + carteras_E3.csv (toma la cartera del RUT indicado)
# Escribe: <carpeta_salida>/resultados_E3.csv (30 métricas, columnas metrica,valor)
# Solo R base. No modifica la carpeta de datos.
# =============================================================================
args <- commandArgs(TRUE)
if (length(args) < 3) stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
DIR <- args[1]; RUT <- trimws(args[2]); OUT <- args[3]
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
f <- function(a) file.path(DIR, a)

# ---- Funciones auxiliares (las mismas de mis desafíos) ----------------------
a_fecha <- function(x) {                     # aaaa-mm-dd, dd/mm/aaaa, dd-mm-aaaa, aaaa/mm/dd -> días desde 1970
  x <- trimws(x); u <- unique(x); fe <- rep(NA_integer_, length(u))
  pat <- list(c("^\\d{4}-\\d{1,2}-\\d{1,2}$", "%Y-%m-%d"), c("^\\d{1,2}/\\d{1,2}/\\d{4}$", "%d/%m/%Y"),
              c("^\\d{1,2}-\\d{1,2}-\\d{4}$", "%d-%m-%Y"), c("^\\d{4}/\\d{1,2}/\\d{1,2}$", "%Y/%m/%d"))
  for (p in pat) { k <- grepl(p[1], u); fe[k] <- as.integer(as.Date(u[k], format = p[2])) }
  fe[match(x, u)]
}
es_chileno <- function(archivo) {            # más ";" que "," en la primera línea: formato chileno
  l1 <- readLines(archivo, n = 1, warn = FALSE)
  lengths(regmatches(l1, gregexpr(";", l1))) > lengths(regmatches(l1, gregexpr(",", l1)))
}
a_num <- function(x, chileno) {
  x <- trimws(x)
  if (chileno) { x <- gsub(".", "", x, fixed = TRUE); x <- gsub(",", ".", x, fixed = TRUE) }
  suppressWarnings(as.numeric(x))
}
leer_chico <- function(archivo) {
  ch <- es_chileno(archivo)
  d <- read.table(archivo, sep = if (ch) ";" else ",", header = TRUE, colClasses = "character",
                  quote = "\"", strip.white = TRUE, comment.char = "", na.strings = c("", "NA"))
  names(d) <- tolower(trimws(sub("^﻿", "", names(d))))
  attr(d, "chileno") <- ch
  d
}
leer_precios <- function(archivo) {          # columnas por nombre: fecha/date, ticker, cierre/close, version
  ch <- es_chileno(archivo); sep <- if (ch) ";" else ","
  h <- tolower(trimws(strsplit(sub("^﻿", "", readLines(archivo, n = 1, warn = FALSE)), sep, fixed = TRUE)[[1]]))
  h <- gsub("\"", "", h); cc <- rep("NULL", length(h))
  i_f <- which(h %in% c("fecha", "date")); i_t <- which(h == "ticker")
  i_p <- which(h %in% c("cierre", "close")); i_v <- which(h == "version")
  cc[i_f] <- "character"; cc[i_t] <- "character"; cc[i_p] <- "numeric"; cc[i_v] <- "integer"
  d <- read.table(archivo, sep = sep, dec = if (ch) "," else ".", header = TRUE, colClasses = cc,
                  quote = "\"", comment.char = "", strip.white = TRUE)
  names(d) <- c("fecha", "ticker", "precio", "version")[order(c(i_f, i_t, i_p, i_v))]
  data.frame(d = a_fecha(d$fecha), ticker = d$ticker, p = d$precio, version = d$version, stringsAsFactors = FALSE)
}
num1 <- function(d, campo) a_num(d[[tolower(campo)]][1], attr(d, "chileno"))

# ---- 0. Cartera del RUT ------------------------------------------------------
ca <- leer_chico(f("carteras_E3.csv"))
norm_rut <- function(x) toupper(gsub("[^0-9kK]", "", x))
cart <- ca[norm_rut(ca$rut) == norm_rut(RUT), ]
if (nrow(cart) == 0) stop("El RUT ", RUT, " no está en carteras_E3.csv")
cart <- data.frame(id = trimws(cart$id), peso = a_num(cart$peso, attr(ca, "chileno")), stringsAsFactors = FALSE)
cat(sprintf("Cartera de %s: %d emisores, suma de pesos %.4f\n", RUT, nrow(cart), sum(cart$peso)))

# =============================================================================
# 1. DATOS CRUDOS -> RETORNOS (reglas del D4)
# =============================================================================
maestro <- leer_chico(f("maestro_emisores.csv"))
maestro$de <- a_fecha(maestro$desde); maestro$ha <- a_fecha(maestro$hasta)
maestro$ha[is.na(maestro$ha)] <- .Machine$integer.max
tcd <- leer_chico(f("tipo_cambio.csv"))
tc <- data.frame(d = a_fecha(tcd[[1]]), x = a_num(tcd[[2]], attr(tcd, "chileno")))
tc <- tc[!is.na(tc$d) & !is.na(tc$x), ]; tc <- tc[order(tc$d), ]; tc <- tc[!duplicated(tc$d, fromLast = TRUE), ]
ev <- leer_chico(f("eventos_corporativos.csv"))
ev$d <- a_fecha(ev$fecha); ev$valor <- a_num(ev$valor, attr(ev, "chileno")); ev$tipo <- toupper(trimws(ev$tipo))
sal <- leer_chico(f("salidas_de_bolsa.csv"))
sal$d <- a_fecha(sal$ultimo_dia); sal$rf <- a_num(sal$retorno_final, attr(sal, "chileno"))
pr <- rbind(leer_precios(f("precios_SCL.csv")), leer_precios(f("precios_NYC.csv"))); invisible(gc())

dias <- sort(unique(pr$d[!is.na(pr$d)]))                          # días hábiles del fondo (ambas bolsas)
tks <- unique(c(maestro$ticker, pr$ticker, ev$ticker))
pr$tk <- match(pr$ticker, tks); pr$ticker <- NULL
maestro$tk <- match(maestro$ticker, tks); ev$tk <- match(ev$ticker, tks)
# (1) filas corregidas: por fecha-ticker vale la versión más alta
key <- pr$tk * 1e5 + pr$d; o <- order(key, -pr$version); pr <- pr[o, ]; pr <- pr[!duplicated(key[o]), ]
# (2) ticker -> id según la vigencia del maestro
ids <- unique(maestro$id); maestro$idn <- match(maestro$id, ids)
mo <- maestro[order(maestro$tk, maestro$de), ]; mkey <- mo$tk * 1e5 + mo$de
asignar_id <- function(tk, d) {
  j <- findInterval(tk * 1e5 + d, mkey); j[j == 0] <- NA
  ok <- !is.na(j) & mo$tk[pmax(j, 1)] == tk & d <= mo$ha[pmax(j, 1)]
  out <- mo$idn[pmax(j, 1)]; out[!ok] <- NA; out
}
pr$id <- asignar_id(pr$tk, pr$d); pr <- pr[!is.na(pr$id) & !is.na(pr$d) & !is.na(pr$p), ]
mon <- toupper(mo$moneda[match(seq_along(ids), mo$idn)])
# (3) salidas de bolsa: las filas posteriores a ultimo_dia no cuentan
ult <- rep(NA_integer_, length(ids)); rfin <- rep(NA_real_, length(ids))
js <- match(sal$id, ids); okj <- !is.na(js); ult[js[okj]] <- sal$d[okj]; rfin[js[okj]] <- sal$rf[okj]
pr <- pr[!(!is.na(ult[pr$id]) & pr$d > ult[pr$id]), ]
# (4) tipo de cambio: último disponible en o antes de la fecha
tc_en <- function(d) { j <- findInterval(d, tc$d); x <- rep(NA_real_, length(d)); x[j > 0] <- tc$x[j[j > 0]]; x }
pr$x <- 1; clp <- mon[pr$id] == "CLP"; pr$x[clp] <- tc_en(pr$d[clp])
# (5) eventos (split: factor; dividendo: monto) asignados al id vigente
ev$id <- asignar_id(ev$tk, ev$d); ev <- ev[!is.na(ev$id) & !is.na(ev$d), ]
ekey <- ev$id * 1e5 + ev$d; es_split <- ev$tipo == "SPLIT"; es_div <- ev$tipo %in% c("DIVIDENDO", "DIVIDEND")
uk <- unique(ekey); fk <- factor(match(ekey, uk), levels = seq_along(uk))
k_ev <- as.vector(tapply(ifelse(es_split, ev$valor, 1), fk, prod))
d_ev <- as.vector(tapply(ifelse(es_div, ev$valor, 0), fk, sum))
# (6) retorno total en USD entre filas consecutivas del mismo emisor, separado en precio y dividendo
pr <- pr[order(pr$id, pr$d), ]; je <- match(pr$id * 1e5 + pr$d, uk)
kt <- ifelse(is.na(je), 1, k_ev[je]); dt <- ifelse(is.na(je), 0, d_ev[je])
n_pr <- nrow(pr); mismo <- c(FALSE, pr$id[-1] == pr$id[-n_pr]); ant <- c(NA, pr$p[-n_pr] / pr$x[-n_pr])
r_px <- ((pr$p * kt) / pr$x) / ant - 1; r_dv <- (dt / pr$x) / ant
r_px[!mismo] <- NA; r_dv[!mismo] <- NA
rt <- data.frame(id = pr$id, d = pr$d, r = r_px + r_dv, px = r_px, dv = r_dv); rt <- rt[!is.na(rt$r), ]
rm(pr, je, kt, dt, mismo, ant, r_px, r_dv); invisible(gc())
# (7) retorno final de las salidas: primer día del fondo después de ultimo_dia
sal_id <- which(!is.na(ult)); jd <- findInterval(ult[sal_id], dias) + 1; okd <- jd <= length(dias)
todo <- rbind(rt, data.frame(id = sal_id[okd], d = dias[jd[okd]], r = rfin[sal_id[okd]], px = rfin[sal_id[okd]], dv = 0))
todo$t <- match(todo$d, dias)
# Índice de mercado: promedio simple de todos los emisores con retorno ese día (incluye salidas)
s_m <- rowsum(todo$r, todo$t); c_m <- rowsum(rep(1, nrow(todo)), todo$t)
rm_all <- rep(0, length(dias)); rm_all[as.integer(rownames(s_m))] <- s_m[, 1] / c_m[, 1]
# Cartera con pesos fijos (días sin retorno del emisor = 0): total, precio y dividendo
cart_idn <- match(cart$id, ids)
rp_all <- px_all <- dv_all <- rep(0, length(dias))
for (i in seq_along(cart_idn)) {
  if (is.na(cart_idn[i])) next
  s <- todo[todo$id == cart_idn[i], ]
  a <- rep(0, length(dias)); a[s$t] <- s$r;  rp_all <- rp_all + cart$peso[i] * a
  b <- rep(0, length(dias)); b[s$t] <- s$px; px_all <- px_all + cart$peso[i] * b
  g <- rep(0, length(dias)); g[s$t] <- s$dv; dv_all <- dv_all + cart$peso[i] * g
}
write.csv(data.frame(fecha = format(as.Date(dias, origin = "1970-01-01")), r_cartera = rp_all, r_mercado = rm_all),
          file.path(OUT, "retornos_cartera.csv"), row.names = FALSE)

xlx <- function(k, p) ifelse(k == 0, 0, k * log(p))               # convención 0 · ln 0 = 0
kupiec_lr <- function(I, p) { Tt <- length(I); x <- sum(I)
  -2 * ((xlx(Tt - x, 1 - p) + xlx(x, p)) - (xlx(Tt - x, 1 - x / Tt) + xlx(x, x / Tt))) }

# =============================================================================
# 2. D4: RIESGO Y BACKTEST
# =============================================================================
d4 <- local({
  pa <- leer_chico(f("parametros_riesgo.csv"))
  alfa <- num1(pa, "alfa"); v <- as.integer(num1(pa, "ventana")); z <- qnorm(alfa)
  en <- dias >= a_fecha(pa$inicio[1]); r <- rp_all[en]; rmk <- rm_all[en]; L <- -r; n <- length(L)
  q <- function(x) unname(quantile(x, alfa, type = 7))
  VH <- q(L)
  bt <- (v + 1):n
  vh <- vapply(bt, function(t) q(L[(t - v):(t - 1)]), 0)          # VaR del día t con las v pérdidas anteriores
  I <- as.integer(L[bt] > vh)
  a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- n01 / (n00 + n01); p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0; p1 <- (n01 + n11) / (n00 + n01 + n10 + n11)
  lr_ind <- -2 * (xlx(n00 + n10, 1 - p1) + xlx(n01 + n11, p1) - (xlx(n00, 1 - p01) + xlx(n01, p01) + xlx(n10, 1 - p11) + xlx(n11, p11)))
  lr_uc <- kupiec_lr(I, 1 - alfa)
  c(N_DIAS = n, RET_ACUM = prod(1 + r) - 1, VAR_HIST = VH, ES_HIST = mean(L[L >= VH]),
    VAR_NORMAL = -mean(r) + sd(r) * z, ES_NORMAL = -mean(r) + sd(r) * dnorm(z) / (1 - alfa),
    BT_INCUMPL_HIST = sum(I), KUPIEC_PVALOR = pchisq(lr_uc, 1, lower.tail = FALSE),
    CHRIST_PVALOR_CC = pchisq(lr_uc + lr_ind, 2, lower.tail = FALSE), BETA_MERCADO = cov(r, rmk) / var(rmk))
})

# =============================================================================
# 3. D5: CURVA, OPCIONES Y BONOS (solo información hasta la fecha de valoración)
# =============================================================================
d5 <- local({
  pm <- leer_chico(f("parametros_D5.csv"))
  VAL <- a_fecha(pm$fecha_valoracion[1]); INI <- a_fecha(pm$inicio[1])
  v <- as.integer(num1(pm, "ventana")); g_a <- num1(pm, "garch_alfa"); g_b <- num1(pm, "garch_beta")
  S0 <- num1(pm, "S0"); K <- num1(pm, "k_put") * S0; Tm <- num1(pm, "T"); H <- as.integer(num1(pm, "horizonte_dias"))
  SHOCK <- num1(pm, "shock_pb") / 1e4
  # --- Curva: saltar la nota del proveedor; versión más alta; solo 'ok'; escala; plazo en años; convención -> continua
  lin <- readLines(f("tasas_mercado.csv"), warn = FALSE, encoding = "UTF-8")
  lin <- sub("^\xef\xbb\xbf", "", lin, useBytes = TRUE); lin <- lin[nzchar(trimws(lin)) & !grepl("^\\s*#", lin)]
  ch <- lengths(regmatches(lin[1], gregexpr(";", lin[1]))) > lengths(regmatches(lin[1], gregexpr(",", lin[1])))
  ta <- read.table(text = lin, sep = if (ch) ";" else ",", header = TRUE, colClasses = "character", quote = "\"", strip.white = TRUE, comment.char = "")
  names(ta) <- tolower(trimws(names(ta)))
  ta$inst <- toupper(trimws(ta$instrumento)); ta$plz <- a_num(ta$plazo, ch); ta$tas <- a_num(ta$tasa, ch)
  ta$ver <- as.integer(a_num(ta$version, ch)); ta$est <- tolower(trimws(ta$estado)); ta$uni <- tolower(trimws(ta$unidad)); ta$conv <- tolower(trimws(ta$convencion))
  ta <- ta[order(ta$inst, -ta$ver), ]; ta <- ta[!duplicated(ta$inst), ]
  ta <- ta[ta$est == "ok" & !is.na(ta$plz) & !is.na(ta$tas), ]
  ta$m <- ifelse(grepl("^d", ta$uni), ta$plz / 365, ifelse(grepl("^m", ta$uni), ta$plz / 12, ta$plz))
  ta$y <- ifelse(abs(ta$tas) > 0.3, ta$tas / 100, ta$tas)           # ninguna tasa del Tesoro supera 30 %
  ta$z <- ifelse(grepl("contin", ta$conv), ta$y,
          ifelse(grepl("efectiv", ta$conv), log(1 + ta$y),
          ifelse(grepl("semest", ta$conv), 2 * log(1 + ta$y / 2), ta$y)))
  f1 <- function(m, tau) { x <- m / tau; ifelse(x == 0, 1, (1 - exp(-x)) / x) }
  base_nss <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
  mejor <- list(sse = Inf)
  for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
    X <- base_nss(ta$m, t1, t2); b <- qr.coef(qr(X), ta$z); b[is.na(b)] <- 0
    sse <- sum((ta$z - X %*% b)^2); if (sse < mejor$sse - 1e-18) mejor <- list(sse = sse, b = b, t1 = t1, t2 = t2)
  }
  zc <- function(m) as.vector(base_nss(m, mejor$t1, mejor$t2) %*% mejor$b)
  r <- zc(Tm)
  # --- Subyacente: retornos de precio (cuota sin dividendos) desde inicio hasta la fecha de valoración
  en <- dias >= INI & dias <= VAL; rp <- px_all[en]; dv <- dv_all[en]; n <- length(rp)
  q <- log(1 + sum(dv[max(1, n - 251):n]))
  s_hist <- sd(rp[(n - v + 1):n]) * sqrt(252)
  s0 <- var(rp[1:v]); om <- (1 - g_a - g_b) * s0; g2 <- rep(NA_real_, n); g2[v + 1] <- s0
  for (t in (v + 2):n) g2[t] <- om + g_a * rp[t - 1]^2 + g_b * g2[t - 1]
  g2n <- om + g_a * rp[n]^2 + g_b * g2[n]                           # varianza del día siguiente
  s_g <- sqrt(252 * mean(s0 + (g_a + g_b)^(0:(H - 1)) * (g2n - s0)))  # GARCH del horizonte (promedio de H días)
  bs <- function(k, s, tipo) { d1 <- (log(S0 / k) + (r - q + s^2 / 2) * Tm) / (s * sqrt(Tm)); d2 <- d1 - s * sqrt(Tm)
    if (tipo == "call") S0 * exp(-q * Tm) * pnorm(d1) - k * exp(-r * Tm) * pnorm(d2) else k * exp(-r * Tm) * pnorm(-d2) - S0 * exp(-q * Tm) * pnorm(-d1) }
  put <- bs(K, s_g, "put")
  d1 <- (log(S0 / K) + (r - q + s_g^2 / 2) * Tm) / (s_g * sqrt(Tm))
  kc <- uniroot(function(k) bs(k, s_g, "call") - put, c(S0, 50 * S0), tol = 1e-12)$root
  # --- Bonos vigentes a la fecha de valoración, descontados con la curva (continua)
  bo <- leer_chico(f("bonos_fondo.csv"))
  bo$venc <- a_fecha(bo$vencimiento); bo$nom <- a_num(bo$nominal_usd_mm, attr(bo, "chileno"))
  bo$cup <- a_num(bo$cupon_anual_pct, attr(bo, "chileno")); bo$frec <- as.integer(a_num(bo$frecuencia, attr(bo, "chileno")))
  bo <- bo[!is.na(bo$venc) & bo$venc > VAL, ]
  flujos <- do.call(rbind, lapply(seq_len(nrow(bo)), function(i) {
    venc <- as.Date(bo$venc[i], origin = "1970-01-01")
    fe <- seq(venc, by = paste0("-", 12 / bo$frec[i], " months"), length.out = 400); fe <- as.integer(fe[as.integer(fe) > VAL])
    data.frame(t = (fe - VAL) / 365, cf = bo$nom[i] * bo$cup[i] / 100 / bo$frec[i] + ifelse(fe == bo$venc[i], bo$nom[i], 0))
  }))
  valor <- function(h) sum(flujos$cf * exp(-(zc(flujos$t) + h) * flujos$t))
  V0 <- valor(0); hh <- 1e-4; Vm <- valor(-hh); Vp <- valor(hh)
  c(R_T = r, Q_DIVIDENDOS = q, SIGMA_HIST = s_hist, BS_PUT = put, PUT_DELTA = -exp(-q * Tm) * pnorm(-d1),
    COLLAR_K_CALL = kc, VALOR_BONOS = V0, DURACION_MOD = (Vm - Vp) / (2 * V0 * hh),
    CONVEXIDAD = (Vp + Vm - 2 * V0) / (V0 * hh^2), CAMBIO_SHOCK_REAL = valor(SHOCK) / V0 - 1)
})

# =============================================================================
# 4. D6: HABILIDAD O SUERTE (Newey–West) Y GARCH ESTIMADO, FUERA DE MUESTRA
# =============================================================================
d6 <- local({
  p6 <- leer_chico(f("parametros_D6.csv"))
  alfa <- num1(p6, "alfa"); v <- as.integer(num1(p6, "ventana")); lambda <- num1(p6, "lambda")
  en <- dias >= a_fecha(p6$inicio[1]); fe <- dias[en]; r <- rp_all[en]; rmk <- rm_all[en]
  dm <- fe <= a_fecha(p6$fin_estimacion[1]); fm <- !dm
  # --- T-bill: fechas mm/dd/aaaa (FRED) o dd/mm según los datos; "." = sin dato; % anual
  lin <- readLines(f("tbill_3m.csv"), warn = FALSE); lin <- sub("^\xef\xbb\xbf", "", lin, useBytes = TRUE)
  lin <- lin[nzchar(trimws(lin)) & !grepl("^\\s*#", lin)]
  sp <- if (lengths(regmatches(lin[1], gregexpr(";", lin[1]))) > lengths(regmatches(lin[1], gregexpr(",", lin[1])))) ";" else ","
  tb <- read.table(text = lin, sep = sp, header = TRUE, colClasses = "character", quote = "\"", strip.white = TRUE, comment.char = "")
  ftb <- trimws(tb[[1]]); vtb <- trimws(tb[[2]])
  dtb <- rep(NA_integer_, length(ftb))
  iso <- grepl("^\\d{4}[-/]\\d{1,2}[-/]\\d{1,2}$", ftb); dtb[iso] <- as.integer(as.Date(gsub("/", "-", ftb[iso])))
  usa <- grepl("^\\d{1,2}[-/.]\\d{1,2}[-/.]\\d{4}$", ftb)
  if (any(usa)) { pp <- do.call(rbind, strsplit(ftb[usa], "[-/.]")); a1 <- as.integer(pp[, 1]); a2 <- as.integer(pp[, 2])
    dp <- any(a1 > 12); mes <- if (dp) a2 else a1; dia <- if (dp) a1 else a2
    dtb[usa] <- as.integer(as.Date(sprintf("%04d-%02d-%02d", as.integer(pp[, 3]), mes, dia), optional = TRUE)) }
  ytb <- suppressWarnings(as.numeric(gsub(",", ".", vtb))); ok <- !is.na(dtb) & !is.na(ytb)
  qt <- data.frame(d = dtb[ok], y = ytb[ok]); qt <- qt[order(qt$d), ]; qt <- qt[!duplicated(qt$d, fromLast = TRUE), ]
  j <- findInterval(fe, qt$d); y <- ifelse(j > 0, qt$y[pmax(j, 1)], qt$y[1])   # última cotización válida en o antes del día
  rf <- y / 100 / 252; e <- r - rf; em <- rmk - rf
  # --- Exceso medio y alfa/beta con t clásico y Newey–West (Bartlett, L = floor(4 (n/100)^(2/9)))
  eD <- e[dm]; emD <- em[dm]; n <- length(eD); me <- mean(eD); L <- floor(4 * (n / 100)^(2 / 9))
  w <- 1 - (1:L) / (L + 1); dd <- eD - me
  gam <- function(k) sum(dd[(k + 1):n] * dd[1:(n - k)]) / n
  t_nw <- me / sqrt((gam(0) + 2 * sum(w * sapply(1:L, gam))) / n)
  X <- cbind(1, emD); XtXi <- solve(crossprod(X)); bh <- as.vector(XtXi %*% crossprod(X, eD)); u <- as.vector(eD - X %*% bh)
  Xu <- X * u; S <- crossprod(Xu)
  for (k in 1:L) { G <- crossprod(Xu[(k + 1):n, , drop = FALSE], Xu[1:(n - k), , drop = FALSE]); S <- S + w[k] * (G + t(G)) }
  se_nw <- sqrt(diag(XtXi %*% S %*% XtXi))
  # --- GARCH(1,1) con varianza objetivo, grilla, dentro de muestra, media cero
  rD <- r[dm]; s0 <- var(rD); r2 <- r^2; r2D <- r2[dm]
  var_garch <- function(a, b, x2) as.vector(stats::filter(c(s0, (1 - a - b) * s0 + a * x2[-length(x2)]), b, method = "recursive"))
  var_rm <- function(x2) as.vector(stats::filter(c(s0, (1 - lambda) * x2[-length(x2)]), lambda, method = "recursive"))
  logver <- function(h, x2) -0.5 * sum(log(2 * pi) + log(h) + x2 / h)
  mj <- list(ll = -Inf)
  for (a in seq(0.01, 0.30, by = 0.01)) for (b in seq(0.50, 0.98, by = 0.01)) {
    if (round(a + b, 10) >= 0.995) next
    ll <- logver(var_garch(a, b, r2D), r2D); if (ll > mj$ll) mj <- list(ll = ll, a = a, b = b)
  }
  # --- Fuera de muestra: QLIKE de histórica (ventana v), EWMA y GARCH estimado (parámetros fijos)
  ifm <- which(fm); rF <- r[ifm]
  h_h <- sapply(ifm, function(t) var(r[(t - v):(t - 1)])); h_r <- var_rm(r2)[ifm]; h_g <- var_garch(mj$a, mj$b, r2)[ifm]
  ql <- function(h) mean(log(h) + rF^2 / h)
  Q <- c(ql(h_h), ql(h_r), ql(h_g))
  c(T_CLASICO = me / (sd(eD) / sqrt(n)), T_NW = t_nw, ALFA_ANUAL = 252 * bh[1], T_ALFA_NW = bh[1] / se_nw[1],
    GARCH_ALFA = mj$a, GARCH_BETA = mj$b, QLIKE_HIST = Q[1], QLIKE_EWMA = Q[2], QLIKE_GARCH = Q[3], MEJOR_MODELO = which.min(Q))
})

# =============================================================================
# 5. CIFRAS DEL MEMO (no son parte del contrato; si algo falla, no afecta resultados_E3.csv)
# =============================================================================
memo <- tryCatch({
  # 6.1 Backtest D4 de los cinco modelos de VaR (mismas reglas del D4)
  pa <- leer_chico(f("parametros_riesgo.csv"))
  alfa <- num1(pa, "alfa"); v <- as.integer(num1(pa, "ventana")); z <- qnorm(alfa)
  lam <- num1(pa, "lambda"); ga <- num1(pa, "garch_alfa"); gb <- num1(pa, "garch_beta")
  en <- dias >= a_fecha(pa$inicio[1]); r <- rp_all[en]; L <- -r; n <- length(L)
  q <- function(x) unname(quantile(x, alfa, type = 7)); tt <- (v + 1):n
  vh <- vapply(tt, function(t) q(L[(t - v):(t - 1)]), 0)
  vn <- vapply(tt, function(t) { x <- L[(t - v):(t - 1)]; mean(x) + sd(x) * z }, 0)
  s0 <- var(r[1:v]); s2 <- g2 <- numeric(n); s2[v + 1] <- g2[v + 1] <- s0; om <- (1 - ga - gb) * s0
  for (t in (v + 2):n) { s2[t] <- lam * s2[t - 1] + (1 - lam) * r[t - 1]^2; g2[t] <- om + ga * r[t - 1]^2 + gb * g2[t - 1] }
  vr <- z * sqrt(s2[tt]); vg <- z * sqrt(g2[tt])
  e <- rep(NA_real_, n); e[(v + 1):n] <- L[(v + 1):n] / sqrt(s2[(v + 1):n]); t2 <- (2 * v + 1):n
  vf <- vapply(t2, function(t) sqrt(s2[t]) * q(e[(t - v):(t - 1)]), 0)
  cc_p <- function(I) { a <- I[-length(I)]; b <- I[-1]
    n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
    p01 <- n01 / (n00 + n01); p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0; p1 <- (n01 + n11) / (n00 + n01 + n10 + n11)
    li <- -2 * (xlx(n00 + n10, 1 - p1) + xlx(n01 + n11, p1) - (xlx(n00, 1 - p01) + xlx(n01, p01) + xlx(n10, 1 - p11) + xlx(n11, p11)))
    c(pchisq(kupiec_lr(I, 1 - alfa), 1, lower.tail = FALSE), pchisq(kupiec_lr(I, 1 - alfa) + li, 2, lower.tail = FALSE)) }
  fila <- function(nom, Lx, V) { I <- as.integer(Lx > V); pp <- cc_p(I)
    data.frame(modelo = nom, dias = length(I), incumpl = sum(I), esperados = (1 - alfa) * length(I), kupiec_p = pp[1], christ_cc_p = pp[2],
               var_min = min(V), var_max = max(V)) }
  bt <- rbind(fila("historico", L[tt], vh), fila("normal", L[tt], vn), fila("riskmetrics", L[tt], vr),
              fila("garch", L[tt], vg), fila("fhs", L[t2], vf))
  s2n <- lam * s2[n] + (1 - lam) * r[n]^2
  sig <- c(VAR_HIST_SIGUIENTE = q(L[(n - v + 1):n]), VAR_FHS_SIGUIENTE = sqrt(s2n) * q(e[(n - v + 1):n]),
           VAR_RM_SIGUIENTE = z * sqrt(s2n), VAR_GARCH_SIGUIENTE = z * sqrt(om + ga * r[n]^2 + gb * g2[n]),
           PEOR_PERDIDA = max(L), ALFA_D4 = alfa)
  # 6.2 Cobertura: pérdida máxima con la put y semestres históricos de la cuota (hasta la fecha de valoración)
  pm <- leer_chico(f("parametros_D5.csv")); VAL <- a_fecha(pm$fecha_valoracion[1]); INI <- a_fecha(pm$inicio[1])
  S0 <- num1(pm, "S0"); K <- num1(pm, "k_put") * S0; Tm <- num1(pm, "T"); H <- as.integer(num1(pm, "horizonte_dias"))
  rp <- px_all[dias >= INI & dias <= VAL]; lc <- cumsum(log(1 + rp)); m <- length(rp)
  sem <- exp(lc[H:m] - c(0, lc)[1:(m - H + 1)]) - 1
  techo <- d5[["COLLAR_K_CALL"]] / S0 - 1
  cob <- c(PUT_PCT = d5[["BS_PUT"]] / S0, PERDIDA_MAX_PUT = (S0 - K + d5[["BS_PUT"]] * exp(d5[["R_T"]] * Tm)) / S0,
           DEDUCIBLE = 1 - K / S0, TECHO_COLLAR = techo, P_SEM_SOBRE_TECHO = mean(sem > techo),
           P_SEM_BAJO_K = mean(sem < K / S0 - 1), PEOR_SEMESTRE = min(sem), MEDIANA_SEMESTRE = median(sem),
           PERDIDA_BONOS_MM = d5[["CAMBIO_SHOCK_REAL"]] * d5[["VALOR_BONOS"]],
           PERDIDA_DURACION = -d5[["DURACION_MOD"]] * num1(pm, "shock_pb") / 1e4)
  list(bt = bt, sig = sig, cob = cob)
}, error = function(err) { message("Cifras del memo no calculadas: ", conditionMessage(err)); NULL })
if (!is.null(memo)) {
  write.csv(memo$bt, file.path(OUT, "backtest_modelos_VaR.csv"), row.names = FALSE)
  extra <- c(memo$sig, memo$cob)
  write.csv(data.frame(cifra = names(extra), valor = unname(extra)), file.path(OUT, "cifras_memo.csv"), row.names = FALSE)
  cat("\n==== CIFRAS DEL MEMO ====\n"); print(memo$bt, digits = 4); print(round(extra, 5))
}

# =============================================================================
# 6. ESCRIBIR
# =============================================================================
orden <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST", "KUPIEC_PVALOR",
  "CHRIST_PVALOR_CC", "BETA_MERCADO", "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
  "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL", "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW",
  "GARCH_ALFA", "GARCH_BETA", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
todo_v <- c(d4, d5, d6)
res <- data.frame(metrica = orden, valor = unname(todo_v[orden]))
write.csv(res, file.path(OUT, "resultados_E3.csv"), row.names = FALSE)
print(res, digits = 8)
cat("Escrito:", file.path(OUT, "resultados_E3.csv"), "\n")
