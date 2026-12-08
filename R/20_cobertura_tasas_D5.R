# Pieza D5: curva NSS, opciones sobre la cuota y riesgo de tasas de los bonos. Basado en mi desafio5.R.
sin_tildes <- function(x) chartr("áéíóúñ", "aeioun", tolower(trimws(x)))

pieza_D5 <- function(datos, W, panel, salida) {
  par <- leer_chico(file.path(datos, "parametros_D5.csv"))
  FV <- fechas(par$fecha_valoracion[1]); INICIO <- fechas(par$inicio[1])
  V <- as.integer(num(par$ventana[1])); LAM <- num(par$lambda[1])
  GA <- num(par$garch_alfa[1]); GB <- num(par$garch_beta[1])
  S0 <- num(par$s0[1]); KP <- num(par$k_put[1]); TT <- num(par$t[1])
  H <- as.integer(num(par$horizonte_dias[1])); NB <- as.integer(num(par$n_binomial[1]))
  NMC <- as.integer(num(par$n_mc[1])); SEM <- as.integer(num(par$semilla_mc[1])); SHOCK <- num(par$shock_pb[1]) / 1e4
  K <- KP * S0

  # ---- A. La curva ----
  tas <- leer_chico(file.path(datos, "tasas_mercado.csv"))
  cal <- list(FILAS_TASAS = nrow(tas))
  tas$inst <- toupper(trimws(tas$instrumento))
  tas$ver <- num(tas$version); tas$ver[is.na(tas$ver)] <- 0
  tas$orden <- seq_len(nrow(tas))
  o <- order(tas$inst, -tas$ver, -tas$orden)           # versión más alta por instrumento
  mejor <- !duplicated(tas$inst[o])
  cal$FILAS_VERSION_ANTIGUA <- sum(!mejor)
  tas <- tas[sort(o[mejor]), ]
  ok_est <- sin_tildes(tas$estado) == "ok"              # solo estado ok
  cal$FILAS_STALE <- sum(!ok_est)
  tas <- tas[ok_est, ]
  cal$TASAS_USADAS <- nrow(tas)

  u <- sin_tildes(tas$unidad)
  f_unidad <- ifelse(startsWith(u, "d"), 1 / 365, ifelse(startsWith(u, "s") | startsWith(u, "w"), 7 / 365,
              ifelse(startsWith(u, "m"), 1 / 12, ifelse(startsWith(u, "a") | startsWith(u, "y"), 1, NA))))
  if (anyNA(f_unidad)) stop("Unidad de plazo desconocida: ", paste(unique(tas$unidad[is.na(f_unidad)]), collapse = ", "))
  mm <- num(tas$plazo) * f_unidad

  # Escala: una tasa del Tesoro sobre 20% en fracción no es creíble -> viene en %; sobre 30 -> pb
  y <- num(tas$tasa)
  en_pb <- abs(y) >= 30; en_pct <- !en_pb & abs(y) > 0.2
  y <- ifelse(en_pb, y / 1e4, ifelse(en_pct, y / 100, y))
  cal$TASAS_EN_PORCENTAJE <- sum(en_pct)

  # Convención por fila (la nota del proveedor dice "todas continuas"; la columna manda)
  cv <- sin_tildes(tas$convencion)
  es_cont <- grepl("cont", cv); es_efec <- !es_cont & grepl("efect", cv)
  frec <- ifelse(grepl("semes", cv), 2, ifelse(grepl("trimes", cv), 4, ifelse(grepl("mens", cv), 12, ifelse(grepl("anual", cv), 1, NA))))
  es_nom <- !es_cont & !es_efec & grepl("nominal", cv)
  es_simple <- !es_cont & !es_efec & !es_nom & (grepl("simple", cv) | grepl("lineal", cv))
  if (any(!(es_cont | es_efec | es_nom | es_simple)) || any(es_nom & is.na(frec)))
    stop("Convención desconocida: ", paste(unique(tas$convencion[!(es_cont | es_efec | es_nom | es_simple)]), collapse = ", "))
  z <- ifelse(es_cont, y, ifelse(es_efec, log(1 + y),
       ifelse(es_nom, frec * log(1 + y / ifelse(is.na(frec), 1, frec)), log(1 + y * mm) / mm)))
  cal$PLAZOS_EN_DIAS <- sum(startsWith(u, "d")); cal$PLAZOS_EN_MESES <- sum(startsWith(u, "m"))
  cal$TASAS_CONTINUAS <- sum(es_cont); cal$TASAS_EFECTIVAS <- sum(es_efec)
  cal$TASAS_NOMINAL_SEMESTRAL <- sum(es_nom & frec == 2)

  f1 <- function(m, tau) (1 - exp(-m / tau)) / (m / tau)
  X_nss <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
  best <- list(sse = Inf)
  for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
    X <- X_nss(mm, t1, t2)
    b <- qr.coef(qr(X), z); b[is.na(b)] <- 0
    sse <- sum((z - X %*% b)^2)
    if (sse < best$sse) best <- list(sse = sse, b = b, t1 = t1, t2 = t2)
  }
  nss <- best; nss$rmse_pb <- sqrt(nss$sse / length(z)) * 1e4
  zc <- function(m) as.numeric(X_nss(m, nss$t1, nss$t2) %*% nss$b)
  R <- zc(TT)

  # ---- B. El subyacente: retornos de PRECIO de la cartera desde inicio hasta fecha_valoracion ----
  rp_all <- serie_cartera(panel, W, "rp"); rd_all <- serie_cartera(panel, W, "rd")
  mues <- panel$dias >= INICIO & panel$dias <= FV
  r <- rp_all[mues]; dv <- rd_all[mues]; n <- length(r)
  Q_DIV <- log(1 + sum(dv[max(1, n - 251):n]))
  SIGMA_HIST <- sd(r[(n - V + 1):n]) * sqrt(252)
  s0 <- var(r[1:V]); OMEGA <- (1 - GA - GB) * s0
  s2_rm <- s0; s2_g <- s0
  if (n >= V + 1) for (t in (V + 1):n) {          # al salir: varianza para el día n+1
    s2_rm <- LAM * s2_rm + (1 - LAM) * r[t]^2
    s2_g <- OMEGA + GA * r[t]^2 + GB * s2_g
  }
  SIGMA_EWMA <- sqrt(252 * s2_rm)
  VL <- OMEGA / (1 - GA - GB)
  SIGMA_GARCH <- sqrt(252 * mean(VL + (GA + GB)^(0:(H - 1)) * (s2_g - VL)))

  # ---- C. Opciones ----
  bs <- function(S, K, r, q, s, T) {
    d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
    list(call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2),
         put = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1), d1 = d1, d2 = d2)
  }
  SG <- SIGMA_GARCH; q <- Q_DIV
  o_bs <- bs(S0, K, R, q, SG, TT)
  dt <- TT / NB; uu <- exp(SG * sqrt(dt)); dd <- 1 / uu
  p <- (exp((R - q) * dt) - dd) / (uu - dd)
  v <- pmax(K - S0 * uu^(0:NB) * dd^(NB:0), 0)
  for (i in NB:1) v <- exp(-R * dt) * (p * v[2:(i + 1)] + (1 - p) * v[1:i])
  set.seed(SEM)
  Zs <- rnorm(NMC %/% 2)
  drift <- (R - q - SG^2 / 2) * TT; vol <- SG * sqrt(TT)
  pago <- (pmax(K - S0 * exp(drift + vol * Zs), 0) + pmax(K - S0 * exp(drift - vol * Zs), 0)) / 2
  fc <- function(kc) bs(S0, kc, R, q, SG, TT)$call - o_bs$put
  COLLAR_K <- if (fc(S0) > 0) uniroot(fc, c(S0, S0 * 50), tol = 1e-12)$root else NA_real_

  # ---- D. Bonos ----
  bon <- leer_chico(file.path(datos, "bonos_fondo.csv"))
  bon$nom <- num(bon$nominal_usd_mm); bon$cup <- num(bon$cupon_anual_pct)
  bon$frec <- as.integer(num(bon$frecuencia)); bon$venc <- fechas(bon$vencimiento)
  vig <- !is.na(bon$venc) & bon$venc > FV
  cal$BONOS_VENCIDOS <- sum(!vig)
  bon <- bon[vig, ]
  menos_meses <- function(fecha, k) {     # resta k meses; si el día no existe, último día del mes
    d <- as.POSIXlt(as.Date(fecha, origin = "1970-01-01"))
    tot <- d$year * 12 + d$mon - k
    ini <- as.Date(sprintf("%04d-%02d-01", tot %/% 12 + 1900, tot %% 12 + 1))
    fin <- as.Date(sprintf("%04d-%02d-01", (tot + 1) %/% 12 + 1900, (tot + 1) %% 12 + 1)) - 1
    as.integer(pmin(ini + d$mday - 1, fin))
  }
  flujos <- do.call(rbind, lapply(seq_len(nrow(bon)), function(i) {
    k <- 0:ceiling((bon$venc[i] - FV) / 365 * bon$frec[i] + 2)
    f <- menos_meses(bon$venc[i], k * 12 / bon$frec[i]); f <- f[f > FV]
    cf <- rep(bon$nom[i] * bon$cup[i] / 100 / bon$frec[i], length(f))
    cf[f == bon$venc[i]] <- cf[f == bon$venc[i]] + bon$nom[i]
    data.frame(bono = bon$bono[i], t = (f - FV) / 365, cf = cf)
  }))
  z_b <- zc(flujos$t)
  valor <- function(hh) sum(flujos$cf * exp(-(z_b + hh) * flujos$t))
  V0 <- valor(0); hb <- 1e-4; Vu <- valor(hb); Vd <- valor(-hb)
  DUR <- (Vd - Vu) / (2 * V0 * hb); CONV <- (Vu + Vd - 2 * V0) / (V0 * hb^2)

  completo <- list(
    NSS_B0 = nss$b[1], NSS_B1 = nss$b[2], NSS_B2 = nss$b[3], NSS_B3 = nss$b[4], NSS_TAU1 = nss$t1, NSS_TAU2 = nss$t2,
    NSS_RMSE_PB = nss$rmse_pb, R_T = R, N_DIAS_HIST = n, Q_DIVIDENDOS = Q_DIV,
    SIGMA_HIST = SIGMA_HIST, SIGMA_EWMA = SIGMA_EWMA, SIGMA_GARCH_T = SIGMA_GARCH,
    BS_PUT = o_bs$put, BS_CALL = o_bs$call, PARIDAD = o_bs$call - o_bs$put - (S0 * exp(-q * TT) - K * exp(-R * TT)),
    BIN_PUT = v[1], MC_PUT = exp(-R * TT) * mean(pago), MC_SE = exp(-R * TT) * sd(pago) / sqrt(NMC %/% 2),
    PUT_DELTA = exp(-q * TT) * (pnorm(o_bs$d1) - 1),
    PUT_GAMMA = exp(-q * TT) * dnorm(o_bs$d1) / (S0 * SG * sqrt(TT)),
    PUT_VEGA = S0 * exp(-q * TT) * dnorm(o_bs$d1) * sqrt(TT) / 100, PROB_EJERCICIO = pnorm(-o_bs$d2),
    BS_PUT_SIGMA_HIST = bs(S0, K, R, q, SIGMA_HIST, TT)$put, BS_PUT_SIGMA_EWMA = bs(S0, K, R, q, SIGMA_EWMA, TT)$put,
    PERDIDA_MAX_CUBIERTA = (S0 - K + o_bs$put * exp(R * TT)) / S0, COLLAR_K_CALL = COLLAR_K,
    N_BONOS_VIGENTES = nrow(bon), VALOR_BONOS = V0, DURACION_MOD = DUR, CONVEXIDAD = CONV, DV01 = (Vd - Vu) / 2,
    CAMBIO_SHOCK_REAL = valor(SHOCK) / V0 - 1, CAMBIO_SHOCK_DURACION = -DUR * SHOCK,
    CAMBIO_SHOCK_DUR_CONV = -DUR * SHOCK + 0.5 * CONV * SHOCK^2)
  escribir_metricas(completo, file.path(salida, "detalle_D5_resultados.csv"))
  escribir_metricas(cal, file.path(salida, "detalle_D5_calidad_tasas.csv"))
  completo
}
