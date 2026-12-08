# Pieza D4: riesgo y backtest del VaR (reglas de riesgo 1-9 del D4). Basado en mi desafio4.R.
pieza_D4 <- function(datos, W, panel, salida) {
  par <- leer(file.path(datos, "parametros_riesgo.csv"), colClasses = "character")
  ALFA <- num(par$alfa[1]); V <- as.integer(num(par$ventana[1])); INICIO <- fechas(par$inicio[1])
  LAM <- num(par$lambda[1]); GA <- num(par$garch_alfa[1]); GB <- num(par$garch_beta[1])
  Z <- qnorm(ALFA)

  rp_all <- serie_cartera(panel, W, "r")
  mues <- panel$dias >= INICIO
  fechas_m <- panel$dias[mues]
  r <- rp_all[mues]; rmk <- panel$rm[mues]
  L <- -r; n <- length(L)

  VAR_HIST <- unname(quantile(L, ALFA))
  ES_HIST <- mean(L[L >= VAR_HIST])
  VAR_NORMAL <- -mean(r) + sd(r) * Z
  ES_NORMAL <- -mean(r) + sd(r) * dnorm(Z) / (1 - ALFA)
  RET_ACUM <- prod(1 + r) - 1

  # Backtest: t = v+1..n con las v pérdidas anteriores
  idx <- (V + 1):n; TT <- length(idx)
  var_h <- es_h <- var_n <- numeric(TT)
  for (j in seq_len(TT)) {
    t <- idx[j]; win <- L[(t - V):(t - 1)]
    q <- unname(quantile(win, ALFA))
    var_h[j] <- q; es_h[j] <- mean(win[win >= q])
    var_n[j] <- mean(win) + sd(win) * Z
  }
  # RiskMetrics y GARCH con parámetros dados desde sigma2_{v+1} = var(r_1..r_v)
  sig2_rm <- sig2_g <- rep(NA_real_, n)
  s0 <- var(r[1:V]); OMEGA <- (1 - GA - GB) * s0
  sig2_rm[V + 1] <- s0; sig2_g[V + 1] <- s0
  if (n >= V + 2) for (t in (V + 2):n) {
    sig2_rm[t] <- LAM * sig2_rm[t - 1] + (1 - LAM) * r[t - 1]^2
    sig2_g[t] <- OMEGA + GA * r[t - 1]^2 + GB * sig2_g[t - 1]
  }
  sig_rm <- sqrt(sig2_rm)
  var_rm <- Z * sig_rm[idx]; var_g <- Z * sqrt(sig2_g[idx])
  e <- rep(NA_real_, n); e[(V + 1):n] <- L[(V + 1):n] / sig_rm[(V + 1):n]
  var_f <- rep(NA_real_, TT)
  for (j in seq_len(TT)) { t <- idx[j]; if (t >= 2 * V + 1) var_f[j] <- sig_rm[t] * unname(quantile(e[(t - V):(t - 1)], ALFA)) }

  Lbt <- L[idx]
  I_h <- as.integer(Lbt > var_h); I_n <- as.integer(Lbt > var_n)
  I_rm <- as.integer(Lbt > var_rm); I_g <- as.integer(Lbt > var_g)
  mf <- !is.na(var_f); I_f <- as.integer(Lbt[mf] > var_f[mf])

  christoffersen <- function(I) {
    a <- I[-length(I)]; b <- I[-1]
    n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
    p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
    p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
    p <- (n01 + n11) / (n00 + n01 + n10 + n11)
    l1 <- xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)
    l0 <- xlogy(n00 + n10, 1 - p) + xlogy(n01 + n11, p)
    lr_ind <- -2 * (l0 - l1); lr_cc <- kupiec(I, ALFA)[["lr"]] + lr_ind
    c(lr_ind = lr_ind, p_ind = pchisq(lr_ind, 1, lower.tail = FALSE), lr_cc = lr_cc, p_cc = pchisq(lr_cc, 2, lower.tail = FALSE))
  }
  K <- kupiec(I_h, ALFA); C <- christoffersen(I_h)
  s2n <- LAM * sig2_rm[n] + (1 - LAM) * r[n]^2

  completo <- list(
    VAR_HIST = VAR_HIST, ES_HIST = ES_HIST, VAR_NORMAL = VAR_NORMAL, ES_NORMAL = ES_NORMAL,
    VAR_RM_SIGUIENTE = Z * sqrt(s2n), VAR_GARCH_SIGUIENTE = Z * sqrt(OMEGA + GA * r[n]^2 + GB * sig2_g[n]),
    VAR_FHS_SIGUIENTE = sqrt(s2n) * unname(quantile(e[(n - V + 1):n], ALFA)),
    N_DIAS = n, RET_ACUM = RET_ACUM, BT_N_OBS = TT,
    BT_INCUMPL_HIST = sum(I_h), BT_INCUMPL_NORMAL = sum(I_n), BT_INCUMPL_RM = sum(I_rm), BT_INCUMPL_GARCH = sum(I_g),
    KUPIEC_LR = K[["lr"]], KUPIEC_PVALOR = K[["p"]], CHRIST_LR_IND = C[["lr_ind"]], CHRIST_PVALOR_IND = C[["p_ind"]],
    CHRIST_LR_CC = C[["lr_cc"]], CHRIST_PVALOR_CC = C[["p_cc"]],
    KUPIEC_PVALOR_NORMAL = kupiec(I_n, ALFA)[["p"]], CHRIST_PVALOR_CC_NORMAL = christoffersen(I_n)[["p_cc"]],
    KUPIEC_PVALOR_RM = kupiec(I_rm, ALFA)[["p"]], CHRIST_PVALOR_CC_RM = christoffersen(I_rm)[["p_cc"]],
    KUPIEC_PVALOR_GARCH = kupiec(I_g, ALFA)[["p"]], CHRIST_PVALOR_CC_GARCH = christoffersen(I_g)[["p_cc"]],
    BT_N_OBS_FHS = sum(mf), BT_INCUMPL_FHS = sum(I_f), KUPIEC_PVALOR_FHS = kupiec(I_f, ALFA)[["p"]],
    ES_BT_Z2 = sum(Lbt * I_h / es_h) / (TT * (1 - ALFA)) - 1,
    RET_ACUM_MERCADO = prod(1 + rmk) - 1, BETA_MERCADO = cov(r, rmk) / var(rmk),
    VAR_HIST_ACTIVO = unname(quantile(rmk - r, ALFA)))
  escribir_metricas(completo, file.path(salida, "detalle_D4_riesgo.csv"))

  inc_f <- rep(NA_integer_, TT); inc_f[mf] <- I_f
  bt <- data.frame(fecha = format(as.Date(fechas_m[idx], origin = "1970-01-01")), perdida = Lbt,
                   var_hist = var_h, es_hist = es_h, var_normal = var_n, var_rm = var_rm, var_garch = var_g,
                   var_fhs = var_f, incumpl_hist = I_h, incumpl_normal = I_n, incumpl_rm = I_rm,
                   incumpl_garch = I_g, incumpl_fhs = inc_f)
  write.csv(bt, file.path(salida, "detalle_D4_backtest.csv"), row.names = FALSE, na = "")
  completo
}
