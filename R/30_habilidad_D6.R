# Pieza D6: ¿habilidad o suerte? (t clásico y Newey-West) y GARCH estimado + QLIKE. Basado en mi desafio6.R.

# Fechas del T-bill: ISO, AAAAMMDD o a/b/AAAA (MM/DD salvo que el primer número pase de 12)
fecha_flexible <- function(x) {
  x <- gsub("^\"|\"$", "", trimws(x))
  out <- rep(NA_integer_, length(x))
  iso <- grepl("^\\d{4}[-/.]\\d{1,2}[-/.]\\d{1,2}$", x)
  if (any(iso)) out[iso] <- as.integer(as.Date(gsub("[/.]", "-", x[iso]), "%Y-%m-%d"))
  comp <- grepl("^\\d{8}$", x)
  if (any(comp)) out[comp] <- as.integer(as.Date(x[comp], "%Y%m%d"))
  amb <- grepl("^\\d{1,2}[-/.]\\d{1,2}[-/.]\\d{4}$", x)
  if (any(amb)) {
    p <- do.call(rbind, strsplit(x[amb], "[-/.]"))
    a1 <- as.integer(p[, 1]); a2 <- as.integer(p[, 2])
    dmy <- any(a1 > 12) && !any(a2 > 12)
    mes <- if (dmy) a2 else a1; dia <- if (dmy) a1 else a2
    out[amb] <- as.integer(as.Date(sprintf("%s-%02d-%02d", p[, 3], mes, dia), "%Y-%m-%d"))
  }
  out
}

pieza_D6 <- function(datos, W, panel, salida) {
  par <- leer_chico(file.path(datos, "parametros_D6.csv"))
  INICIO <- fechas(par$inicio[1]); FIN <- fechas(par$fin_estimacion[1])
  ALFA <- num(par$alfa[1]); V <- as.integer(round(num(par$ventana[1]))); LAM <- num(par$lambda[1])
  GA_D4 <- num(par$garch_alfa_d4[1]); GB_D4 <- num(par$garch_beta_d4[1])
  Z <- qnorm(ALFA)

  rp_all <- serie_cartera(panel, W, "r")             # retorno TOTAL
  mues <- panel$dias >= INICIO
  fm <- panel$dias[mues]; r <- rp_all[mues]; rmk <- panel$rm[mues]
  N <- length(r); IS <- fm <= FIN; n <- sum(IS); OOS <- which(!IS)

  # ---- Tasa libre de riesgo ----
  tb_lin <- sub("^﻿", "", readLines(file.path(datos, "tbill_3m.csv"), encoding = "UTF-8", warn = FALSE))
  tb_lin <- tb_lin[nzchar(trimws(tb_lin))]
  cal <- list(FILAS_TBILL = length(tb_lin) - 1)
  cab <- tb_lin[1]
  sep_tb <- if (lengths(regmatches(cab, gregexpr(";", cab, fixed = TRUE))) > lengths(regmatches(cab, gregexpr(",", cab, fixed = TRUE)))) ";" else
    if (grepl("\t", cab, fixed = TRUE)) "\t" else ","
  campos <- strsplit(tb_lin[-1], sep_tb, fixed = TRUE)
  nom <- toupper(gsub("\"", "", trimws(strsplit(cab, sep_tb, fixed = TRUE)[[1]])))
  col_v <- match("DTB3", nom); if (is.na(col_v)) col_v <- 2L
  tb_f_txt <- vapply(campos, function(z) if (length(z) >= 1) z[1] else NA_character_, "")
  tb_v_txt <- gsub("\"", "", trimws(vapply(campos, function(z) if (length(z) >= col_v) z[col_v] else NA_character_, "")))
  if (sep_tb == ";") tb_v_txt <- gsub(",", ".", tb_v_txt, fixed = TRUE)
  tb_v <- suppressWarnings(as.numeric(tb_v_txt))                   # "." -> NA (faltante)
  tb_v[!is.finite(tb_v) | tb_v < -5 | tb_v > 30] <- NA
  tb_f <- fecha_flexible(tb_f_txt)
  cal$TBILL_FALTANTES <- sum(is.na(tb_v))
  ok_tb <- !is.na(tb_v) & !is.na(tb_f)
  tb <- data.frame(fecha = tb_f[ok_tb], dtb3 = tb_v[ok_tb])
  tb <- tb[order(tb$fecha, seq_len(nrow(tb))), ]
  tb <- tb[!duplicated(tb$fecha, fromLast = TRUE), ]
  jt <- findInterval(fm, tb$fecha); jt[jt == 0] <- 1L               # última cotización válida en o antes
  dtb3_dia <- tb$dtb3[jt]
  rf <- dtb3_dia / 100 / 252
  cal$DIAS_FONDO_SIN_TBILL <- sum(!(fm %in% tb$fecha))
  cal$RF_PROMEDIO_PCT <- mean(dtb3_dia[IS])
  e <- r - rf; em <- rmk - rf

  # ---- Habilidad o suerte (dentro de muestra) ----
  eI <- e[IS]; emI <- em[IS]
  NW_L <- floor(4 * (n / 100)^(2 / 9))
  MEDIA <- mean(eI)
  T_CLASICO <- MEDIA / (sd(eI) / sqrt(n))
  d <- eI - MEDIA; vnw <- sum(d * d) / n
  if (NW_L >= 1) for (j in 1:NW_L) vnw <- vnw + 2 * (1 - j / (NW_L + 1)) * sum(d[(j + 1):n] * d[1:(n - j)]) / n
  T_NW <- MEDIA / sqrt(vnw / n)

  X <- cbind(1, emI); XtXi <- solve(crossprod(X))
  coef <- drop(XtXi %*% crossprod(X, eI)); u <- drop(eI - X %*% coef)
  se_cl <- sqrt(diag(sum(u^2) / (n - 2) * XtXi))
  Xu <- X * u; S <- crossprod(Xu)
  if (NW_L >= 1) for (j in 1:NW_L) {
    G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE])
    S <- S + (1 - j / (NW_L + 1)) * (G + t(G))
  }
  se_nw <- sqrt(diag(XtXi %*% S %*% XtXi))

  # ---- GARCH(1,1) por grilla (sobre r, media cero, varianza objetivo) ----
  rI <- r[IS]; s0 <- var(rI); LOG2PI <- log(2 * pi)
  garch_s2 <- function(x, a, b, s0) {
    if (length(x) == 1) return(s0)
    c(s0, as.numeric(stats::filter((1 - a - b) * s0 + a * x[-length(x)]^2, b, method = "recursive", init = s0)))
  }
  ewma_s2 <- function(x, lam, s0) {
    if (length(x) == 1) return(s0)
    c(s0, as.numeric(stats::filter((1 - lam) * x[-length(x)]^2, lam, method = "recursive", init = s0)))
  }
  logver <- function(x, s2) -0.5 * sum(LOG2PI + log(s2) + x^2 / s2)
  mejor <- c(a = NA, b = NA, ll = -Inf)
  for (ia in 1:30) for (ib in 50:98) {                 # alfa creciente, luego beta creciente
    if (ia + ib >= 99.5) next                          # sin alfa + beta >= 0,995
    ll <- logver(rI, garch_s2(rI, ia / 100, ib / 100, s0))
    if (is.finite(ll) && ll > mejor[["ll"]]) mejor <- c(a = ia / 100, b = ib / 100, ll = ll)
  }
  GA <- mejor[["a"]]; GB <- mejor[["b"]]

  # ---- Validación fuera de muestra (pronóstico de t con info hasta t-1) ----
  s2_g <- garch_s2(r, GA, GB, s0); s2_rm <- ewma_s2(r, LAM, s0)
  h_hist <- vapply(OOS, function(t) var(r[max(1, t - V):(t - 1)]), 0)
  h_rm <- s2_rm[OOS]; h_g <- s2_g[OOS]; rO <- r[OOS]
  qlike <- function(h) mean(log(h) + rO^2 / h)
  Q <- c(qlike(h_hist), qlike(h_rm), qlike(h_g))
  I_g <- as.integer(-rO > Z * sqrt(h_g))

  completo <- list(
    N_IS = n, MEDIA_EXCESO = MEDIA, T_CLASICO = T_CLASICO, NW_LAGS = NW_L, T_NW = T_NW,
    ALFA_ANUAL = 252 * coef[[1]], BETA = coef[[2]], T_ALFA_CLASICO = coef[[1]] / se_cl[1],
    T_ALFA_NW = coef[[1]] / se_nw[1], T_BETA_NW = coef[[2]] / se_nw[2],
    GARCH_ALFA = GA, GARCH_BETA = GB, GARCH_PERSISTENCIA = GA + GB, GARCH_VIDA_MEDIA = log(0.5) / log(GA + GB),
    GARCH_LOGVER = mejor[["ll"]], LOGVER_D4 = logver(rI, garch_s2(rI, GA_D4, GB_D4, s0)),
    LOGVER_RM = logver(rI, ewma_s2(rI, LAM, s0)), N_OOS = length(OOS),
    QLIKE_HIST = Q[1], QLIKE_EWMA = Q[2], QLIKE_GARCH = Q[3], MEJOR_MODELO = which.min(Q),
    INCUMPL_GARCH_OOS = sum(I_g), KUPIEC_PVALOR_GARCH_OOS = kupiec(I_g, ALFA)[["p"]],
    VOL_GARCH_SIGUIENTE = sqrt(252 * ((1 - GA - GB) * s0 + GA * r[N]^2 + GB * s2_g[N])))
  escribir_metricas(completo, file.path(salida, "detalle_D6_resultados.csv"))
  escribir_metricas(cal, file.path(salida, "detalle_D6_calidad.csv"))
  completo
}
