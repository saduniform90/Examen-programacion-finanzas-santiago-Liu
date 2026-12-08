# Lector común (reglas 1 a 8 del D4). Basado en mi desafio4.R / desafio5.R / desafio6.R.
# Construye UNA vez el panel de retornos de todos los emisores; cada pieza lo filtra a su muestra.

leer <- function(path, colClasses = NA) {
  cab <- readLines(path, n = 1, encoding = "UTF-8", warn = FALSE)
  cab <- sub("^﻿", "", cab)
  n_pc <- lengths(regmatches(cab, gregexpr(";", cab, fixed = TRUE)))
  n_c <- lengths(regmatches(cab, gregexpr(",", cab, fixed = TRUE)))
  sep <- if (n_pc > n_c) ";" else ","
  dec <- if (sep == ";") "," else "."
  df <- read.table(path, sep = sep, dec = dec, header = TRUE, colClasses = colClasses, quote = "\"",
                   comment.char = "", strip.white = TRUE, fileEncoding = "UTF-8-BOM", check.names = FALSE)
  names(df) <- trimws(names(df))
  df
}

# Archivos chicos: descarta líneas de comentario (#) y vacías; todo como texto
leer_chico <- function(path) {
  x <- readLines(path, encoding = "UTF-8", warn = FALSE)
  x <- sub("^﻿", "", x)
  x <- x[nzchar(trimws(x)) & !grepl("^\\s*#", x)]
  n_pc <- lengths(regmatches(x[1], gregexpr(";", x[1], fixed = TRUE)))
  n_c <- lengths(regmatches(x[1], gregexpr(",", x[1], fixed = TRUE)))
  sep <- if (n_pc > n_c) ";" else ","
  df <- read.table(text = x, sep = sep, header = TRUE, colClasses = "character", quote = "\"",
                   comment.char = "", strip.white = TRUE, check.names = FALSE)
  names(df) <- tolower(trimws(names(df)))
  df
}

# Fechas -> entero de días (detecta el formato con el primer valor; convierte solo los únicos)
fechas <- function(x) {
  x <- trimws(as.character(x))
  u <- unique(x)
  m <- u[!is.na(u) & nzchar(u)][1]
  fmt <- if (is.na(m)) "%Y-%m-%d" else if (grepl("^\\d{4}-", m)) "%Y-%m-%d" else if (grepl("^\\d{4}/", m)) "%Y/%m/%d" else
    if (grepl("^\\d{1,2}/", m)) "%d/%m/%Y" else "%d-%m-%Y"
  as.integer(as.Date(u, format = fmt))[match(x, u)]
}

num <- function(x) if (is.numeric(x)) as.numeric(x) else as.numeric(gsub(",", ".", trimws(as.character(x)), fixed = TRUE))
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))

kupiec <- function(I, alfa) {
  T_ <- length(I); x <- sum(I); p <- 1 - alfa; pi <- x / T_
  lr <- -2 * ((xlogy(T_ - x, 1 - p) + xlogy(x, p)) - (xlogy(T_ - x, 1 - pi) + xlogy(x, pi)))
  c(lr = lr, p = pchisq(lr, 1, lower.tail = FALSE))
}

# Panel: retornos de precio (rp) y de dividendo (rd) de todos los emisores; r total = rp + rd
construir_panel <- function(datos) {
  f <- function(n) file.path(datos, n)
  maestro <- leer(f("maestro_emisores.csv"), colClasses = "character")
  maestro$desde <- fechas(maestro$desde)
  h <- trimws(maestro$hasta)
  lejana <- is.na(h) | h == "" | grepl("^9999|9999$", h)
  maestro$hasta <- ifelse(lejana, 9e6, fechas(ifelse(lejana, NA, h)))

  salidas <- leer(f("salidas_de_bolsa.csv"), colClasses = "character")
  salidas <- data.frame(id = trimws(salidas$id), ultimo_dia = fechas(salidas$ultimo_dia),
                        retorno_final = num(salidas$retorno_final))

  tc <- leer(f("tipo_cambio.csv"), colClasses = "character")
  tc <- data.frame(fecha = fechas(tc[[1]]), x = num(tc[[2]]))
  tc <- tc[!is.na(tc$fecha) & !is.na(tc$x), ]
  tc <- tc[order(tc$fecha), ]
  tc <- tc[!duplicated(tc$fecha, fromLast = TRUE), ]

  eventos <- leer(f("eventos_corporativos.csv"), colClasses = "character")
  eventos <- data.frame(ticker = trimws(eventos$ticker), fecha = fechas(eventos$fecha),
                        tipo = toupper(trimws(eventos$tipo)), valor = num(eventos$valor))

  leer_precios <- function(path) {
    df <- leer(path, colClasses = c("character", "character", "character", "NULL", "character"))
    data.frame(fecha = fechas(df[[1]]), ticker = trimws(df[[2]]), precio = num(df[[3]]), version = num(df[[4]]))
  }
  scl <- leer_precios(f("precios_SCL.csv"))
  nyc <- leer_precios(f("precios_NYC.csv"))
  cal <- list(FILAS_SCL = nrow(scl), FILAS_NYC = nrow(nyc))

  # Regla 1: días hábiles del fondo = unión de fechas de ambas bolsas
  dias <- sort(unique(c(unique(scl$fecha), unique(nyc$fecha))))

  # Regla 3: id cuyo ticker estaba vigente en la fecha
  TK <- unique(maestro$ticker)
  mk <- match(maestro$ticker, TK) * 1e7 + maestro$desde
  om <- order(mk); m_key <- mk[om]
  asignar_id <- function(ticker, fecha) {
    tki <- match(ticker, TK)
    j <- findInterval(tki * 1e7 + fecha, m_key)
    j[is.na(tki) | j == 0] <- NA
    fila <- om[j]
    ok <- !is.na(fila) & maestro$ticker[fila] == ticker & fecha >= maestro$desde[fila] & fecha <= maestro$hasta[fila]
    ok[is.na(ok)] <- FALSE
    ifelse(ok, maestro$id[fila], NA_character_)
  }

  limpiar <- function(df) {
    n0 <- nrow(df)
    # Regla 2: filas corregidas -> versión más alta (empate: la última del archivo)
    key <- match(df$ticker, unique(df$ticker)) * 1e6 + df$fecha
    o <- order(key, -df$version, -seq_len(n0))
    o <- o[!duplicated(key[o])]
    df <- df[o, ]
    dup <- n0 - nrow(df)
    df$id <- asignar_id(df$ticker, df$fecha)
    df <- df[!is.na(df$id), ]
    # Regla 4: filas posteriores a ultimo_dia no cuentan
    ult <- salidas$ultimo_dia[match(df$id, salidas$id)]
    post <- !is.na(ult) & df$fecha > ult
    list(df = df[!post, c("fecha", "ticker", "precio", "id")], dup = dup, post = sum(post))
  }
  a <- limpiar(scl); b <- limpiar(nyc)
  rm(scl, nyc); invisible(gc())
  cal$PARES_DUPLICADOS <- a$dup + b$dup
  cal$FILAS_POST_SALIDA <- a$post + b$post
  cal$DIAS_FONDO <- length(dias)
  cal$DIAS_FONDO_SIN_TC <- sum(!(dias %in% tc$fecha))

  # Regla 5: tipo de cambio = último valor disponible (SCL); 1 en NYC
  j <- findInterval(a$df$fecha, tc$fecha); j[j == 0] <- NA
  a$df$x <- tc$x[j]
  b$df$x <- 1
  px <- rbind(a$df, b$df)
  rm(a, b); invisible(gc())

  # Eventos: id vigente en su fecha; k = producto de splits, D = suma de dividendos del día
  eventos$id <- asignar_id(eventos$ticker, eventos$fecha)
  ev <- eventos[!is.na(eventos$id), ]
  es_split <- ev$tipo == "SPLIT"; es_div <- startsWith(ev$tipo, "DIV")
  IDS <- unique(maestro$id)
  ev_key <- match(ev$id, IDS) * 1e7 + ev$fecha
  k_ev <- tapply(ifelse(es_split, ev$valor, 1), ev_key, prod)
  d_ev <- tapply(ifelse(es_div, ev$valor, 0), ev_key, sum)
  px_key <- match(px$id, IDS) * 1e7 + px$fecha
  im <- match(px_key, as.numeric(names(k_ev)))
  px$k <- ifelse(is.na(im), 1, k_ev[im])
  px$d <- ifelse(is.na(im), 0, d_ev[im])

  # Regla 6: retorno total en USD entre filas consecutivas del mismo emisor = precio + dividendo
  o <- order(px_key)
  px <- px[o, ]
  usd <- px$precio / px$x
  n_px <- nrow(px)
  prev <- c(NA, usd[-n_px])
  prev[c(TRUE, px$id[-1] != px$id[-n_px])] <- NA
  px$rp <- ((px$precio * px$k) / px$x) / prev - 1
  px$rd <- (px$d / px$x) / prev
  ret <- px[!is.na(px$rp), c("id", "fecha", "rp", "rd")]

  # Regla 4: retorno_final el primer día hábil del fondo después de ultimo_dia
  pos <- findInterval(salidas$ultimo_dia, dias) + 1
  sal <- salidas[!is.na(pos) & pos <= length(dias) & salidas$id %in% maestro$id, ]
  sal_f <- dias[findInterval(sal$ultimo_dia, dias) + 1]
  ret_all <- rbind(ret, data.frame(id = sal$id, fecha = sal_f, rp = sal$retorno_final, rd = 0))
  ret_all$r <- ret_all$rp + ret_all$rd

  # Regla 8: índice de mercado = promedio simple de todos los emisores con retorno ese día
  di <- match(ret_all$fecha, dias)
  fl <- factor(di, levels = seq_along(dias))
  s_r <- tapply(ret_all$r, fl, sum)
  c_r <- tapply(ret_all$r, fl, length)
  rm_all <- ifelse(is.na(c_r) | c_r == 0, 0, s_r / c_r)

  cal$EMISORES_CON_CAMBIO_TICKER <- sum(tapply(maestro$ticker, maestro$id, function(z) length(unique(z))) > 1)
  list(dias = dias, ret = ret_all, di = di, rm = as.numeric(rm_all), ev = ev, es_split = es_split,
       es_div = es_div, cal = cal)
}

# Serie diaria de la cartera (regla 7: pesos fijos) sobre todos los días del fondo
serie_cartera <- function(panel, W, col = "r") {
  ret <- panel$ret
  en_c <- ret$id %in% names(W)
  fl <- factor(panel$di[en_c], levels = seq_along(panel$dias))
  x <- tapply(ret[[col]][en_c] * W[ret$id[en_c]], fl, sum)
  x[is.na(x)] <- 0
  as.numeric(x)
}
