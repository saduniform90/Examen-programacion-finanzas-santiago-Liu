# FIN443 - E3 Parte B: herramienta de riesgo (D4 + D5 + D6 en un solo comando)
# Uso:  Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Escribe <carpeta_salida>/resultados_E3.csv (metrica,valor; 30 filas) y archivos detalle_*.csv.
# Solo R base (stats): no necesita paquetes. No modifica la carpeta de datos.
options(stringsAsFactors = FALSE, warn = 1)
t_ini <- Sys.time()

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
datos <- normalizePath(args[1], mustWork = TRUE)
rut_in <- args[2]
salida <- args[3]
dir.create(salida, showWarnings = FALSE, recursive = TRUE)

# Módulos en R/, junto a este script (sin rutas fijas)
f_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
base_dir <- if (length(f_arg)) dirname(normalizePath(sub("^--file=", "", f_arg[1]))) else getwd()
for (f in sort(list.files(file.path(base_dir, "R"), pattern = "\\.R$", full.names = TRUE))) source(f, encoding = "UTF-8")

fmt_num <- function(v) {
  v <- suppressWarnings(as.numeric(v))
  ifelse(is.na(v), "NA", ifelse(v == round(v) & abs(v) < 1e12, sprintf("%.0f", v), sprintf("%.15g", v)))
}
escribir_metricas <- function(lst, path) {
  v <- vapply(lst, function(x) as.numeric(x)[1], 0)
  writeLines(c("metrica,valor", paste0(names(v), ",", fmt_num(v))), path)
}

METRICAS <- c("N_DIAS","RET_ACUM","VAR_HIST","ES_HIST","VAR_NORMAL","ES_NORMAL","BT_INCUMPL_HIST","KUPIEC_PVALOR",
  "CHRIST_PVALOR_CC","BETA_MERCADO","R_T","Q_DIVIDENDOS","SIGMA_HIST","BS_PUT","PUT_DELTA","COLLAR_K_CALL",
  "VALOR_BONOS","DURACION_MOD","CONVEXIDAD","CAMBIO_SHOCK_REAL","T_CLASICO","T_NW","ALFA_ANUAL","T_ALFA_NW",
  "GARCH_ALFA","GARCH_BETA","QLIKE_HIST","QLIKE_EWMA","QLIKE_GARCH","MEJOR_MODELO")
res <- setNames(rep(NA_real_, length(METRICAS)), METRICAS)

# 1. Cartera del RUT (normaliza puntos, espacios y k minúscula)
norm_rut <- function(x) toupper(gsub("[ .]", "", trimws(x)))
carteras <- leer(file.path(datos, "carteras_E3.csv"), colClasses = "character")
names(carteras) <- tolower(names(carteras))
sel <- carteras[norm_rut(carteras$rut) == norm_rut(rut_in), ]
if (nrow(sel) == 0) stop("RUT no encontrado en carteras_E3.csv: ", rut_in)
W <- tapply(num(sel$peso), trimws(sel$id), sum)
W <- setNames(as.numeric(W), names(W))
cat(sprintf("Cartera %s: %d emisores, suma de pesos = %.6f\n", rut_in, length(W), sum(W)))
write.csv(data.frame(id = names(W), peso = W), file.path(salida, "cartera.csv"), row.names = FALSE)

# 2. Datos crudos -> panel de retornos (lector del D4)
panel <- construir_panel(datos)
escribir_metricas(panel$cal, file.path(salida, "detalle_D4_calidad_datos.csv"))
cat(sprintf("Panel: %d días del fondo, %d retornos de emisores\n", length(panel$dias), nrow(panel$ret)))

# 3. Piezas: si una falla, sus métricas quedan NA y las demás se escriben igual
correr <- function(nombre, fun) {
  out <- tryCatch(fun(datos, W, panel, salida),
                  error = function(e) { message("[ERROR ", nombre, "] ", conditionMessage(e)); NULL })
  if (!is.null(out)) {
    comun <- intersect(names(out), METRICAS)
    res[comun] <<- vapply(out[comun], function(x) as.numeric(x)[1], 0)
    cat(sprintf("%s listo (%.0f s)\n", nombre, as.numeric(difftime(Sys.time(), t_ini, units = "secs"))))
  }
}
correr("D4 riesgo", pieza_D4)
correr("D5 cobertura y tasas", pieza_D5)
correr("D6 habilidad y volatilidad", pieza_D6)

escribir_metricas(as.list(res), file.path(salida, "resultados_E3.csv"))
cat("Escrito:", file.path(salida, "resultados_E3.csv"), "\n")
if (anyNA(res)) { message("Métricas sin calcular: ", paste(names(res)[is.na(res)], collapse = ", ")); quit(status = 1) }
