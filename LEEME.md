# Herramienta de riesgo E3 – FIN443 (UAI, Magíster en Finanzas 2026)

Autor: Santiago Liu

Un solo comando lee las bases **crudas** de un mercado (dos bolsas, tipo de cambio, eventos corporativos, salidas de bolsa, curva del Tesoro, bonos, T-bill) y la cartera de un RUT, y entrega 30 métricas de riesgo en `resultados_E3.csv`.

## Qué preguntas responde

1. **¿Cuánto puede perder la cartera en un día?** VaR y ES históricos y normales, backtest rodante del VaR (incumplimientos, Kupiec y Christoffersen) y beta contra un índice equiponderado de todo el mercado. Es la pieza del Desafío 4.
2. **¿Conviene cubrirla y cuánto riesgo de tasas tiene la cartera de bonos?** Curva Nelson–Siegel–Svensson, put de Black–Scholes–Merton sobre la cuota (con σ GARCH del horizonte y q de dividendos), delta, collar de costo cero, y valor, duración modificada, convexidad y cambio real ante un alza paralela de tasas. Es la pieza del Desafío 5.
3. **¿El retorno es habilidad o suerte, y qué modelo de volatilidad pronostica mejor?** t clásico y Newey–West del exceso de retorno, alfa anual contra el mercado con su t de Newey–West, GARCH(1,1) estimado por grilla y QLIKE fuera de muestra de los modelos histórico, RiskMetrics y GARCH. Es la pieza del Desafío 6.

## Instalación

- R ≥ 4.1. Usa solo R base (`stats`), así que no hay que instalar paquetes.
- `Rscript` tiene que estar en el PATH. En Windows, si no lo está, agregue `C:\Program Files\R\R-4.x.x\bin` a la variable PATH (o use la ruta completa a `Rscript.exe`).

## Comando exacto

Desde la carpeta del repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo, con la base descomprimida en `base_E3/` junto al repositorio:

```
Rscript herramienta_E3.R base_E3 21669579-8 salida_E3
```

Tarda unos 20 segundos. El RUT se busca en `carteras_E3.csv` e ignora puntos, espacios y la k en minúscula.

## Dónde van los datos y qué produce

`<carpeta_datos>` es la carpeta con los 14 archivos de `base_E3.zip` descomprimidos, tal como vienen: `maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv`, `tbill_3m.csv`, `parametros_D6.csv`, `carteras_E3.csv`. La herramienta no escribe nada en esa carpeta.

En `<carpeta_salida>` (se crea si no existe) quedan:

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | Las 30 métricas (`metrica,valor`), en el orden de `metricas_E3.csv`, en fracciones |
| `cartera.csv` | Los 20 emisores y pesos del RUT |
| `detalle_D4_riesgo.csv`, `detalle_D4_backtest.csv`, `detalle_D4_calidad_datos.csv` | Las 31 métricas del D4, el backtest día a día y los indicadores de calidad de datos |
| `detalle_D5_resultados.csv`, `detalle_D5_calidad_tasas.csv` | Las 35 métricas del D5 y los indicadores de la curva |
| `detalle_D6_resultados.csv`, `detalle_D6_calidad.csv` | Las 25 métricas del D6 y los indicadores del T-bill |

## Estructura del código

```
herramienta_E3.R             orquesta: argumentos, cartera del RUT, piezas, escritura
R/00_lector.R                lector crudo común (reglas 1-8 del D4): panel de retornos de precio y de dividendo
R/10_riesgo_D4.R             VaR/ES, backtest, Kupiec, Christoffersen, beta
R/20_cobertura_tasas_D5.R    curva NSS, opciones, collar, bonos
R/30_habilidad_D6.R          T-bill, t clásico/Newey-West, alfa, GARCH por grilla, QLIKE
```

El panel se construye una sola vez. Cada pieza usa su propio archivo de parámetros y su propia muestra (`inicio`, `fecha_valoracion`, `fin_estimacion`). Si una pieza falla, sus métricas quedan en `NA`, las demás se escriben igual y el comando termina con código 1 para que el error se vea.

Trampas de datos que se manejan: filas corregidas (versión más alta), cambios de ticker con vigencia, splits y dividendos en un archivo aparte, filas posteriores a la salida de bolsa, días sin tipo de cambio, formatos chileno e internacional, tasas en % mezcladas con fracciones, convención de cada tasa (la nota del proveedor dice "continuas", pero la columna `convencion` manda), cotizaciones `stale`, bonos vencidos, fechas del T-bill en MM/DD/AAAA y "." como dato faltante.

## Cómo la verifiqué

1. **Contra mis programas de los desafíos.** Corrí `desafio4.R`, `desafio5.R` y `desafio6.R` sin cambios sobre la base del E3 con la misma cartera, y comparé las 91 métricas con los archivos `detalle_*` de la herramienta: la mayor diferencia relativa es 4e-15.
2. **Newey–West contra el paquete `sandwich`.** `NeweyWest(..., lag = L, prewhite = FALSE, adjust = FALSE)` da el mismo t de la media y el mismo t del alfa.
3. **`probar_mi_E3.R`.** Lo corrí desde una carpeta nueva con mi RUT y con otros dos (21477543-3 y 20298170-4): todas las pruebas dan OK y tarda unos 16 segundos.
4. **Coherencia interna.** La paridad put-call da ≈ 0; el binomial (500 pasos) y el Monte Carlo antitético coinciden con Black–Scholes (MC dentro de 4 errores estándar); la aproximación de duración + convexidad queda cerca del cambio real; MEJOR_MODELO es el de menor QLIKE.

## Limitaciones

- Los modelos de VaR suponen pesos fijos con rebalanceo diario y no consideran costos de transacción ni liquidez.
- El GARCH se estima por grilla (paso 0,01) con varianza objetivo fija; si el óptimo cae en un borde de la grilla (con mi cartera cae en α = 0,01 y β = 0,50), el verdadero máximo puede estar fuera de ella.
- La opción es europea sobre la cuota, con σ y r constantes (Black–Scholes); no incorpora la sonrisa de volatilidad ni el riesgo de contraparte.
- El riesgo de tasas considera solo desplazamientos paralelos de la curva NSS, no cambios de pendiente ni de curvatura.
- La detección de escala de tasas (% vs fracción) usa umbrales (0,2 y 30): una tasa de 20 % o más en fracción se leería mal.

## Qué partes hice con IA

Ver `prompts_E3.md`. En resumen: la lógica de cada pieza viene de mis entregas del D4, D5 y D6. Con IA (Claude) integré esos tres programas en una herramienta modular con un lector común y argumentos de línea de comandos, y redacté este LEEME. Verifiqué cada cifra contra mis programas originales, como se describe arriba.
