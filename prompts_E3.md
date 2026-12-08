# Prompts principales del E3 y qué verifiqué de cada respuesta

Herramienta de IA: Claude (Claude Code), 7 de diciembre de 2026.

| # | Prompt (resumen fiel) | Qué produjo la IA | Qué verifiqué y cómo |
|---|---|---|---|
| 1 | "Planifica cómo afrontar este examen para tener todos los puntos" (con el enunciado E3) | Un plan por orden de puntaje: primero un esqueleto que siempre escribe las 30 métricas, después las cifras, la validación, el repositorio, el memo y el video | Lo contrasté con la tabla de evaluación del enunciado (Corre 10, Cifras 10, Memo 5, Video 5, Repo 5) |
| 2 | "Ahí está todo y en R": integrar mis `desafio4.R`, `desafio5.R` y `desafio6.R` en `herramienta_E3.R <datos> <RUT> <salida>` | Un lector común (`R/00_lector.R`) que separa el retorno de precio y el de dividendo, y tres módulos por pieza | Corrí mis tres scripts originales **sin cambios** sobre la base E3 con la misma cartera y comparé las 91 métricas: diferencia relativa máxima de 4e-15 |
| 3 | Revisar las trampas de la base nueva (tasas, T-bill, eventos) | Una lista de trampas: nota "continuas" contra la columna `convencion`, tasas en %, filas stale y versiones, T-bill en MM/DD/AAAA con "." | Abrí `tasas_mercado.csv` y `tbill_3m.csv` y revisé los indicadores de calidad (`detalle_D5_calidad_tasas.csv`: 3 versiones antiguas, 3 stale, 9 tasas en %; `detalle_D6_calidad.csv`: 148 faltantes) |
| 4 | Verificar Newey–West | Una comparación con `sandwich::NeweyWest(lag = L, prewhite = FALSE, adjust = FALSE)` | El t de la media y el t del alfa coinciden con mi implementación |
| 5 | Redactar el LEEME y un borrador del memo con mis cifras | `LEEME.md` y `memo_E3.pdf` | Revisé que cada cifra del memo coincida con `salida_E3/resultados_E3.csv` y los `detalle_*`; las recomendaciones las revisé y ajusté yo |

## Errores o riesgos que encontré en lo que propuso la IA

- **Formato de los números:** la primera versión del formateador redondeaba a entero cualquier valor a menos de 1e-12 de un entero. Una cifra muy pequeña (por ejemplo la paridad, ≈ 1e-14) se habría escrito como 0. Lo corregí para que solo se escriban como enteros los valores que son exactamente enteros.
- **Riesgo de reescribir en vez de reutilizar:** reescribir las piezas podía cambiar las cifras sin que se notara. Por eso exigí comparar contra mis scripts originales, y no solo pasar `probar_mi_E3.R`, que no garantiza que las cifras estén bien.
- *(Completar con el error que cuento en el video, en mis palabras.)*

## Prompts de los desafíos D4–D6

La lógica de cada pieza viene de mis entregas del D4, D5 y D6; sus prompts y verificaciones están en las bitácoras de esos desafíos (`bitacora_D5.csv`, `bitacora_D6.csv`).
