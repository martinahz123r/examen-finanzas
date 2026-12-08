# Herramienta de riesgo de una cartera (FIN443 · Examen E3, Parte B)

**Autora:** Martina Hernández · RUT 21007567-4 · Programación en Finanzas (FIN443), UAI 2026

## Qué preguntas responde

Para cualquier cartera de `carteras_E3.csv` (identificada por RUT), a partir de los datos crudos de dos bolsas:

1. **¿Cuánto puede perder en un día?** VaR y ES histórico y normal, backtest con Kupiec y Christoffersen, y beta contra el mercado (pieza del D4).
2. **¿Conviene cubrirla y cuánto arriesgan los bonos?** Curva Nelson–Siegel–Svensson, put protectora (Black–Scholes), collar de costo cero, duración, convexidad y shock de +100 pb (pieza del D5).
3. **¿Habilidad o suerte? ¿Qué volatilidad pronostica mejor?** Exceso sobre la letra del Tesoro con t clásico y Newey–West, alfa de Jensen, GARCH(1,1) por máxima verosimilitud y QLIKE fuera de muestra (pieza del D6).

## Instalación

- R 4.3 o superior (probado con R 4.5.1 en macOS).
- Paquete `data.table`:

```r
install.packages("data.table")
```

## Cómo se ejecuta

Desde la carpeta del repositorio:

```bash
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo, con la base del examen descomprimida en `../base_E3`:

```bash
Rscript herramienta_E3.R ../base_E3 21007567-4 salida
```

El RUT se acepta con o sin puntos (`21.007.567-4` o `21007567-4`). Tarda unos 15 segundos.

También se puede abrir `herramienta_E3.R` en RStudio y apretar **Source**: sin argumentos, usa `../base_E3`, mi RUT y `salida/` junto al archivo.

## Datos y salidas

**`<carpeta_datos>`** debe tener los archivos de la base, con sus nombres originales:
`maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv`, `tbill_3m.csv`, `parametros_D6.csv` y `carteras_E3.csv`. Los datos del curso **no** están en este repositorio.

**`<carpeta_salida>`** (se crea si no existe):

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | Las 30 métricas del examen (`metrica,valor`), en fracción y con punto decimal |
| `detalle/riesgo.csv`, `detalle/backtest.csv`, `detalle/calidad_datos.csv` | Salida completa de la pieza del D4 |
| `detalle/resultados_D5.csv`, `detalle/calidad_tasas.csv` | Salida completa de la pieza del D5 |
| `detalle/resultados_D6.csv`, `detalle/calidad_D6.csv` | Salida completa de la pieza del D6 |
| `detalle/desafio4.log`, `desafio5.log`, `desafio6.log` | Registro paso a paso de cada pieza (cifras intermedias) |

## Cómo funciona

```
datos crudos → retornos de la cartera en USD → riesgo (D4) → cobertura y tasas (D5) → habilidad (D6)
```

1. `herramienta_E3.R` lee los argumentos, toma la cartera del RUT desde `carteras_E3.csv` y copia los datos a una carpeta temporal, junto con `cartera.csv`. **La carpeta de datos no se modifica.**
2. Ejecuta, sin cambios, mis programas de los desafíos (`piezas/desafio4.R`, `piezas/desafio5.R` y `piezas/desafio6.R`). Cada uno aplica las reglas de los datos de su enunciado: versión más alta de cada fila, ticker → id según la vigencia del maestro, salidas de bolsa con su retorno final, tipo de cambio con el último valor disponible, dividendos y splits, tasas con distintas convenciones, escalas y plazos, y la tasa libre de riesgo con fechas mm/dd/aaaa, “.” como faltante y valores en % anual.
3. Junta las 30 métricas en el orden de `metricas_E3.csv` y escribe `resultados_E3.csv`.

Todos los parámetros (α del VaR, ventanas, λ, fechas, strike, shock, etc.) se leen de `parametros_riesgo.csv`, `parametros_D5.csv` y `parametros_D6.csv`; no hay números fijos en el código.

## Cómo la verifiqué

- **Contrato:** `probar_mi_E3.R` da [OK] en sus 15 pruebas (13 segundos).
- **D4 y D5 contra las pautas comentadas publicadas:** con la base del examen y tres carteras (mi RUT, 21589005-8 y 21609086-1), las 31 métricas del D4 y las 35 del D5 coinciden con `pauta_desafio4_comentada.R` y `pauta_desafio5_comentada.R`. La diferencia relativa máxima es de 6·10⁻¹⁰ (la tolerancia del examen es de 10⁻⁴).
- **D6 con una implementación independiente:** escribí aparte el cálculo del exceso, Newey–West (L = ⌊4(n/100)^(2/9)⌋), la regresión con errores sándwich, la grilla del GARCH y el QLIKE, a partir de los retornos de la pauta del D4. Las 10 métricas del D6 coinciden con diferencias menores que 10⁻¹³, para dos carteras.
- **Otros RUT y repetibilidad:** corre con cualquier RUT del archivo, y dos ejecuciones dan exactamente el mismo archivo.
- **La carpeta de datos queda intacta:** tiene los mismos 13 archivos antes y después de ejecutar.

## Limitaciones

- La herramienta ejecuta tres programas separados y cada uno lee de nuevo los precios crudos. Funciona en segundos con esta base, pero con bases mucho más grandes convendría leerlos una sola vez.
- El GARCH se estima por grilla (α de 0,01 a 0,30; β de 0,50 a 0,98). Si el óptimo cae en el borde, como α = 0,01 en mi cartera, el verdadero máximo puede estar fuera de la grilla.
- Black–Scholes supone volatilidad y dividendos constantes y retornos lognormales; la put puede quedar subvaluada si las colas son más pesadas.
- El “mercado” es el índice equiponderado de todos los emisores del panel, no un índice oficial; la beta y el alfa dependen de esa elección.
- Los retornos en USD usan el tipo de cambio del archivo; no se corrigen saltos cambiarios extremos.

## Uso de IA

Usé Claude (Anthropic) como asistente. Los prompts principales y lo que verifiqué de cada respuesta están en `prompts_E3.md`. En resumen:

- **Piezas de los desafíos (`piezas/`):** son mis programas de los desafíos 4, 5 y 6, sin cambios. No usé las pautas comentadas como código de la herramienta; solo para verificar las cifras.
- **Hecho con IA:** el programa que une las piezas (`herramienta_E3.R`), el script de verificación independiente del D6 y un primer borrador de este LEEME y del memo. Revisé y ajusté el resultado.
