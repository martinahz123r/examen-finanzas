# Prompts principales y verificaciones (E3, Parte B)

Asistente: Claude (Anthropic), en la app de escritorio con acceso a mis carpetas del curso.
Martina Hernández · RUT 21007567-4

---

### 1. “Lee la carpeta examen final prep en Documentos”

**Qué hizo la IA:** leyó el enunciado de la Parte B, `metricas_E3.csv`, `probar_mi_E3.R` y el contenido de `base_E3.zip`, y resumió el contrato (comando, 30 métricas, carpeta de salida, entregables).

**Qué verifiqué:** comparé su resumen con el enunciado en PDF: el comando, las 30 métricas en orden, la tolerancia de 0,01%, que la herramienta no puede modificar la carpeta de datos y el límite de 30 minutos. También comprobé que mi RUT aparece en `carteras_E3.csv` con 20 emisores.

### 2. “Hazlo” (armar la herramienta reutilizando mis desafíos 4, 5 y 6)

**Qué hizo la IA:**
- Revisó que mis programas del D4, D5 y D6 leen todos los parámetros desde los archivos (no tienen 0,99, 250 ni 0,94 fijos en el código), porque la base del examen usa otros: VaR al 97,5%, ventana de 300 días y λ = 0,90 en el D6.
- Los corrió sin cambios sobre la base del examen con mi cartera.
- Escribió `herramienta_E3.R`, que copia los datos a una carpeta temporal, crea `cartera.csv` con el RUT pedido, ejecuta las tres piezas y junta las 30 métricas.

**Qué verifiqué:**
- Que la herramienta **no toca la carpeta de datos**: la carpeta `base_E3` tiene los mismos 13 archivos antes y después.
- Que el RUT funciona con y sin puntos, y que un RUT inexistente da un error claro.
- Que las 30 métricas salen con los nombres y en el orden de `metricas_E3.csv`.

### 3. “Verifica las cifras contra las pautas comentadas y con otro RUT”

**Qué hizo la IA:** ejecutó `pauta_desafio4_comentada.R` y `pauta_desafio5_comentada.R` sobre la base del examen con tres carteras (la mía, 21589005-8 y 21609086-1) y comparó métrica por métrica. Para el D6, que no tiene pauta publicada, escribió un cálculo independiente (`verificacion/verificar_D6.R`).

**Qué verifiqué:**
- D4 y D5: diferencia relativa máxima de 6·10⁻¹⁰ en las 20 métricas del examen (la única diferencia mayor fue PARIDAD, que vale prácticamente 0 en ambos y no se evalúa).
- D6: las 10 métricas coinciden con diferencias menores que 10⁻¹³ en dos carteras.
- Revisé a mano que el cálculo independiente usa las reglas del D6 que estudié: L = ⌊4(n/100)^(2/9)⌋, pesos de Bartlett, ω = (1 − α − β)·s₀, grilla α 0,01–0,30 y β 0,50–0,98 con α + β < 0,995, y el pronóstico de la histórica con los 300 días anteriores a t (sin incluir t).
- Al correr la pauta del D4 sobre la base original del desafío, BETA_MERCADO difería de la mía en la sexta cifra significativa (0,8911027 frente a 0,8911016). Es una diferencia relativa de 10⁻⁶, dentro de la tolerancia, y con la base del examen las dos coinciden.

### 4. “Corre probar_mi_E3.R”

**Qué verifiqué:** las 15 pruebas dan [OK]; tarda 13 segundos. Lo ejecuté también desde otra carpeta, con rutas absolutas, y con otros dos RUT.

### 5. “Redacta el LEEME, el memo y este archivo”

**Qué hizo la IA:** un borrador del LEEME y del memo con las cifras de `salida/detalle/`.

**Qué verifiqué:** cada cifra del memo contra `resultados_E3.csv` y los archivos de `detalle/`, y las decisiones contra lo que hice en los memos del D4, D5 y D6.

---

## Error que encontré en lo que propuso la IA

**La herramienta no corría con el botón Source de RStudio.** La IA me indicó que ejecutara la herramienta con `source("herramienta_E3.R")`. Al hacerlo, RStudio daba:

```
Error: Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

**Por qué pasaba:** el programa lee sus tres datos (carpeta de datos, RUT y carpeta de salida) con `commandArgs()`, que solo trae algo cuando se ejecuta desde la Terminal con `Rscript`. Con Source no recibe argumentos, así que se detenía en la primera validación. Además, sin `Rscript` tampoco sabía en qué carpeta estaba, y no encontraba `piezas/`.

**Cómo lo arreglé:** le pedí a la IA que lo corrigiera sin cambiar el comando oficial. Ahora, si el programa se ejecuta en RStudio sin argumentos, usa la base del examen que está junto al repositorio (`../base_E3`), mi RUT y la carpeta `salida/`. También busca su propia carpeta en la variable `ofile` que crea `source()`.

**Qué verifiqué:**
- Con Source, el `resultados_E3.csv` que obtengo es idéntico al que se genera con `Rscript`.
- El comando del LEEME funciona igual que antes.
- `probar_mi_E3.R` sigue dando 15/15 [OK].
