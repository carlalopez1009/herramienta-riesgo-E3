# Herramienta de riesgo de una cartera (FIN443 · Examen E3, Parte B)

**Autora:** Carla López · Magíster en Finanzas UAI 2026

Un solo comando lee las bases crudas de un mercado (precios de Santiago y Nueva York, tipo de cambio,
eventos corporativos, salidas de bolsa, tasas, bonos y T-bill), arma la cartera de un RUT y entrega en
un archivo las 30 cifras con que el comité de inversiones decide sobre esa cartera.

## 1. Qué preguntas responde

| Pieza | Pregunta | Métricas principales |
|---|---|---|
| D4 · Riesgo | ¿Cuánto puede perder la cartera en un día? ¿Qué modelo de VaR pasa el backtest? | `VAR_HIST`, `ES_HIST`, `VAR_NORMAL`, `ES_NORMAL`, `BT_INCUMPL_HIST`, `KUPIEC_PVALOR`, `CHRIST_PVALOR_CC`, `BETA_MERCADO` |
| D5 · Cobertura y tasas | ¿Cuánto cuesta proteger la cartera con una *put* o un *collar*? ¿Cuánto pierden los bonos si las tasas suben? | `R_T`, `Q_DIVIDENDOS`, `SIGMA_HIST`, `BS_PUT`, `PUT_DELTA`, `COLLAR_K_CALL`, `VALOR_BONOS`, `DURACION_MOD`, `CONVEXIDAD`, `CAMBIO_SHOCK_REAL` |
| D6 · Habilidad | ¿El retorno sobre la tasa libre y el alfa son habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor fuera de muestra? | `T_CLASICO`, `T_NW`, `ALFA_ANUAL`, `T_ALFA_NW`, `GARCH_ALFA`, `GARCH_BETA`, `QLIKE_*`, `MEJOR_MODELO` |

El recorrido es: **datos crudos → retornos diarios en USD → riesgo y backtest → cobertura y tasas → habilidad o suerte.**

## 2. Instalación

- **R ≥ 4.2** (probada con R 4.6.2 en Windows 11). Si `Rscript` no está en el PATH, use la ruta completa,
  por ejemplo `"C:\Program Files\R\R-4.6.2\bin\Rscript.exe"`.
- Paquete recomendado: **data.table** (lee los precios en segundos). Sin él la herramienta igual corre con
  R base, pero más lento.
- Solo para `verificar_E3.R`: **sandwich** (compara Newey–West).

```r
install.packages(c("data.table", "sandwich"))
```

## 3. Comando exacto

Desde la carpeta del repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo (los datos en la carpeta hermana `base_E3`, salida en `salida`):

```
Rscript herramienta_E3.R ../base_E3 21656597-5 salida
```

- Funciona con **cualquier RUT** de `carteras_E3.csv` (acepta el RUT con o sin puntos). Si el RUT no está, se detiene con un mensaje.
- Crea la carpeta de salida si no existe. No usa rutas fijas, no usa `setwd()` y **no escribe en la carpeta de datos**.
- Tiempo: unos **20 segundos** con la base del examen (límite del enunciado: 30 minutos).

## 4. Dónde poner los datos

En una carpeta cualquiera (la que se pasa como `<carpeta_datos>`), con estos 13 archivos tal como los entrega el proveedor:

```
maestro_emisores.csv  precios_SCL.csv  precios_NYC.csv  tipo_cambio.csv  eventos_corporativos.csv
salidas_de_bolsa.csv  parametros_riesgo.csv                                                 (D4)
tasas_mercado.csv  bonos_fondo.csv  parametros_D5.csv                                       (D5)
tbill_3m.csv  parametros_D6.csv                                                             (D6)
carteras_E3.csv  (rut,id,peso)
```

Los datos del curso **no** están en este repositorio (ver `.gitignore`).

## 5. Qué archivos produce (en `<carpeta_salida>`)

| Archivo | Contenido |
|---|---|
| **`resultados_E3.csv`** | `metrica,valor`: las 30 métricas del examen, en el orden de `metricas_E3.csv`, con punto decimal y en fracciones |
| `cartera_usada.csv` | los emisores y pesos del RUT pedido |
| `serie_cartera.csv` | por día del fondo: retorno total, retorno de precio, parte de dividendos y mercado equiponderado |
| `d4_riesgo.csv`, `d4_backtest.csv`, `d4_calidad_datos.csv` | salida completa del D4 (34 métricas, backtest diario de 5 modelos, 9 indicadores de calidad) |
| `d5_resultados.csv`, `d5_calidad_tasas.csv`, `d5_curva.csv` | salida completa del D5 (35 métricas, 11 indicadores, curva ajustada vs. observada) |
| `d6_resultados.csv`, `d6_calidad.csv`, `d6_fuera_de_muestra.csv` | salida completa del D6 (25 métricas, 4 indicadores, pronósticos diarios fuera de muestra) |
| `fig_backtest_var.png`, `fig_volatilidad_oos.png` | figuras del backtest del VaR y de los pronósticos de volatilidad |

## 6. Cómo funciona (reglas de los enunciados D4, D5 y D6)

1. **Lector del D4 (una sola vez):** días del fondo = todas las fechas de ambas bolsas; por (fecha, ticker) vale la
   versión más alta; ticker → emisor según la vigencia del maestro (los tickers cambian); se descartan las filas
   posteriores a la salida de bolsa y el `retorno_final` entra el día hábil siguiente; tipo de cambio = último
   disponible; splits y dividendos el día del evento; retorno total en USD
   `((P·k + D)/X_t) / (P_{t-1}/X_{t-1}) − 1`; cartera = Σ wᵢ rᵢ (un emisor sin retorno ese día aporta 0); mercado =
   promedio simple de todos los emisores.
2. **D4:** VaR y ES histórico y normal; backtest rodante (ventana de `parametros_riesgo.csv`) de VaR histórico,
   normal, RiskMetrics, GARCH con parámetros dados y FHS; Kupiec y Christoffersen; beta contra el mercado.
3. **D5:** curva Nelson–Siegel–Svensson por grilla de τ y MCO, con las cotizaciones válidas (versión más alta,
   estado `ok`, escala % o fracción y convención de cada fila); retornos **de precio** hasta la fecha de valoración;
   q, σ histórica, EWMA y GARCH del horizonte; *put* Black–Scholes–Merton, binomial CRR y Monte Carlo antitético;
   griegas; *collar* de costo cero; bonos vigentes con duración, convexidad, DV01 y shock de tasas.
4. **D6:** T-bill con fechas MM/DD/AAAA y "." = sin dato (última cotización válida); t clásico y Newey–West
   (Bartlett, L = ⌊4(n/100)^{2/9}⌋); regresión contra el mercado con errores NW; GARCH(1,1) por grilla de
   log-verosimilitud; validación fuera de muestra con QLIKE (pronósticos solo con información hasta t−1) y Kupiec.

El código de cada pieza es el de mis desafíos (`desafio4.R`, `desafio5.R`, `desafio6.R`), reorganizado en
funciones `leer_panel()`, `pieza_D4()`, `pieza_D5()` y `pieza_D6()`. No usé la pauta publicada.

## 7. Cómo la verifiqué

1. **Contrato:** `probar_mi_E3.R` del profesor pasa las 15 pruebas con mi RUT y con otro RUT (≈ 18 s cada uno).
2. **Igual a mis desafíos:** corrí mis `desafio4.R`, `desafio5.R` y `desafio6.R` originales sobre la base del
   examen con mi cartera: sus 31 + 35 + 25 métricas y los 24 indicadores de calidad coinciden con diferencia relativa 0.
3. **Verificación independiente:** `Rscript verificar_E3.R ../base_E3 salida` rehace el lector del D4 por otro
   camino (joins de data.table: *non-equi join* para ticker → emisor y *rolling join* para el tipo de cambio) y
   compara las series diarias (diferencia máxima 1e-16); recalcula las métricas del D4; revisa paridad put-call,
   binomial y Monte Carlo contra Black–Scholes, DV01 = D·V·1 pb; compara Newey–West con
   `sandwich::NeweyWest(prewhite = FALSE, adjust = FALSE)` y con L = 0 contra el t clásico; recalcula la
   log-verosimilitud del GARCH con `dnorm` y la QLIKE. Las 18 pruebas pasan.
4. **Cualquier cartera:** la ejecuté con los 60 RUT de `carteras_E3.csv` (todas terminan sin error, con 30 valores
   finitos y cifras distintas por cartera) y con el RUT escrito con puntos.

## 8. Limitaciones

- Sigue las reglas del D4: **pesos fijos** (rebalanceo diario implícito) y un emisor que sale de bolsa aporta 0
  después de su retorno final, así que ese peso queda "muerto" y baja la volatilidad medida.
- Supone que los archivos llegan con los nombres y columnas de los desafíos (lee por nombre de columna o por
  posición, detecta `;`/`,`, coma decimal y varios formatos de fecha, pero no adivina columnas nuevas).
- La escala de cada tasa (% o fracción) se decide con una regla: la lectura más cercana al nivel típico de la curva.
  Una curva con tasas muy cercanas a 0 podría confundirla.
- La convención de las tasas se toma de la columna `convencion` (la nota del proveedor que dice "todas continuas"
  contradice esa columna y se ignora).
- Monte Carlo usa el generador de R: en Python, con la misma semilla, el precio cambia dentro de su error estándar.
- El GARCH se estima en una grilla (α de 0,01 a 0,30; β de 0,50 a 0,98): si el óptimo cae en un borde, el valor
  reportado es el del borde, no el óptimo continuo.
- Opciones europeas con volatilidad constante (Black–Scholes); no hay costos de transacción.

## 9. Qué partes hice con IA

Usé un asistente de IA (Claude) para: unir mis tres programas en un solo script con argumentos, escribir el
lector independiente de `verificar_E3.R`, redactar este LEEME y dar formato al memo. Revisé cada parte y la
validé con las pruebas de la sección 7. Los prompts y lo que verifiqué de cada respuesta están en
[`prompts_E3.md`](prompts_E3.md). Las reglas de cada pieza vienen de mis desafíos, que había verificado antes.

## 10. Archivos del repositorio

```
herramienta_E3.R   la herramienta (un solo comando)
verificar_E3.R     verificaciones independientes
LEEME.md           este archivo
prompts_E3.md      prompts de IA y verificaciones
.gitignore         excluye los datos del curso y las salidas
```
