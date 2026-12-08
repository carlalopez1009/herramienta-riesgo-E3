# Prompts de IA y qué verifiqué (E3, Parte B)

Asistente usado: Claude (Anthropic). Las reglas de cada pieza vienen de mis desafíos 4, 5 y 6, que ya había
verificado; la IA se usó para integrarlos, para escribir verificaciones y para redactar. Todo lo que propuso lo
revisé con las pruebas de abajo antes de aceptarlo.

---

### Prompt 1 — Integrar los tres desafíos en una herramienta

> "Tengo tres programas en R que funcionan: desafio4.R (lector de datos crudos, VaR y backtest), desafio5.R
> (curva NSS, opciones y bonos) y desafio6.R (Newey–West, GARCH y validación fuera de muestra). Cada uno vuelve a
> leer los precios. Únelos en `herramienta_E3.R` que se ejecute con `Rscript herramienta_E3.R <carpeta_datos> <RUT>
> <carpeta_salida>`, tome la cartera del RUT desde carteras_E3.csv, lea las bases una sola vez y escriba
> resultados_E3.csv con las 30 métricas de metricas_E3.csv en ese orden. No cambies ninguna regla de cálculo y no
> uses rutas fijas."

**Qué verifiqué:**
- Que el D5 pueda usar el panel completo y no uno cortado en la fecha de valoración. La IA lo justificó así: el
  tipo de cambio es "el último disponible" y el retorno usa la fila anterior del mismo emisor, así que cortar
  después no cambia ningún retorno hasta esa fecha. No me bastó el argumento: corrí mi `desafio5.R` original
  (que sí corta) y las 35 métricas coinciden con diferencia relativa 0.
- Corrí también mis `desafio4.R` y `desafio6.R` originales con la base del examen y mi cartera: todas las métricas e
  indicadores son idénticos a las salidas completas de la herramienta (`d4_riesgo.csv`, `d6_resultados.csv`, etc.).
- **Error que encontré:** en `d6_resultados.csv` la métrica aparecía como `T_BETA_NW.em` en vez de `T_BETA_NW`. La
  versión de la IA dividía por `sqrt(diag(...))` de una matriz con nombres de columna (`""`, `"em"`) y R pegaba ese
  nombre. Lo detecté al comparar con mi `desafio6.R` (una métrica no cruzaba); se corrigió con `unname()`. En
  resultados_E3.csv no afectaba porque ahí las métricas se eligen por nombre, pero la salida completa quedaba mal.
- La carpeta de salida se crea si no existe y la herramienta se detiene si se le pasa la misma carpeta de datos
  como salida.

### Prompt 2 — Robustez del RUT y de los archivos

> "El profesor la va a correr con otro RUT y con datos que no he visto. ¿Qué puede fallar? Haz que acepte el RUT
> con o sin puntos y que dé un error claro si el RUT no existe o falta un archivo."

**Qué verifiqué:**
- Corrí la herramienta con los 60 RUT de carteras_E3.csv: todas terminan sin error, con 30 valores finitos y
  resultados distintos para cada cartera; con `21.656.597-5` el resultado es idéntico a `21656597-5`.
- Con un RUT inexistente se detiene con "El RUT ... no esta en carteras_E3.csv".
- Revisé a mano las trampas de esta base: tasas en % y en fracción, convenciones distintas y una nota del
  proveedor que dice "todas continuas" (falsa: la columna `convencion` manda), versiones repetidas de UST-15A,
  UST-91D y UST-182D, tres cotizaciones *stale*, un bono vencido (BF01), T-bill con fechas MM/DD/AAAA y 148 ".",
  24 emisores con cambio de ticker y 39 salidas de bolsa (dos de mi cartera quebraron).

### Prompt 3 — Verificación independiente

> "Escribe `verificar_E3.R` que rehaga el lector del D4 por otro camino (joins de data.table en vez de `match` y
> `findInterval`) y compare las series diarias con serie_cartera.csv; que recalcule el D4 y revise el D5 y el D6
> con paquetes o fórmulas cerradas."

**Qué verifiqué:**
- Que el lector independiente no copiara el código de la herramienta: usa *non-equi join* para la vigencia de los
  tickers y *rolling join* para el tipo de cambio. Las cuatro series (total, precio, dividendo, mercado) coinciden
  hasta 1e-16.
- Newey–West contra `sandwich::NeweyWest(lag = L, prewhite = FALSE, adjust = FALSE)`: coinciden. Revisé las
  opciones porque con los valores por defecto de sandwich (rezagos automáticos y preblanqueo) el t de la media da
  3,0084 en vez de 3,0114: no es un error de la herramienta, es otra definición. El enunciado del D6 pide Bartlett
  con L = ⌊4(n/100)^{2/9}⌋ = 7 y sin corrección por grados de libertad.
- Paridad put-call 1e-14, binomial a 0,0015 de BS, Monte Carlo a 1,1 errores estándar, DV01 = D·V·1 pb,
  log-verosimilitud del GARCH igual a la suma de `dnorm(log = TRUE)`, QLIKE recalculado.

### Prompt 4 — Probar el contrato

> "¿Cómo corro probar_mi_E3.R en Windows?"

**Qué verifiqué:** la IA propuso pasar el comando con la ruta completa entre comillas
(`"C:/Program Files/R/.../Rscript.exe" herramienta_E3.R`) y falló con código 127 (el `system()` de R en Windows no
lo interpretó). Funcionó agregando la carpeta `bin` de R al PATH y usando el comando tal como lo escribe el
LEEME (`Rscript herramienta_E3.R`). Resultado: 15/15 pruebas con mi RUT y con otro, ≈ 18 s.

### Prompt 5 — Memo y LEEME

> "Con estas cifras (pego resultados_E3.csv y las salidas completas), redacta un memo de una página para el comité
> que responda las cuatro preguntas del enunciado, y un LEEME con las secciones que pide el examen."

**Qué verifiqué:**
- Cada cifra del memo contra los CSV de salida (VaR, backtest, put, collar, bonos, t, QLIKE).
- Las cifras de contexto que agregué yo (retorno anual 16,2%, semestres sobre +7,58%, caída máxima −18,3%, peor día
  −4,2% el 01-04-2021 por la quiebra de EMI0635) las calculé desde `serie_cartera.csv`.
- La IA escribió primero que el VaR GARCH era "el único" que pasaba con holgura las dos pruebas; no es cierto
  (la FHS también pasa: p 0,93 y 0,83), así que lo cambié.
- Que el memo quede en una página (PDF generado con Edge).
