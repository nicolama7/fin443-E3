# Prompts principales – E3 Parte B (Nicolás Lama, RUT 21220041-7)

Herramienta usada: **Claude (Anthropic)**.

## 1. Armar la herramienta

**Prompt:** «Vamos con el examen [adjunto enunciado, base_E3.zip, metricas_E3.csv y probar_mi_E3.R]. Une mis programas del D4, D5 y D6 en una sola herramienta que corra con `Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>` y escriba las 30 métricas.»

**Qué verifiqué:**
- Que use la cartera del RUT dado (20 emisores, pesos suman 1) y no una fija.
- Que lea y escriba solo en las carpetas de los argumentos (sin rutas de mi computador).
- Que respete las reglas de cada desafío: D5 solo con datos hasta la fecha de valoración y con retornos de precio; D4 y D6 con el retorno total.
- Corrí `probar_mi_E3.R`: 15 de 15 en [OK].

## 2. Comprobar las cifras

La IA propuso, y yo revisé, una verificación en tres partes: comparar con las pautas publicadas del D4 y D5, rehacer el D6 en otro lenguaje y repetir todo con otros RUT.

**Qué verifiqué:**
- D4 y D5: mismas cifras que las pautas (diferencias < 10⁻¹³) con 5 RUT.
- D6: mismas cifras en Python (statsmodels) con los mismos 5 RUT.
- Regla de escala de las tasas: mi D5 usaba «mayor que 0,2 está en %» más una comparación con la mediana; en la herramienta quedó la regla «ninguna tasa del Tesoro supera 30 %». Revisé la base: la menor tasa en % es 4,29 y la mayor en fracción 0,059, así que ambas reglas dan lo mismo.

## 3. Cifras del memo

Para que cada número del memo salga del código (regla que uso desde el D5), la IA agregó un bloque que calcula el backtest de los 5 modelos de VaR, el costo y la pérdida máxima de la put, los semestres sobre el techo del collar y la pérdida de los bonos en MM.

**Qué verifiqué:**
- Que el bloque esté dentro de un `tryCatch`: si falla, el contrato igual se escribe.
- Incumplimientos y Kupiec de normal, RiskMetrics, GARCH y FHS iguales a la pauta del D4.
- Que cada número del memo esté en `cifras_memo.csv`, `backtest_modelos_VaR.csv` o `resultados_E3.csv`.

## 4. Errores de la IA que encontré en el curso (y que la herramienta corrige)

- **Fechas del T-bill (D6):** la IA leyó las fechas mm/dd/aaaa como dd/mm (el lector del D4). Lo detecté porque ninguna fecha tenía el primer campo mayor que 12 y sí el segundo. La herramienta decide el orden mes/día con los datos.
- **Memo del D5:** la IA escribió en el memo un rango de precio de la put (±25 %) que no salía del código; el código daba −27 % / +12 %. Desde entonces cada cifra del memo sale de una línea del programa.

## 5. LEEME y memo

La IA redactó el LEEME.md con los puntos del enunciado y el memo de una página con mis cifras.

**Qué verifiqué:** que el comando del LEEME funcione tal cual desde una carpeta limpia, y que las cifras del memo coincidan con los archivos de salida.
