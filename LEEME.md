# Herramienta de riesgo FIN443 – E3 Parte B

**Autor:** Nicolás Lama · RUT 21220041-7 · Programación en Finanzas (FIN443), Magíster en Finanzas UAI, 2026

Une en **un solo comando** las piezas de los desafíos 4, 5 y 6: lee los datos crudos de dos bolsas, arma los retornos de una cartera y responde cuatro preguntas para un comité de inversiones.

## Qué preguntas responde

1. **¿Cuánto puede perder la cartera en un día?** VaR y ES histórico y normal, backtest del VaR histórico con Kupiec y Christoffersen, beta contra el mercado (D4). Además compara en el backtest los VaR histórico, normal, RiskMetrics, GARCH y FHS.
2. **¿Conviene cubrirla y cuánto riesgo de tasas tienen los bonos?** Curva Nelson–Siegel–Svensson, put protectora con Black–Scholes y su delta, collar de costo cero, y valor, duración, convexidad y shock de +100 pb de la cartera de bonos (D5).
3. **¿El retorno es habilidad o suerte?** Exceso de retorno y alfa con t clásico y de Newey–West (D6).
4. **¿Qué modelo de volatilidad pronostica mejor?** GARCH(1,1) estimado por grilla y comparación fuera de muestra (QLIKE) contra la histórica y EWMA (D6).

## Qué necesita

- **R** (4.0 o superior). Solo usa **R base**: no hay que instalar paquetes.
- Descargar R desde https://cran.r-project.org si no lo tiene. Comprobar con `Rscript --version`.

## Dónde poner los datos

Los datos **no** están en este repositorio. Descomprima `base_E3.zip` en una carpeta llamada `base_E3`, al lado de la carpeta del repositorio:

```
alguna_carpeta/
├── fin443-E3/          ← este repositorio (herramienta_E3.R)
└── base_E3/            ← los 13 archivos .csv de la base
```

La herramienta solo **lee** la carpeta de datos; nunca la modifica.

## Comando

Desde la carpeta del repositorio:

```
Rscript herramienta_E3.R ../base_E3 21220041-7 salida
```

Forma general: `Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>`. Funciona con **cualquier RUT** de `carteras_E3.csv` (toma la cartera de ese RUT). La carpeta de salida se crea si no existe. Tarda unos 5 segundos.

## Qué produce (en `<carpeta_salida>`)

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | Las 30 métricas del contrato (`metrica,valor`), en fracciones, en el orden de `metricas_E3.csv` |
| `backtest_modelos_VaR.csv` | Backtest de los 5 modelos de VaR: incumplimientos, esperados, Kupiec y Christoffersen |
| `cifras_memo.csv` | Cifras extra que usa el memo (VaR del día siguiente, costo de la put, semestres históricos, pérdida de los bonos en MM) |
| `retornos_cartera.csv` | Retorno diario total de la cartera y del índice de mercado |

## Recorrido

1. **Datos crudos → retornos (reglas del D4):** versión más alta de cada fila corregida; ticker → emisor según la vigencia del maestro; filas posteriores a la salida de bolsa descartadas y retorno final el primer día hábil siguiente; tipo de cambio con el último dato disponible; splits y dividendos; retorno total en USD. Índice de mercado = promedio simple de todos los emisores.
2. **Riesgo (D4):** VaR/ES histórico y normal; backtest con ventana rodante que usa solo días anteriores.
3. **Cobertura y tasas (D5):** curva NSS (salta la nota falsa del proveedor, versión más alta, solo filas `ok`, escala %/fracción, plazos en días/meses/años, convención → continua); σ y q solo con datos hasta la fecha de valoración; σ GARCH promedio del horizonte; bonos vigentes descontados con la curva.
4. **Habilidad y volatilidad (D6):** T-bill con fechas mm/dd/aaaa, "." como dato faltante y arrastre de la última cotización; Newey–West con pesos de Bartlett y L = ⌊4(n/100)^(2/9)⌋; GARCH con varianza objetivo y grilla; pronósticos fuera de muestra con parámetros fijos.

## Cómo la verifiqué

- `probar_mi_E3.R` del curso: las 15 pruebas en **[OK]**, en 4 segundos.
- **D4 y D5 (20 métricas):** comparé contra las pautas comentadas publicadas del D4 y D5, con mi RUT y con 4 RUT elegidos al azar: diferencias relativas menores a 10⁻¹³. Las pautas solo se usaron para verificar; la herramienta no las llama.
- **Backtest de los 5 modelos (cifras del memo):** coinciden con la pauta del D4.
- **D6 (10 métricas):** implementación independiente en Python (statsmodels, HAC con `use_correction=False`) con los mismos 5 RUT: mismas cifras.
- Propiedades: ES ≥ VaR, delta de la put entre −1 y 0, strike del collar sobre S₀, α + β < 1, MEJOR_MODELO = menor QLIKE.

## Limitaciones

- Todos los modelos de volatilidad y el VaR normal suponen **normalidad**; la cartera tiene colas gruesas y saltos (quiebras).
- El GARCH se estima con una **grilla** (α de 0,01 a 0,30; β de 0,50 a 0,98): si el óptimo cae en el borde, el verdadero máximo está fuera.
- Black–Scholes supone σ constante; el precio de la put es teórico (no hay opciones listadas sobre esta cartera).
- El shock de tasas es paralelo; no mide cambios de pendiente.
- Un día sin precio de un emisor vale 0 (feriados distintos en Santiago y Nueva York).

## Uso de IA

El código se armó con **Claude (Anthropic)** a partir de **mis propios programas del D4, D5 y D6** (mismo lector de datos y mismas funciones), unidos en un solo archivo con argumentos de línea de comandos. También con IA: el bloque de cifras del memo, la verificación en Python y este LEEME. Los prompts y lo que verifiqué de cada respuesta están en `prompts_E3.md`.
