# ============================================================
# TFG ADE
# Comparación del riesgo y la rentabilidad entre
# criptomonedas y activos financieros tradicionales
# ============================================================

# ============================================================
# 1. INSTALACIÓN Y CARGA DE LIBRERÍAS
# ============================================================

install.packages(c(
  "quantmod",
  "PerformanceAnalytics",
  "tidyverse",
  "xts",
  "moments",
  "corrplot"
))

library(quantmod)
library(PerformanceAnalytics)
library(tidyverse)
library(xts)
library(moments)
library(corrplot)

# ============================================================
# 2. DEFINICIÓN DE ACTIVOS Y PERIODO
# ============================================================

# BTC-USD  -> Bitcoin
# ETH-USD  -> Ethereum
# ^GSPC    -> S&P 500
# ^IXIC    -> NASDAQ
# GC=F     -> Oro
# TLT      -> Bonos USA

activos <- c(
  "BTC-USD",
  "ETH-USD",
  "^GSPC",
  "^IXIC",
  "GC=F",
  "TLT"
)

fecha_inicio <- "2018-01-01"
fecha_fin <- "2025-01-01"

# ============================================================
# 3. DESCARGA DE DATOS
# ============================================================

datos_lista <- lapply(activos, function(simbolo) {
  
  getSymbols(
    simbolo,
    src = "yahoo",
    from = fecha_inicio,
    to = fecha_fin,
    auto.assign = FALSE
  )
  
})

# ============================================================
# 4. PREPARACIÓN Y LIMPIEZA DE DATOS
# ============================================================

# Extracción de precios de cierre

precios <- do.call(
  merge,
  lapply(datos_lista, Cl)
)

# Renombrado de columnas

colnames(precios) <- c(
  "BTC",
  "ETH",
  "SP500",
  "NASDAQ",
  "ORO",
  "BONOS"
)

# Eliminación de valores ausentes
# para trabajar con fechas comunes

precios <- na.omit(precios)

# ============================================================
# 5. NORMALIZACIÓN DE PRECIOS
# ============================================================

# Conversión a base 100
# para facilitar la comparación visual

precios_normalizados <- sweep(
  precios,
  2,
  as.numeric(precios[1, ]),
  FUN = "/"
) * 100

# ============================================================
# 6. CÁLCULO DE RENTABILIDADES
# ============================================================

# Rentabilidades logarítmicas
# para análisis financiero

rendimientos <- na.omit(
  Return.calculate(
    precios,
    method = "log"
  )
)

# Rentabilidades simples
# utilizadas en gráficos y carteras

rendimientos_simple <- na.omit(
  Return.calculate(
    precios,
    method = "discrete"
  )
)

# ============================================================
# 7. RENTABILIDAD Y VOLATILIDAD
# ============================================================

# ============================================================
# 7.1 CAGR
# ============================================================

fecha_inicial <- index(precios)[1]

fecha_final <- index(precios)[nrow(precios)]

num_anios <- as.numeric(
  difftime(
    fecha_final,
    fecha_inicial,
    units = "days"
  )
) / 365

precios_iniciales <- as.numeric(precios[1, ])

precios_finales <- as.numeric(
  precios[nrow(precios), ]
)

cagr <- (
  precios_finales /
    precios_iniciales
)^(1 / num_anios) - 1

# ============================================================
# 7.2 VOLATILIDAD ANUALIZADA
# ============================================================

volatilidad_anual <- StdDev.annualized(
  rendimientos
)

# ============================================================
# 8. RATIOS SHARPE Y SORTINO
# ============================================================

sharpe <- SharpeRatio.annualized(
  rendimientos,
  Rf = 0
)

sortino <- SortinoRatio(
  rendimientos,
  MAR = 0
)

# ============================================================
# 9. MÁXIMO DRAWDOWN
# ============================================================

max_drawdown <- maxDrawdown(
  rendimientos
)

# ============================================================
# 10. RIESGO EXTREMO
# ============================================================

# ============================================================
# 10.1 VALUE AT RISK
# ============================================================

var_95 <- VaR(
  rendimientos,
  p = 0.95,
  method = "historical"
)

# ============================================================
# 10.2 EXPECTED SHORTFALL
# ============================================================

es_95 <- ES(
  rendimientos,
  p = 0.95,
  method = "historical"
)

# ============================================================
# 11. BETA RESPECTO AL S&P 500
# ============================================================

beta_sp500 <- CAPM.beta(
  rendimientos,
  rendimientos[, "SP500"]
)

# ============================================================
# 12. MATRIZ DE CORRELACIÓN
# ============================================================

matriz_correlacion <- cor(
  rendimientos
)

# ============================================================
# 13. ANÁLISIS DESCRIPTIVO
# ============================================================

asimetria <- apply(
  rendimientos,
  2,
  moments::skewness
)

curtosis <- apply(
  rendimientos,
  2,
  moments::kurtosis
)

# ============================================================
# 14. TABLA RESUMEN FINAL
# ============================================================

tabla_resumen <- data.frame(
  
  Activo = colnames(rendimientos),
  
  CAGR =
    round(as.numeric(cagr), 4),
  
  Volatilidad_Anualizada =
    round(as.numeric(volatilidad_anual), 4),
  
  Sharpe =
    round(as.numeric(sharpe), 4),
  
  Sortino =
    round(as.numeric(sortino), 4),
  
  Max_Drawdown =
    round(as.numeric(max_drawdown), 4),
  
  VaR_95 =
    round(as.numeric(var_95), 4),
  
  ES_95 =
    round(as.numeric(es_95), 4),
  
  Beta_SP500 =
    round(as.numeric(beta_sp500), 4)
  
)

tabla_resumen

# ============================================================
# 15. TABLAS ESPECÍFICAS
# ============================================================

# ============================================================
# 15.1 RENTABILIDAD Y VOLATILIDAD
# ============================================================

tabla_riesgo_rentabilidad <- tabla_resumen[, c(
  "Activo",
  "CAGR",
  "Volatilidad_Anualizada"
)]

tabla_riesgo_rentabilidad

# ============================================================
# 15.2 RATIOS DE RIESGO
# ============================================================

tabla_ratios_riesgo <- tabla_resumen[, c(
  "Activo",
  "Sharpe",
  "Sortino"
)]

tabla_ratios_riesgo

# ============================================================
# 15.3 RIESGO EXTREMO
# ============================================================

tabla_riesgo_extremo <- tabla_resumen[, c(
  "Activo",
  "VaR_95",
  "ES_95"
)]

tabla_riesgo_extremo

# ============================================================
# 16. VISUALIZACIONES
# ============================================================

# ============================================================
# 16.1 EVOLUCIÓN NORMALIZADA
# ============================================================

chart.TimeSeries(
  precios_normalizados,
  legend.loc = "topleft",
  main = "Evolución normalizada de los activos (Base 100)"
)

title(
  xlab = "Fecha",
  ylab = "Valor normalizado (Base 100)"
)

# ============================================================
# 16.2 RENTABILIDAD ACUMULADA
# ============================================================

chart.CumReturns(
  rendimientos_simple,
  legend.loc = "topleft",
  main = "Rentabilidad acumulada"
)

title(
  xlab = "Fecha",
  ylab = "Rentabilidad acumulada"
)

# ============================================================
# 16.3 DRAWDOWNS
# ============================================================

chart.Drawdown(
  rendimientos,
  main = "Drawdowns de los activos"
)

title(
  xlab = "Fecha",
  ylab = "Drawdown"
)

# ============================================================
# 16.4 RELACIÓN RIESGO-RENTABILIDAD
# ============================================================

datos_scatter <- data.frame(
  
  Activo = colnames(rendimientos),
  
  Riesgo = as.numeric(volatilidad_anual),
  
  Rentabilidad = as.numeric(cagr)
  
)

ggplot(
  datos_scatter,
  aes(
    x = Riesgo,
    y = Rentabilidad,
    label = Activo
  )
) +
  
  geom_point(size = 4) +
  
  geom_text(
    nudge_y = 0.015,
    size = 4
  ) +
  
  labs(
    title = "Relación riesgo-rentabilidad",
    x = "Riesgo (Volatilidad anualizada)",
    y = "Rentabilidad anual compuesta (CAGR)"
  ) +
  
  theme_minimal()

# ============================================================
# 16.5 MATRIZ DE CORRELACIÓN
# ============================================================

corrplot(
  matriz_correlacion,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45
)

# ============================================================
# 17. SIMULACIÓN DE CARTERAS
# ============================================================

# ============================================================
# 17.1 CARTERA CONSERVADORA
# ============================================================

cartera_conservadora <-
  rendimientos_simple[, "BONOS"] * 0.50 +
  rendimientos_simple[, "ORO"] * 0.30 +
  rendimientos_simple[, "SP500"] * 0.20

# ============================================================
# 17.2 CARTERA TRADICIONAL
# ============================================================

cartera_tradicional <-
  rendimientos_simple[, "SP500"] * 0.60 +
  rendimientos_simple[, "NASDAQ"] * 0.40

# ============================================================
# 17.3 CARTERA CON CRIPTOMONEDAS
# ============================================================

cartera_cripto <-
  rendimientos_simple[, "SP500"] * 0.40 +
  rendimientos_simple[, "NASDAQ"] * 0.30 +
  rendimientos_simple[, "BTC"] * 0.20 +
  rendimientos_simple[, "ETH"] * 0.10

# ============================================================
# 17.4 UNIÓN DE CARTERAS
# ============================================================

carteras <- merge(
  cartera_conservadora,
  cartera_tradicional,
  cartera_cripto
)

colnames(carteras) <- c(
  "Conservadora",
  "Tradicional",
  "ConCriptomonedas"
)

# ============================================================
# 18. EVOLUCIÓN DE LAS CARTERAS
# ============================================================

chart.CumReturns(
  carteras,
  legend.loc = "topleft",
  main = "Evolución acumulada de las carteras"
)

title(
  xlab = "Fecha",
  ylab = "Rentabilidad acumulada"
)

# ============================================================
# 19. MÉTRICAS DE LAS CARTERAS
# ============================================================

fecha_inicial_carteras <- index(carteras)[1]

fecha_final_carteras <- index(carteras)[nrow(carteras)]

num_anios_carteras <- as.numeric(
  difftime(
    fecha_final_carteras,
    fecha_inicial_carteras,
    units = "days"
  )
) / 365

precios_iniciales_carteras <- as.numeric(
  cumprod(1 + carteras)[1, ]
)

precios_finales_carteras <- as.numeric(
  cumprod(1 + carteras)[nrow(carteras), ]
)

cagr_carteras <- (
  precios_finales_carteras /
    precios_iniciales_carteras
)^(1 / num_anios_carteras) - 1

# ============================================================
# 19.1 VOLATILIDAD
# ============================================================

volatilidad_carteras <- StdDev.annualized(
  carteras
)

# ============================================================
# 19.2 SHARPE
# ============================================================

sharpe_carteras <- SharpeRatio.annualized(
  carteras,
  Rf = 0
)

# ============================================================
# 19.3 DRAWDOWN
# ============================================================

drawdown_carteras <- maxDrawdown(
  carteras
)

# ============================================================
# 20. TABLA FINAL DE CARTERAS
# ============================================================

tabla_carteras <- data.frame(
  
  Cartera = colnames(carteras),
  
  CAGR =
    round(as.numeric(cagr_carteras), 4),
  
  Volatilidad =
    round(as.numeric(volatilidad_carteras), 4),
  
  Sharpe =
    round(as.numeric(sharpe_carteras), 4),
  
  Max_Drawdown =
    round(as.numeric(drawdown_carteras), 4)
  
)

tabla_carteras