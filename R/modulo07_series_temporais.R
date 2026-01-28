# ============================================================================
# MÓDULO 07: ANÁLISE DE SÉRIES TEMPORAIS
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_07 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "forecast", "tseries", "zoo")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 07 carregadas")
}

criar_serie_anual <- function(dados) {
  serie <- dados %>%
    group_by(ano) %>%
    summarise(casos = sum(casos), .groups = "drop") %>%
    complete(ano = seq(min(ano), max(ano)), fill = list(casos = 0)) %>%
    arrange(ano)
  ts_casos <- ts(serie$casos, start = min(serie$ano), frequency = 1)
  return(list(dados = serie, ts = ts_casos))
}

teste_estacionariedade <- function(serie_ts) {
  teste_adf <- adf.test(serie_ts, alternative = "stationary")
  return(list(estatistica = teste_adf$statistic, p_valor = teste_adf$p.value,
              estacionaria = teste_adf$p.value < 0.05))
}

ajustar_arima <- function(serie_ts) {
  modelo <- auto.arima(serie_ts, seasonal = FALSE, stepwise = FALSE, trace = FALSE)
  return(list(modelo = modelo, ordem = arimaorder(modelo), aic = AIC(modelo)))
}

prever_arima <- function(modelo_arima, h = 5) {
  forecast(modelo_arima$modelo, h = h, level = c(80, 95))
}

grafico_previsao <- function(previsao, titulo = "Previsão ARIMA - Vírus Nipah") {
  autoplot(previsao) +
    labs(title = titulo, x = "Ano", y = "Casos") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

executar_modulo_07 <- function(dados = NULL) {
  cat("\n", strrep("=", 70), "\nMÓDULO 07: SÉRIES TEMPORAIS\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_07()
  
  if (is.null(dados)) {
    if (file.exists("resultados/dados_processados.rds")) {
      resultado <- readRDS("resultados/dados_processados.rds")
      dados <- resultado$dados
    } else {
      source("R/modulo01_carregamento_dados.R")
      resultado <- executar_modulo_01()
      dados <- resultado$dados
    }
  }
  
  serie <- criar_serie_anual(dados)
  teste_adf <- teste_estacionariedade(serie$ts)
  modelo_arima <- ajustar_arima(serie$ts)
  previsao <- prever_arima(modelo_arima, h = 5)
  
  g <- grafico_previsao(previsao)
  ggsave("graficos/18_previsao_arima.png", g, width = 10, height = 7, dpi = 300)
  
  cat("Modelo ARIMA ordem:", modelo_arima$ordem, "\n")
  cat("AIC:", round(modelo_arima$aic, 2), "\n")
  
  saveRDS(list(serie = serie, modelo = modelo_arima, previsao = previsao),
          "resultados/series_temporais.rds")
  message("\n✓ Módulo 07 concluído!")
  return(list(serie = serie, modelo = modelo_arima, previsao = previsao))
}

if (sys.nframe() == 0) executar_modulo_07()
