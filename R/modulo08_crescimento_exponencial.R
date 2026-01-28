# ============================================================================
# MÓDULO 08: MODELAGEM DE CRESCIMENTO EXPONENCIAL
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_08 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "minpack.lm")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 08 carregadas")
}

# Modelo exponencial: N(t) = N0 * exp(r * t)
modelo_exponencial <- function(t, N0, r) { N0 * exp(r * t) }

# Modelo logístico: N(t) = K / (1 + ((K-N0)/N0) * exp(-r*t))
modelo_logistico <- function(t, N0, r, K) {
  K / (1 + ((K - N0) / N0) * exp(-r * t))
}

ajustar_exponencial <- function(dados_serie) {
  df <- dados_serie %>%
    mutate(t = row_number()) %>%
    filter(casos > 0)
  
  modelo <- nls(casos ~ N0 * exp(r * t), data = df,
                start = list(N0 = df$casos[1], r = 0.1),
                control = nls.control(maxiter = 100, warnOnly = TRUE))
  
  params <- coef(modelo)
  tempo_duplicacao <- log(2) / params["r"]
  
  return(list(modelo = modelo, N0 = params["N0"], r = params["r"],
              tempo_duplicacao = tempo_duplicacao))
}

ajustar_logistico <- function(dados_serie, K_inicial = 800) {
  df <- dados_serie %>%
    mutate(t = row_number()) %>%
    filter(casos > 0)
  
  modelo <- nlsLM(casos ~ K / (1 + ((K - N0) / N0) * exp(-r * t)),
                  data = df,
                  start = list(N0 = df$casos[1], r = 0.1, K = K_inicial),
                  control = nls.lm.control(maxiter = 200))
  
  params <- coef(modelo)
  return(list(modelo = modelo, N0 = params["N0"], r = params["r"],
              K = params["K"]))
}

grafico_crescimento <- function(dados_serie, modelo_exp, modelo_log) {
  df <- dados_serie %>% mutate(t = row_number())
  t_pred <- seq(1, nrow(df) + 10, by = 0.5)
  
  pred_exp <- modelo_exponencial(t_pred, modelo_exp$N0, modelo_exp$r)
  pred_log <- modelo_logistico(t_pred, modelo_log$N0, modelo_log$r, modelo_log$K)
  
  df_pred <- data.frame(t = t_pred, exponencial = pred_exp, logistico = pred_log) %>%
    pivot_longer(cols = c(exponencial, logistico), names_to = "modelo", values_to = "casos")
  
  ggplot() +
    geom_point(data = df, aes(x = t, y = casos), size = 3, color = "#2C3E50") +
    geom_line(data = df_pred, aes(x = t, y = casos, color = modelo), size = 1.2) +
    scale_color_manual(values = c("exponencial" = "#E74C3C", "logistico" = "#3498DB"),
                       labels = c("Exponencial", "Logístico")) +
    geom_hline(yintercept = modelo_log$K, linetype = "dashed", color = "#3498DB", alpha = 0.7) +
    labs(title = "Modelos de Crescimento - Vírus Nipah",
         subtitle = paste0("Tempo duplicação: ", round(modelo_exp$tempo_duplicacao, 1), " anos"),
         x = "Tempo (anos desde 1998)", y = "Casos Acumulados", color = "Modelo") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

executar_modulo_08 <- function(dados = NULL) {
  cat("\n", strrep("=", 70), "\nMÓDULO 08: CRESCIMENTO EXPONENCIAL\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_08()
  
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
  
  serie <- dados %>%
    group_by(ano) %>%
    summarise(casos = sum(casos), .groups = "drop") %>%
    arrange(ano) %>%
    mutate(acumulado = cumsum(casos))
  
  mod_exp <- ajustar_exponencial(serie %>% rename(casos = acumulado))
  mod_log <- ajustar_logistico(serie %>% rename(casos = acumulado))
  
  g <- grafico_crescimento(serie %>% rename(casos = acumulado), mod_exp, mod_log)
  ggsave("graficos/19_crescimento_exponencial.png", g, width = 10, height = 7, dpi = 300)
  
  cat("Taxa crescimento (r):", round(mod_exp$r, 4), "\n")
  cat("Tempo duplicação:", round(mod_exp$tempo_duplicacao, 1), "anos\n")
  cat("Capacidade suporte (K):", round(mod_log$K), "\n")
  
  saveRDS(list(exponencial = mod_exp, logistico = mod_log), "resultados/crescimento.rds")
  message("\n✓ Módulo 08 concluído!")
  return(list(exponencial = mod_exp, logistico = mod_log))
}

if (sys.nframe() == 0) executar_modulo_08()
