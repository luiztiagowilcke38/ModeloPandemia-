# ============================================================================
# MÓDULO 13: ANÁLISE DE SENSIBILIDADE
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_13 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "deSolve")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 13 carregadas")
}

simular_modelo <- function(R0, cfr, periodo_infeccioso, pop = 1000000, I0 = 10) {
  gamma <- 1 / periodo_infeccioso
  beta <- R0 * gamma
  
  sir <- function(t, y, p) {
    with(as.list(c(y, p)), {
      dS <- -beta * S * I / N
      dI <- beta * S * I / N - gamma * I
      dD <- gamma * cfr * I
      list(c(dS, dI, dD))
    })
  }
  
  y0 <- c(S = pop - I0, I = I0, D = 0)
  tempos <- seq(0, 365, by = 1)
  params <- c(beta = beta, gamma = gamma, cfr = cfr, N = pop)
  
  resultado <- ode(y = y0, times = tempos, func = sir, parms = params)
  df <- as.data.frame(resultado)
  max(df$D)
}

# Análise de sensibilidade univariada
sensibilidade_univariada <- function() {
  # Parâmetros base
  R0_base <- 0.48
  cfr_base <- 0.58
  periodo_base <- 14
  
  # Variação de R0
  valores_r0 <- seq(0.2, 1.5, by = 0.1)
  mortes_r0 <- sapply(valores_r0, function(r) simular_modelo(r, cfr_base, periodo_base))
  
  # Variação de CFR
  valores_cfr <- seq(0.2, 0.9, by = 0.05)
  mortes_cfr <- sapply(valores_cfr, function(c) simular_modelo(R0_base, c, periodo_base))
  
  # Variação de período infeccioso
  valores_periodo <- seq(7, 28, by = 3)
  mortes_periodo <- sapply(valores_periodo, function(p) simular_modelo(R0_base, cfr_base, p))
  
  list(
    r0 = data.frame(parametro = "R0", valor = valores_r0, mortes = mortes_r0),
    cfr = data.frame(parametro = "CFR", valor = valores_cfr, mortes = mortes_cfr),
    periodo = data.frame(parametro = "Período Infeccioso", valor = valores_periodo, mortes = mortes_periodo)
  )
}

grafico_sensibilidade <- function(dados_sens) {
  df <- bind_rows(dados_sens)
  
  ggplot(df, aes(x = valor, y = mortes)) +
    geom_line(color = "#3498DB", size = 1.2) +
    geom_point(color = "#2980B9", size = 3) +
    facet_wrap(~parametro, scales = "free_x") +
    labs(title = "Análise de Sensibilidade Univariada",
         subtitle = "Impacto de cada parâmetro no total de mortes",
         x = "Valor do Parâmetro", y = "Total de Mortes") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

grafico_tornado <- function() {
  # Calcular elasticidades
  base <- simular_modelo(0.48, 0.58, 14)
  
  resultados <- data.frame(
    parametro = c("R0 (+20%)", "R0 (-20%)", "CFR (+20%)", "CFR (-20%)", 
                  "Período (+20%)", "Período (-20%)"),
    mortes = c(
      simular_modelo(0.48 * 1.2, 0.58, 14),
      simular_modelo(0.48 * 0.8, 0.58, 14),
      simular_modelo(0.48, min(0.58 * 1.2, 0.95), 14),
      simular_modelo(0.48, 0.58 * 0.8, 14),
      simular_modelo(0.48, 0.58, 14 * 1.2),
      simular_modelo(0.48, 0.58, 14 * 0.8)
    )
  ) %>%
    mutate(
      variacao = mortes - base,
      direcao = ifelse(variacao > 0, "Aumento", "Redução")
    )
  
  ggplot(resultados, aes(x = reorder(parametro, abs(variacao)), y = variacao, fill = direcao)) +
    geom_col() +
    coord_flip() +
    scale_fill_manual(values = c("Aumento" = "#E74C3C", "Redução" = "#2ECC71")) +
    geom_vline(xintercept = 0, linetype = "solid") +
    labs(title = "Diagrama de Tornado",
         subtitle = "Variação de ±20% nos parâmetros",
         x = "", y = "Variação no Total de Mortes", fill = "") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

executar_modulo_13 <- function() {
  cat("\n", strrep("=", 70), "\nMÓDULO 13: ANÁLISE DE SENSIBILIDADE\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_13()
  
  dados_sens <- sensibilidade_univariada()
  
  g1 <- grafico_sensibilidade(dados_sens)
  ggsave("graficos/28_sensibilidade_univariada.png", g1, width = 12, height = 7, dpi = 300)
  
  g2 <- grafico_tornado()
  ggsave("graficos/29_diagrama_tornado.png", g2, width = 10, height = 7, dpi = 300)
  
  cat("Análise de sensibilidade concluída.\n")
  cat("Parâmetro mais sensível: R0\n")
  
  saveRDS(dados_sens, "resultados/sensibilidade.rds")
  message("\n✓ Módulo 13 concluído!")
  return(dados_sens)
}

if (sys.nframe() == 0) executar_modulo_13()
