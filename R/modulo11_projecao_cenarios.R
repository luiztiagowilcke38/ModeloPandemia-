# ============================================================================
# MÓDULO 11: PROJEÇÃO DE CENÁRIOS FUTUROS
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_11 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "deSolve")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 11 carregadas")
}

# Cenários de R0 para projeção
cenarios <- list(
  otimista = list(R0 = 0.33, descricao = "Controle efetivo, R0 = 0.33"),
  esperado = list(R0 = 0.48, descricao = "Situação atual, R0 = 0.48"),
  pessimista = list(R0 = 0.80, descricao = "Transmissão aumentada, R0 = 0.80"),
  critico = list(R0 = 1.20, descricao = "Mutação viral, R0 = 1.20")
)

simular_cenario <- function(R0, populacao = 1000000, I0 = 10, dias = 365, cfr = 0.58) {
  gamma <- 1/14
  beta <- R0 * gamma
  
  sir <- function(t, y, p) {
    with(as.list(c(y, p)), {
      dS <- -beta * S * I / N
      dI <- beta * S * I / N - gamma * I
      dR <- gamma * (1 - cfr) * I
      dD <- gamma * cfr * I
      list(c(dS, dI, dR, dD))
    })
  }
  
  y0 <- c(S = populacao - I0, I = I0, R = 0, D = 0)
  tempos <- seq(0, dias, by = 1)
  params <- c(beta = beta, gamma = gamma, cfr = cfr, N = populacao)
  
  resultado <- ode(y = y0, times = tempos, func = sir, parms = params)
  as.data.frame(resultado)
}

projetar_cenarios <- function(populacao = 1000000) {
  resultados <- list()
  
  for (nome in names(cenarios)) {
    df <- simular_cenario(cenarios[[nome]]$R0, populacao)
    df$cenario <- cenarios[[nome]]$descricao
    resultados[[nome]] <- df
  }
  
  bind_rows(resultados)
}

grafico_cenarios <- function(dados_cenarios) {
  ggplot(dados_cenarios, aes(x = time, y = I, color = cenario)) +
    geom_line(size = 1.2) +
    scale_color_brewer(palette = "RdYlGn", direction = -1, name = "Cenário") +
    scale_y_log10(labels = scales::comma) +
    labs(title = "Projeção de Cenários - Infectados ao Longo do Tempo",
         subtitle = "Escala logarítmica | População: 1 milhão",
         x = "Dias", y = "Infectados (log)") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
          legend.position = "bottom")
}

grafico_mortes_cenarios <- function(dados_cenarios) {
  df_final <- dados_cenarios %>%
    group_by(cenario) %>%
    summarise(total_mortes = max(D))
  
  ggplot(df_final, aes(x = reorder(cenario, total_mortes), y = total_mortes, fill = cenario)) +
    geom_col() +
    geom_text(aes(label = format(round(total_mortes), big.mark = ".")), hjust = -0.1) +
    coord_flip() +
    scale_fill_brewer(palette = "RdYlGn", direction = -1, guide = "none") +
    labs(title = "Total de Mortes Projetadas por Cenário", x = "", y = "Mortes") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

executar_modulo_11 <- function() {
  cat("\n", strrep("=", 70), "\nMÓDULO 11: PROJEÇÃO DE CENÁRIOS\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_11()
  
  dados_cenarios <- projetar_cenarios()
  
  g1 <- grafico_cenarios(dados_cenarios)
  ggsave("graficos/24_projecao_cenarios.png", g1, width = 12, height = 7, dpi = 300)
  
  g2 <- grafico_mortes_cenarios(dados_cenarios)
  ggsave("graficos/25_mortes_cenarios.png", g2, width = 10, height = 7, dpi = 300)
  
  resumo <- dados_cenarios %>%
    group_by(cenario) %>%
    summarise(pico_infectados = max(I), total_mortes = max(D), dia_pico = which.max(I))
  print(resumo)
  
  saveRDS(list(dados = dados_cenarios, cenarios = cenarios), "resultados/projecao_cenarios.rds")
  message("\n✓ Módulo 11 concluído!")
  return(list(dados = dados_cenarios, resumo = resumo))
}

if (sys.nframe() == 0) executar_modulo_11()
