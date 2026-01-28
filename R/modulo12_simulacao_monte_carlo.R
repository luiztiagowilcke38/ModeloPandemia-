# ============================================================================
# MÓDULO 12: SIMULAÇÃO DE MONTE CARLO
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_12 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "deSolve")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 12 carregadas")
}

# Distribuições dos parâmetros
amostrar_parametros <- function() {
  list(
    R0 = rnorm(1, mean = 0.48, sd = 0.10),
    cfr = rbeta(1, shape1 = 5.8, shape2 = 4.2),  # Média ~0.58
    periodo_infeccioso = rnorm(1, mean = 14, sd = 3),
    periodo_incubacao = rnorm(1, mean = 8, sd = 2)
  )
}

simular_uma_vez <- function(populacao = 1000000, I0 = 10, dias = 365) {
  params <- amostrar_parametros()
  
  gamma <- 1 / max(params$periodo_infeccioso, 1)
  beta <- max(params$R0, 0.1) * gamma
  cfr <- min(max(params$cfr, 0.1), 0.95)
  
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
  p <- c(beta = beta, gamma = gamma, cfr = cfr, N = populacao)
  
  resultado <- ode(y = y0, times = tempos, func = sir, parms = p)
  df <- as.data.frame(resultado)
  
  list(
    pico_infectados = max(df$I),
    total_mortes = max(df$D),
    dia_pico = which.max(df$I),
    total_infectados = populacao - min(df$S),
    R0 = params$R0,
    cfr = cfr
  )
}

monte_carlo <- function(n_simulacoes = 1000, populacao = 1000000) {
  cat("Executando", n_simulacoes, "simulações...\n")
  
  resultados <- lapply(1:n_simulacoes, function(i) {
    if (i %% 100 == 0) cat("  Simulação", i, "\n")
    simular_uma_vez(populacao)
  })
  
  bind_rows(resultados)
}

grafico_distribuicao_mortes <- function(resultados) {
  media <- mean(resultados$total_mortes)
  mediana <- median(resultados$total_mortes)
  q95 <- quantile(resultados$total_mortes, 0.95)
  
  ggplot(resultados, aes(x = total_mortes)) +
    geom_histogram(aes(y = ..density..), bins = 50, fill = "#E74C3C", alpha = 0.7) +
    geom_density(color = "#C0392B", size = 1.2) +
    geom_vline(xintercept = media, linetype = "dashed", color = "#2C3E50", size = 1) +
    geom_vline(xintercept = q95, linetype = "dotted", color = "#8E44AD", size = 1) +
    annotate("text", x = media, y = Inf, label = paste0("Média: ", round(media)),
             vjust = 2, hjust = -0.1, color = "#2C3E50") +
    annotate("text", x = q95, y = Inf, label = paste0("P95: ", round(q95)),
             vjust = 2, hjust = -0.1, color = "#8E44AD") +
    labs(title = "Simulação Monte Carlo: Distribuição de Mortes",
         subtitle = paste0("n = ", nrow(resultados), " simulações"),
         x = "Total de Mortes", y = "Densidade") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

grafico_scatter_mc <- function(resultados) {
  ggplot(resultados, aes(x = R0, y = total_mortes, color = cfr)) +
    geom_point(alpha = 0.5) +
    scale_color_viridis_c(name = "CFR", labels = scales::percent) +
    labs(title = "Monte Carlo: Relação R0 vs Mortes",
         x = "R0", y = "Total de Mortes") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

executar_modulo_12 <- function(n_simulacoes = 500) {
  cat("\n", strrep("=", 70), "\nMÓDULO 12: SIMULAÇÃO DE MONTE CARLO\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_12()
  
  resultados <- monte_carlo(n_simulacoes)
  
  g1 <- grafico_distribuicao_mortes(resultados)
  ggsave("graficos/26_monte_carlo_mortes.png", g1, width = 10, height = 7, dpi = 300)
  
  g2 <- grafico_scatter_mc(resultados)
  ggsave("graficos/27_monte_carlo_scatter.png", g2, width = 10, height = 7, dpi = 300)
  
  cat("\n--- RESULTADOS MONTE CARLO ---\n")
  cat("Média mortes:", round(mean(resultados$total_mortes)), "\n")
  cat("Mediana mortes:", round(median(resultados$total_mortes)), "\n")
  cat("P5 mortes:", round(quantile(resultados$total_mortes, 0.05)), "\n")
  cat("P95 mortes:", round(quantile(resultados$total_mortes, 0.95)), "\n")
  
  saveRDS(resultados, "resultados/monte_carlo.rds")
  message("\n✓ Módulo 12 concluído!")
  return(resultados)
}

if (sys.nframe() == 0) executar_modulo_12()
