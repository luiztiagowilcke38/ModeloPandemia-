# ============================================================================
# MÓDULO 17: MODELAGEM BAYESIANA
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_17 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 17 carregadas")
}

# Atualização Bayesiana para CFR usando conjugada Beta-Binomial
atualizar_cfr_bayesiano <- function(mortes, casos, alpha_prior = 1, beta_prior = 1) {
  # Posteriori: Beta(alpha + mortes, beta + sobreviventes)
  alpha_post <- alpha_prior + mortes
  beta_post <- beta_prior + (casos - mortes)
  
  # Estatísticas da posteriori
  media_post <- alpha_post / (alpha_post + beta_post)
  variancia_post <- (alpha_post * beta_post) / ((alpha_post + beta_post)^2 * (alpha_post + beta_post + 1))
  
  # Intervalo de credibilidade 95%
  ic_95 <- qbeta(c(0.025, 0.975), alpha_post, beta_post)
  
  list(
    alpha_post = alpha_post, beta_post = beta_post,
    media = media_post, variancia = variancia_post,
    ic_inferior = ic_95[1], ic_superior = ic_95[2]
  )
}

# Atualização Bayesiana para R0 usando Normal
atualizar_r0_bayesiano <- function(dados_r0, mu_prior = 0.5, sigma_prior = 0.2) {
  n <- length(dados_r0)
  media_obs <- mean(dados_r0)
  var_obs <- var(dados_r0)
  
  # Precisão
  tau_prior <- 1 / sigma_prior^2
  tau_obs <- n / var_obs
  
  # Posteriori
  tau_post <- tau_prior + tau_obs
  mu_post <- (tau_prior * mu_prior + tau_obs * media_obs) / tau_post
  sigma_post <- sqrt(1 / tau_post)
  
  ic_95 <- qnorm(c(0.025, 0.975), mu_post, sigma_post)
  
  list(mu_post = mu_post, sigma_post = sigma_post,
       ic_inferior = ic_95[1], ic_superior = ic_95[2])
}

grafico_posteriori_cfr <- function(resultado_cfr) {
  x <- seq(0, 1, length.out = 1000)
  y_prior <- dbeta(x, 1, 1)
  y_post <- dbeta(x, resultado_cfr$alpha_post, resultado_cfr$beta_post)
  
  df <- data.frame(x = rep(x, 2),
                   y = c(y_prior, y_post),
                   tipo = rep(c("Prior (Beta(1,1))", "Posteriori"), each = 1000))
  
  ggplot(df, aes(x = x, y = y, color = tipo)) +
    geom_line(size = 1.2) +
    geom_vline(xintercept = resultado_cfr$media, linetype = "dashed", color = "#E74C3C") +
    scale_color_manual(values = c("Prior (Beta(1,1))" = "gray60", "Posteriori" = "#3498DB")) +
    scale_x_continuous(labels = scales::percent) +
    annotate("text", x = resultado_cfr$media + 0.05, y = max(y_post) * 0.9,
             label = paste0("Média: ", round(resultado_cfr$media * 100, 1), "%"),
             color = "#E74C3C", size = 4) +
    labs(title = "Inferência Bayesiana: Taxa de Letalidade (CFR)",
         subtitle = paste0("IC 95%: [", round(resultado_cfr$ic_inferior * 100, 1), "%, ",
                          round(resultado_cfr$ic_superior * 100, 1), "%]"),
         x = "CFR", y = "Densidade", color = "") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

grafico_posteriori_r0 <- function(resultado_r0) {
  x <- seq(0, 1.5, length.out = 1000)
  y_prior <- dnorm(x, 0.5, 0.2)
  y_post <- dnorm(x, resultado_r0$mu_post, resultado_r0$sigma_post)
  
  df <- data.frame(x = rep(x, 2),
                   y = c(y_prior, y_post),
                   tipo = rep(c("Prior N(0.5, 0.2)", "Posteriori"), each = 1000))
  
  ggplot(df, aes(x = x, y = y, color = tipo)) +
    geom_line(size = 1.2) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "gray50") +
    geom_vline(xintercept = resultado_r0$mu_post, linetype = "solid", color = "#E74C3C") +
    scale_color_manual(values = c("Prior N(0.5, 0.2)" = "gray60", "Posteriori" = "#27AE60")) +
    annotate("text", x = 1.02, y = max(y_post) * 0.5, label = "R0 = 1", color = "gray50") +
    labs(title = "Inferência Bayesiana: R0",
         subtitle = paste0("Posteriori: μ = ", round(resultado_r0$mu_post, 3),
                          ", σ = ", round(resultado_r0$sigma_post, 3)),
         x = "R0", y = "Densidade", color = "") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

executar_modulo_17 <- function(dados = NULL) {
  cat("\n", strrep("=", 70), "\nMÓDULO 17: MODELAGEM BAYESIANA\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_17()
  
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
  
  # Análise Bayesiana
  total_mortes <- sum(dados$mortes)
  total_casos <- sum(dados$casos)
  cfr_bayes <- atualizar_cfr_bayesiano(total_mortes, total_casos)
  r0_bayes <- atualizar_r0_bayesiano(dados$r0_estimado)
  
  g1 <- grafico_posteriori_cfr(cfr_bayes)
  ggsave("graficos/36_bayesiana_cfr.png", g1, width = 10, height = 7, dpi = 300)
  
  g2 <- grafico_posteriori_r0(r0_bayes)
  ggsave("graficos/37_bayesiana_r0.png", g2, width = 10, height = 7, dpi = 300)
  
  cat("--- RESULTADOS BAYESIANOS ---\n")
  cat("CFR Posteriori:", round(cfr_bayes$media * 100, 1), "%\n")
  cat("CFR IC 95%: [", round(cfr_bayes$ic_inferior * 100, 1), "%, ",
      round(cfr_bayes$ic_superior * 100, 1), "%]\n")
  cat("R0 Posteriori:", round(r0_bayes$mu_post, 3), "\n")
  
  saveRDS(list(cfr = cfr_bayes, r0 = r0_bayes), "resultados/bayesiana.rds")
  message("\n✓ Módulo 17 concluído!")
  return(list(cfr = cfr_bayes, r0 = r0_bayes))
}

if (sys.nframe() == 0) executar_modulo_17()
