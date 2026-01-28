# ============================================================================
# MÓDULO 18: INTERVALOS DE CONFIANÇA
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_18 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "boot")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 18 carregadas")
}

# IC paramétrico (t-Student)
ic_parametrico <- function(x, confianca = 0.95) {
  n <- length(x)
  media <- mean(x, na.rm = TRUE)
  ep <- sd(x, na.rm = TRUE) / sqrt(n)
  t_crit <- qt((1 + confianca) / 2, df = n - 1)
  
  list(media = media, ep = ep, ic_inf = media - t_crit * ep, ic_sup = media + t_crit * ep,
       metodo = "t-Student")
}

# IC Bootstrap
ic_bootstrap <- function(x, n_boot = 2000, confianca = 0.95) {
  stat_fn <- function(d, i) mean(d[i], na.rm = TRUE)
  boot_result <- boot(x, stat_fn, R = n_boot)
  
  alpha <- 1 - confianca
  ci <- boot.ci(boot_result, conf = confianca, type = "perc")
  
  list(media = mean(x, na.rm = TRUE), ic_inf = ci$percent[4], ic_sup = ci$percent[5],
       metodo = "Bootstrap Percentil")
}

# IC proporções (Wilson)
ic_proporcao_wilson <- function(sucessos, n, confianca = 0.95) {
  p <- sucessos / n
  z <- qnorm((1 + confianca) / 2)
  
  denom <- 1 + z^2 / n
  centro <- (p + z^2 / (2 * n)) / denom
  margem <- (z / denom) * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
  
  list(proporcao = p, ic_inf = centro - margem, ic_sup = centro + margem, metodo = "Wilson")
}

grafico_ic_parametros <- function(dados) {
  # Calcular ICs
  ic_casos <- ic_bootstrap(dados$casos)
  ic_mortes <- ic_bootstrap(dados$mortes)
  ic_cfr <- ic_proporcao_wilson(sum(dados$mortes), sum(dados$casos))
  ic_r0 <- ic_bootstrap(dados$r0_estimado)
  
  df <- data.frame(
    parametro = c("Casos/surto", "Mortes/surto", "CFR", "R0"),
    media = c(ic_casos$media, ic_mortes$media, ic_cfr$proporcao, ic_r0$media),
    ic_inf = c(ic_casos$ic_inf, ic_mortes$ic_inf, ic_cfr$ic_inf, ic_r0$ic_inf),
    ic_sup = c(ic_casos$ic_sup, ic_mortes$ic_sup, ic_cfr$ic_sup, ic_r0$ic_sup)
  )
  
  # Normalizar para visualização
  df_norm <- df %>%
    mutate(
      media_norm = (media - ic_inf) / (ic_sup - ic_inf),
      ic_inf_norm = 0, ic_sup_norm = 1
    )
  
  ggplot(df, aes(x = parametro, y = media)) +
    geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), width = 0.3, size = 1) +
    geom_point(size = 4, color = "#E74C3C") +
    coord_flip() +
    facet_wrap(~parametro, scales = "free_x", ncol = 2) +
    labs(title = "Intervalos de Confiança 95% - Parâmetros Epidemiológicos",
         x = "", y = "Valor") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
          strip.text = element_text(face = "bold"))
}

grafico_ic_temporal <- function(dados) {
  df <- dados %>%
    group_by(ano) %>%
    summarise(
      media_casos = mean(casos),
      ep = sd(casos) / sqrt(n()),
      n = n()
    ) %>%
    mutate(
      ic_inf = pmax(media_casos - 1.96 * ep, 0),
      ic_sup = media_casos + 1.96 * ep
    )
  
  ggplot(df, aes(x = ano, y = media_casos)) +
    geom_ribbon(aes(ymin = ic_inf, ymax = ic_sup), alpha = 0.3, fill = "#3498DB") +
    geom_line(color = "#2980B9", size = 1.2) +
    geom_point(color = "#2980B9", size = 3) +
    scale_x_continuous(breaks = seq(1998, 2026, by = 3)) +
    labs(title = "Média de Casos por Ano com IC 95%",
         x = "Ano", y = "Média de Casos por Surto") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

executar_modulo_18 <- function(dados = NULL) {
  cat("\n", strrep("=", 70), "\nMÓDULO 18: INTERVALOS DE CONFIANÇA\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_18()
  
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
  
  # Calcular ICs
  ic_cfr <- ic_proporcao_wilson(sum(dados$mortes), sum(dados$casos))
  ic_r0 <- ic_bootstrap(dados$r0_estimado)
  
  g1 <- grafico_ic_parametros(dados)
  ggsave("graficos/38_intervalos_confianca.png", g1, width = 10, height = 8, dpi = 300)
  
  g2 <- grafico_ic_temporal(dados)
  ggsave("graficos/39_ic_temporal.png", g2, width = 10, height = 7, dpi = 300)
  
  cat("CFR IC 95%: [", round(ic_cfr$ic_inf * 100, 1), "%, ", 
      round(ic_cfr$ic_sup * 100, 1), "%]\n")
  cat("R0 IC 95%: [", round(ic_r0$ic_inf, 3), ", ", round(ic_r0$ic_sup, 3), "]\n")
  
  saveRDS(list(cfr = ic_cfr, r0 = ic_r0), "resultados/intervalos_confianca.rds")
  message("\n✓ Módulo 18 concluído!")
  return(list(cfr = ic_cfr, r0 = ic_r0))
}

if (sys.nframe() == 0) executar_modulo_18()
