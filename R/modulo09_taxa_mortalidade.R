# ============================================================================
# MÓDULO 09: ANÁLISE DE TAXA DE MORTALIDADE
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_09 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "survival")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 09 carregadas")
}

calcular_cfr <- function(casos, mortes) {
  if (casos == 0) return(NA)
  mortes / casos
}

analisar_letalidade <- function(dados) {
  global <- list(
    casos = sum(dados$casos), mortes = sum(dados$mortes),
    cfr = sum(dados$mortes) / sum(dados$casos),
    cfr_media = mean(dados$cfr, na.rm = TRUE),
    cfr_mediana = median(dados$cfr, na.rm = TRUE),
    cfr_min = min(dados$cfr, na.rm = TRUE),
    cfr_max = max(dados$cfr, na.rm = TRUE)
  )
  
  por_pais <- dados %>%
    group_by(pais) %>%
    summarise(casos = sum(casos), mortes = sum(mortes),
              cfr = mortes / casos, n_surtos = n(), .groups = "drop")
  
  por_periodo <- dados %>%
    group_by(periodo) %>%
    summarise(casos = sum(casos), mortes = sum(mortes),
              cfr = mortes / casos, .groups = "drop")
  
  return(list(global = global, por_pais = por_pais, por_periodo = por_periodo))
}

grafico_cfr_temporal <- function(dados) {
  resumo <- dados %>%
    group_by(ano) %>%
    summarise(casos = sum(casos), mortes = sum(mortes),
              cfr = mortes / casos, .groups = "drop")
  
  ggplot(resumo, aes(x = ano, y = cfr)) +
    geom_line(color = "#E74C3C", size = 1.2) +
    geom_point(aes(size = casos), color = "#E74C3C", alpha = 0.7) +
    geom_hline(yintercept = 0.58, linetype = "dashed", color = "gray40") +
    scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
    scale_x_continuous(breaks = seq(1998, 2026, by = 2)) +
    labs(title = "Evolução da Taxa de Letalidade (CFR)",
         subtitle = "Linha tracejada: CFR global média (58%)",
         x = "Ano", y = "Taxa de Letalidade", size = "Casos") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

grafico_cfr_comparativo <- function(letalidade) {
  df <- letalidade$por_pais %>%
    arrange(desc(cfr))
  
  ggplot(df, aes(x = reorder(pais, cfr), y = cfr, fill = cfr)) +
    geom_col() +
    geom_text(aes(label = paste0(round(cfr * 100, 1), "%")), hjust = -0.1, size = 3.5) +
    coord_flip() +
    scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
    scale_fill_gradient(low = "#F1C40F", high = "#C0392B", guide = "none") +
    labs(title = "Taxa de Letalidade por País", x = "", y = "CFR") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

executar_modulo_09 <- function(dados = NULL) {
  cat("\n", strrep("=", 70), "\nMÓDULO 09: TAXA DE MORTALIDADE\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_09()
  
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
  
  letalidade <- analisar_letalidade(dados)
  
  g1 <- grafico_cfr_temporal(dados)
  ggsave("graficos/20_cfr_temporal.png", g1, width = 10, height = 7, dpi = 300)
  
  g2 <- grafico_cfr_comparativo(letalidade)
  ggsave("graficos/21_cfr_por_pais.png", g2, width = 10, height = 7, dpi = 300)
  
  cat("CFR Global:", round(letalidade$global$cfr * 100, 1), "%\n")
  cat("CFR Média por surto:", round(letalidade$global$cfr_media * 100, 1), "%\n")
  cat("CFR Mínima:", round(letalidade$global$cfr_min * 100, 1), "%\n")
  cat("CFR Máxima:", round(letalidade$global$cfr_max * 100, 1), "%\n")
  
  saveRDS(letalidade, "resultados/letalidade.rds")
  message("\n✓ Módulo 09 concluído!")
  return(letalidade)
}

if (sys.nframe() == 0) executar_modulo_09()
