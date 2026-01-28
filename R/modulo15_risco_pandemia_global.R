# ============================================================================
# MÓDULO 15: ANÁLISE DE RISCO DE PANDEMIA GLOBAL
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_15 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 15 carregadas")
}

# Índice de Potencial Pandêmico (IPP)
calcular_indice_pandemico <- function(R0, cfr, transmissao_humana = TRUE, 
                                       tratamento_disponivel = FALSE, vacina_disponivel = FALSE) {
  
  # Componentes do índice (0-10)
  score_r0 <- ifelse(R0 >= 1, 10, R0 * 10)
  score_cfr <- cfr * 10
  score_transmissao <- ifelse(transmissao_humana, 8, 3)
  score_tratamento <- ifelse(tratamento_disponivel, 2, 8)
  score_vacina <- ifelse(vacina_disponivel, 1, 9)
  
  # Pesos
  pesos <- c(r0 = 0.30, cfr = 0.25, transmissao = 0.20, tratamento = 0.15, vacina = 0.10)
  
  ipp <- score_r0 * pesos["r0"] + score_cfr * pesos["cfr"] + 
         score_transmissao * pesos["transmissao"] + score_tratamento * pesos["tratamento"] +
         score_vacina * pesos["vacina"]
  
  classificacao <- case_when(
    ipp >= 8 ~ "CRÍTICO - Alto risco de pandemia",
    ipp >= 6 ~ "ALTO - Vigilância intensiva",
    ipp >= 4 ~ "MODERADO - Monitoramento contínuo",
    TRUE ~ "BAIXO - Risco controlado"
  )
  
  list(
    ipp = ipp,
    classificacao = classificacao,
    componentes = c(r0 = score_r0, cfr = score_cfr, transmissao = score_transmissao,
                    tratamento = score_tratamento, vacina = score_vacina)
  )
}

# Fatores de risco de dispersão global
fatores_dispersao <- function() {
  data.frame(
    fator = c("Conectividade aérea na região", "Urbanização", "Infraestrutura saúde",
              "Capacidade detecção", "Resposta rápida", "Reservatório animal amplo"),
    score = c(7, 8, 4, 5, 6, 9),
    peso = c(0.20, 0.15, 0.15, 0.20, 0.15, 0.15)
  )
}

grafico_radar_risco <- function(indice) {
  df <- data.frame(
    categoria = names(indice$componentes),
    valor = as.numeric(indice$componentes)
  ) %>%
    mutate(categoria = factor(categoria, levels = c("r0", "cfr", "transmissao", 
                                                     "tratamento", "vacina")))
  
  ggplot(df, aes(x = categoria, y = valor, fill = categoria)) +
    geom_col(width = 0.7) +
    coord_polar(start = 0) +
    scale_fill_viridis_d(option = "plasma") +
    labs(title = "Componentes do Índice de Risco Pandêmico",
         subtitle = paste0("IPP Total: ", round(indice$ipp, 2), " - ", indice$classificacao),
         x = "", y = "Score (0-10)") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
          legend.position = "none")
}

grafico_gauge_risco <- function(indice) {
  ipp <- indice$ipp
  
  df <- data.frame(
    categoria = c("Risco", "Restante"),
    valor = c(ipp, 10 - ipp)
  )
  
  cor_risco <- case_when(
    ipp >= 8 ~ "#C0392B",
    ipp >= 6 ~ "#E67E22",
    ipp >= 4 ~ "#F1C40F",
    TRUE ~ "#27AE60"
  )
  
  ggplot(df, aes(x = 2, y = valor, fill = categoria)) +
    geom_col(width = 0.5) +
    coord_polar(theta = "y", start = 3.14) +
    xlim(0.5, 2.5) +
    scale_fill_manual(values = c("Risco" = cor_risco, "Restante" = "gray90")) +
    annotate("text", x = 0.5, y = 0, label = paste0(round(ipp, 1), "/10"),
             size = 12, fontface = "bold", color = cor_risco) +
    annotate("text", x = 0.5, y = 5, label = indice$classificacao,
             size = 4, color = "gray30") +
    labs(title = "Índice de Potencial Pandêmico - Vírus Nipah") +
    theme_void() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
          legend.position = "none")
}

executar_modulo_15 <- function() {
  cat("\n", strrep("=", 70), "\nMÓDULO 15: RISCO DE PANDEMIA GLOBAL\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_15()
  
  # Parâmetros do Nipah
  indice <- calcular_indice_pandemico(
    R0 = 0.48, cfr = 0.58, transmissao_humana = TRUE,
    tratamento_disponivel = FALSE, vacina_disponivel = FALSE
  )
  
  g1 <- grafico_radar_risco(indice)
  ggsave("graficos/32_radar_risco.png", g1, width = 10, height = 10, dpi = 300)
  
  g2 <- grafico_gauge_risco(indice)
  ggsave("graficos/33_gauge_risco.png", g2, width = 10, height = 8, dpi = 300)
  
  cat("\n--- AVALIAÇÃO DE RISCO PANDÊMICO ---\n")
  cat("Índice de Potencial Pandêmico (IPP):", round(indice$ipp, 2), "/10\n")
  cat("Classificação:", indice$classificacao, "\n\n")
  cat("O vírus Nipah tem R0 < 1, o que limita sua capacidade de\n")
  cat("causar pandemia global. No entanto, sua alta letalidade\n")
  cat("e ausência de tratamento/vacina exigem vigilância.\n")
  
  saveRDS(indice, "resultados/risco_pandemico.rds")
  message("\n✓ Módulo 15 concluído!")
  return(indice)
}

if (sys.nframe() == 0) executar_modulo_15()
