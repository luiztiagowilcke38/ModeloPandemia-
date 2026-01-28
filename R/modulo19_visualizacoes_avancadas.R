# ============================================================================
# MÓDULO 19: VISUALIZAÇÕES AVANÇADAS
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_19 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "gridExtra", "viridis", "corrplot")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 19 carregadas")
}

grafico_matriz_correlacao <- function(dados) {
  vars <- dados %>% select(casos, mortes, cfr, r0_estimado, periodo_incubacao_medio)
  cor_mat <- cor(vars, use = "complete.obs")
  
  png("graficos/40_matriz_correlacao.png", width = 800, height = 800, res = 100)
  corrplot(cor_mat, method = "color", type = "upper", order = "hclust",
           addCoef.col = "black", tl.col = "black", tl.srt = 45,
           title = "Matriz de Correlação", mar = c(0, 0, 2, 0))
  dev.off()
}

grafico_dashboard <- function(dados) {
  # Painel 1: Evolução temporal
  p1 <- dados %>%
    group_by(ano) %>%
    summarise(casos = sum(casos)) %>%
    ggplot(aes(x = ano, y = casos)) +
    geom_area(fill = "#3498DB", alpha = 0.5) +
    geom_line(color = "#2980B9", size = 1) +
    labs(title = "Casos por Ano", x = "", y = "") +
    theme_minimal() +
    theme(plot.title = element_text(size = 10, face = "bold"))
  
  # Painel 2: CFR por país
  p2 <- dados %>%
    group_by(pais) %>%
    summarise(cfr = sum(mortes) / sum(casos)) %>%
    ggplot(aes(x = reorder(pais, cfr), y = cfr, fill = cfr)) +
    geom_col() +
    coord_flip() +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_viridis_c(guide = "none") +
    labs(title = "CFR por País", x = "", y = "") +
    theme_minimal() +
    theme(plot.title = element_text(size = 10, face = "bold"))
  
  # Painel 3: Distribuição R0
  p3 <- ggplot(dados, aes(x = r0_estimado)) +
    geom_histogram(fill = "#9B59B6", alpha = 0.7, bins = 12, color = "white") +
    geom_vline(xintercept = 1, linetype = "dashed", color = "#E74C3C") +
    labs(title = "Distribuição R0", x = "", y = "") +
    theme_minimal() +
    theme(plot.title = element_text(size = 10, face = "bold"))
  
  # Painel 4: Scatter casos vs mortes
  p4 <- ggplot(dados, aes(x = casos, y = mortes, color = pais)) +
    geom_point(size = 3, alpha = 0.7) +
    scale_color_viridis_d() +
    labs(title = "Casos vs Mortes", x = "", y = "", color = "") +
    theme_minimal() +
    theme(plot.title = element_text(size = 10, face = "bold"),
          legend.position = "bottom", legend.key.size = unit(0.3, "cm"))
  
  dashboard <- grid.arrange(p1, p2, p3, p4, ncol = 2,
                            top = "Dashboard: Vírus Nipah - Análise Epidemiológica")
  
  return(dashboard)
}

grafico_infografico <- function(dados) {
  # Estatísticas chave
  total_casos <- sum(dados$casos)
  total_mortes <- sum(dados$mortes)
  cfr <- total_mortes / total_casos
  r0_medio <- mean(dados$r0_estimado)
  n_paises <- n_distinct(dados$pais)
  
  # Criar dataframe para infográfico
  stats <- data.frame(
    metrica = c("CASOS", "MORTES", "CFR", "R0", "PAÍSES"),
    valor = c(total_casos, total_mortes, paste0(round(cfr * 100), "%"), 
              round(r0_medio, 2), n_paises),
    icone = c("📊", "💀", "⚠️", "🔄", "🌍")
  )
  
  p <- ggplot(stats, aes(x = factor(1:5), y = 1)) +
    geom_tile(fill = c("#3498DB", "#E74C3C", "#F39C12", "#9B59B6", "#2ECC71"),
              width = 0.9, height = 0.9, alpha = 0.8) +
    geom_text(aes(label = icone), size = 15, vjust = -0.5) +
    geom_text(aes(label = valor), size = 10, fontface = "bold", vjust = 1.5) +
    geom_text(aes(label = metrica), size = 4, vjust = 3.5, color = "white") +
    coord_fixed(ratio = 1) +
    labs(title = "VÍRUS NIPAH: Números Chave (1998-2025)") +
    theme_void() +
    theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5))
  
  return(p)
}

executar_modulo_19 <- function(dados = NULL) {
  cat("\n", strrep("=", 70), "\nMÓDULO 19: VISUALIZAÇÕES AVANÇADAS\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_19()
  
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
  
  grafico_matriz_correlacao(dados)
  message("✓ Matriz de correlação gerada")
  
  dash <- grafico_dashboard(dados)
  ggsave("graficos/41_dashboard.png", dash, width = 12, height = 10, dpi = 300)
  message("✓ Dashboard gerado")
  
  info <- grafico_infografico(dados)
  ggsave("graficos/42_infografico.png", info, width = 12, height = 5, dpi = 300)
  message("✓ Infográfico gerado")
  
  message("\n✓ Módulo 19 concluído!")
  return(list(dashboard = dash, infografico = info))
}

if (sys.nframe() == 0) executar_modulo_19()
