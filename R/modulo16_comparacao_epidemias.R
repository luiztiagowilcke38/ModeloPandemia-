# ============================================================================
# MÓDULO 16: COMPARAÇÃO COM OUTRAS EPIDEMIAS
# Autor: Luiz Tiago Wilcke
# ============================================================================

carregar_bibliotecas_16 <- function() {
  bibliotecas <- c("tidyverse", "ggplot2", "ggrepel")
  for (bib in bibliotecas) {
    if (!require(bib, character.only = TRUE, quietly = TRUE)) {
      install.packages(bib, repos = "https://cloud.r-project.org")
      library(bib, character.only = TRUE)
    }
  }
  message("✓ Bibliotecas do Módulo 16 carregadas")
}

# Dados comparativos de epidemias
dados_epidemias <- data.frame(
  virus = c("Nipah", "COVID-19", "SARS-CoV-1", "MERS", "Ebola", "H1N1 2009",
            "Gripe Espanhola", "Varíola", "HIV/AIDS"),
  R0 = c(0.48, 2.5, 2.4, 0.7, 1.8, 1.5, 2.0, 5.0, 4.0),
  cfr = c(0.58, 0.02, 0.10, 0.35, 0.50, 0.02, 0.03, 0.30, 0.80),
  casos_globais = c(754, 700000000, 8096, 2600, 35000, 1600000000, 500000000, 300000000, 85000000),
  mortes_globais = c(435, 7000000, 774, 900, 15000, 285000, 50000000, 90000000, 40000000),
  ano_inicio = c(1998, 2019, 2002, 2012, 1976, 2009, 1918, -1000, 1981),
  transmissao = c("Contato próximo", "Aerossol", "Gotículas", "Contato", 
                  "Fluidos corporais", "Aerossol", "Aerossol", "Contato", "Sexual/Sangue"),
  status = c("Surtos esporádicos", "Endêmico", "Controlado", "Ativo", 
             "Surtos", "Sazonal", "Extinto", "Erradicado", "Pandêmico"),
  stringsAsFactors = FALSE
)

grafico_r0_vs_cfr <- function(dados) {
  ggplot(dados, aes(x = R0, y = cfr, size = log10(casos_globais + 1), color = virus)) +
    geom_point(alpha = 0.7) +
    geom_text_repel(aes(label = virus), size = 3.5, max.overlaps = 15) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "gray50") +
    geom_hline(yintercept = 0.1, linetype = "dotted", color = "gray50") +
    scale_y_continuous(labels = scales::percent) +
    scale_size_continuous(range = c(3, 15), guide = "none") +
    scale_color_brewer(palette = "Set1", guide = "none") +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0.3, ymax = 1, 
             fill = "#E74C3C", alpha = 0.1) +
    annotate("text", x = 0.5, y = 0.9, label = "Alta letalidade\nBaixa transmissão",
             size = 3, color = "gray40") +
    annotate("rect", xmin = 1, xmax = 6, ymin = 0, ymax = 0.1,
             fill = "#F39C12", alpha = 0.1) +
    annotate("text", x = 3.5, y = 0.05, label = "Alta transmissão\nBaixa letalidade",
             size = 3, color = "gray40") +
    labs(title = "Comparação: R0 vs Taxa de Letalidade",
         subtitle = "Tamanho proporcional ao log(casos)",
         x = "R0 (Número Básico de Reprodução)", y = "Taxa de Letalidade (CFR)") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

grafico_impacto_global <- function(dados) {
  df <- dados %>%
    select(virus, mortes_globais) %>%
    arrange(desc(mortes_globais)) %>%
    mutate(virus = factor(virus, levels = virus))
  
  ggplot(df, aes(x = virus, y = mortes_globais, fill = virus)) +
    geom_col() +
    scale_y_log10(labels = scales::comma) +
    scale_fill_viridis_d(option = "turbo", guide = "none") +
    coord_flip() +
    labs(title = "Mortes Globais por Vírus",
         subtitle = "Escala logarítmica",
         x = "", y = "Mortes (log)") +
    theme_minimal() +
    theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
}

tabela_comparativa <- function(dados) {
  dados %>%
    select(virus, R0, cfr, casos_globais, mortes_globais, status) %>%
    mutate(cfr = paste0(round(cfr * 100, 1), "%"),
           casos_globais = format(casos_globais, big.mark = "."),
           mortes_globais = format(mortes_globais, big.mark = "."))
}

executar_modulo_16 <- function() {
  cat("\n", strrep("=", 70), "\nMÓDULO 16: COMPARAÇÃO COM OUTRAS EPIDEMIAS\n", strrep("=", 70), "\n\n")
  carregar_bibliotecas_16()
  
  g1 <- grafico_r0_vs_cfr(dados_epidemias)
  ggsave("graficos/34_comparacao_r0_cfr.png", g1, width = 12, height = 9, dpi = 300)
  
  g2 <- grafico_impacto_global(dados_epidemias)
  ggsave("graficos/35_impacto_global.png", g2, width = 10, height = 7, dpi = 300)
  
  tabela <- tabela_comparativa(dados_epidemias)
  print(tabela)
  
  cat("\n--- ANÁLISE COMPARATIVA ---\n")
  cat("O Nipah tem alta letalidade mas baixa transmissibilidade (R0 < 1).\n")
  cat("Diferente do COVID-19 (alta transmissão, baixa letalidade).\n")
  cat("Similar ao MERS em termos de R0, mas mais letal.\n")
  
  saveRDS(dados_epidemias, "resultados/comparacao_epidemias.rds")
  write.csv(tabela, "resultados/tabela_comparativa.csv", row.names = FALSE)
  message("\n✓ Módulo 16 concluído!")
  return(dados_epidemias)
}

if (sys.nframe() == 0) executar_modulo_16()
